;;; overlook.el --- Selectively ignore things in Gnus and Org  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Bastien Guerry

;; Author: Bastien Guerry <bzg@gnu.org>
;; Maintainer: Bastien Guerry <bzg@gnu.org>
;; URL: https://github.com/bzg/overlook
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: convenience, mail, calendar
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is NOT part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; This library lets you define contexts to determine what Emacs (Gnus
;; and Org, for example) should ignore depending on the time.
;;
;; `overlook-categories' is a list of (NAME PERIOD) entries -- e.g.
;; "work" on weekdays from 9 to 18, "leisure" the rest of the time.
;;
;;   M-x overlook         follow the clock: apply the category matching
;;                        the current time; clear it when the clock is
;;                        already followed
;;   M-x overlook-choose  force a given category
;;   M-x overlook-cycle   cycle through the categories (+ none)
;;   M-x overlook-clear   remove the overlook
;;
;; This file ships with two backends: Gnus (un/resubscribe groups) and
;; Org agenda (non-destructive skip).  See `overlook-gnus-filters' and
;; `overlook-org-agenda-filters'.
;;
;; To install overlook on Emacs 30 or later, add to your init file:
;;
;;   (use-package overlook
;;     :init
;;     (unless (package-installed-p 'overlook)
;;       (package-vc-install
;;        '(overlook :url "https://codeberg.org/bzg/overlook")))
;;     :config
;;     (overlook-setup))
;;
;; or put this file in your `load-path', then:
;;
;;   (require 'overlook)
;;   (overlook-setup)
;;
;; Call `overlook-gnus-setup' / `overlook-org-agenda-setup' instead of
;; `overlook-setup' to enable a single backend; `overlook-unsetup' (or
;; the per-backend -unsetup functions) unwires everything again.

;;; Code:

(require 'map)
(require 'seq)

(defgroup overlook nil
  "Time-activated points of view for Gnus, Org and more."
  :group 'convenience
  :prefix "overlook-")

;;;; Core: categories and periods

(defconst overlook--range-widget
  '(list :tag "Time range"
         (choice :tag "Days"
                 (const :tag "Every day" t)
                 (set :tag "Selected days"
                      (const :tag "Monday" 1)
                      (const :tag "Tuesday" 2)
                      (const :tag "Wednesday" 3)
                      (const :tag "Thursday" 4)
                      (const :tag "Friday" 5)
                      (const :tag "Saturday" 6)
                      (const :tag "Sunday" 0)))
         (number :tag "From (hour)" :value 9)
         (number :tag "To (hour, exclusive)" :value 18))
  "Customize widget for a (DAYS FROM TO) time range.")

(defcustom overlook-categories
  '(("work"    ((1 2 3 4 5) 9 18))
    ("leisure" t))
  "Overlook categories, as (NAME PERIOD) entries.
Backend filters refer to NAME.  PERIOD says when the clock selects the
category, the first match winning:
- nil: never (`overlook-choose' only);
- t: always (\"the rest of the time\", so put it last);
- (DAYS FROM TO): DAYS is t or a list of weekdays (0 = Sunday ... 6 =
  Saturday), an empty list never matching; FROM and TO are decimal
  hours (9.5 is 9:30), TO excluded; FROM > TO crosses midnight, FROM =
  TO is invalid;
- a list of such ranges: when any matches."
  :group 'overlook
  :type
  `(repeat
    (list :tag "Overlook category"
          (string :tag "Name")
          (choice :tag "Active when"
                  (const :tag "Manual only (choose by name)" nil)
                  (const :tag "The rest of the time (put last)" t)
                  ,overlook--range-widget
                  (repeat :tag "Several time ranges (active if any matches)"
                          ,overlook--range-widget)))))

(defun overlook--range-p (x)
  "Non-nil if X is a valid (DAYS FROM TO) range."
  (pcase x
    (`(,days ,(and from (pred numberp)) ,(and to (pred numberp)))
     (and (/= from to)
          (or (eq days t)
              ;; Customize saves an empty day set as nil: never active.
              (and (listp days) (seq-every-p #'integerp days)))))))

(defun overlook--in-range-p (now days from to)
  "Non-nil if time NOW falls on DAYS, between hours FROM and TO."
  (let* ((dt   (decode-time now))
         (dow  (decoded-time-weekday dt))
         (hour (+ (decoded-time-hour dt) (/ (decoded-time-minute dt) 60.0)))
         (on   (lambda (day) (or (eq days t) (memq day days)))))
    (if (< from to)
        (and (funcall on dow) (<= from hour) (< hour to))
      ;; Across midnight, the morning part belongs to the previous day.
      (or (and (funcall on dow) (>= hour from))
          (and (funcall on (% (+ dow 6) 7)) (< hour to))))))

(defun overlook--period-active-p (period &optional now)
  "Non-nil if PERIOD matches time NOW; signal an error if it is malformed."
  (or (eq period t)
      (let ((ranges (if (overlook--range-p period) (list period) period)))
        (unless (and (listp ranges) (seq-every-p #'overlook--range-p ranges))
          (error "Overlook: malformed period %S (see `overlook-categories')"
                 period))
        (seq-some (lambda (r) (apply #'overlook--in-range-p now r)) ranges))))

(defun overlook--clock-name ()
  "Name of the first category whose period matches the current time."
  (car (seq-find (lambda (c) (overlook--period-active-p (cadr c)))
                 overlook-categories)))

;;;; Core: state

(defvar overlook--current 'auto
  "State: `auto' (follow the clock), `none', or a forced category name.")

(defun overlook-current-name ()
  "Name of the category in effect, or nil for no overlook."
  (pcase overlook--current
    ('none nil)
    ('auto (overlook--clock-name))
    (name  (car (assoc name overlook-categories)))))

(defun overlook--next-name (&optional stop)
  "Name of the category after the current one, the first after the last.
With STOP, return nil after the last one."
  (let* ((names (or (mapcar #'car overlook-categories)
                    (user-error "No overlook categories defined (see `overlook-categories')")))
         (tail  (member (overlook-current-name) names)))
    (or (cadr tail) (unless (and stop tail) (car names)))))

;;;; Core: backend registry and commands

(defvar overlook-apply-functions nil
  "Abnormal hook run with the name of the category now in effect, or nil.
Each backend adds a function making its view match.")

(defvar overlook--last-broadcast nil
  "Category name last passed to `overlook-apply-functions'.
Lets `overlook' push a category that became active since, rather than
clear it.")

(defun overlook--set (state)
  "Set `overlook--current' to STATE, run the backends and report."
  (setq overlook--current state)
  (let ((name (overlook-current-name)))
    (run-hook-with-args 'overlook-apply-functions name)
    (setq overlook--last-broadcast name)
    (message "Overlook: %s%s" (or name "none")
             (if overlook-apply-functions ""
               " (no backend wired; did you call `overlook-setup'?)"))))

;;;###autoload
(defun overlook ()
  "Follow the clock: apply the category matching the current time.
If the clock is already followed and its category applied, clear the
overlook instead; a category forced with `overlook-choose' is thus
first released, then cleared by a second call."
  (interactive)
  (let ((name (overlook--clock-name)))
    (if (and name
             (eq overlook--current 'auto)
             (equal name overlook--last-broadcast))
        (overlook-clear)
      (overlook--set 'auto))))

;;;###autoload
(defun overlook-choose (name)
  "Force category NAME, ignoring the clock until the next \\[overlook]."
  (interactive
   (let ((default (overlook--next-name)))
     (list (completing-read (format-prompt "Overlook" default)
                            overlook-categories nil t nil nil default))))
  (unless (assoc name overlook-categories)
    (user-error "Unknown overlook category: %s" name))
  (overlook--set name))

;;;###autoload
(defun overlook-clear ()
  "Remove the overlook: show everything again."
  (interactive)
  (overlook--set 'none))

;;;###autoload
(defun overlook-cycle ()
  "Force the next category; after the last one, clear the overlook."
  (interactive)
  (let ((name (overlook--next-name t)))
    (if name (overlook-choose name) (overlook-clear))))

;;;; Gnus backend
;;
;; Push-based: hides groups by unsubscribing them, saving each hidden
;; group's level to `overlook-gnus-state-file' so that clearing or
;; switching restores it -- even across sessions.  The overlook only
;; hides groups, never subscribes new ones.  Gnus is never loaded by
;; this section; everything is a no-op until Gnus is up.

(declare-function gnus-alive-p "gnus-util")
(declare-function gnus-group-level "gnus-group" (group))
(declare-function gnus-group-set-subscription "gnus-group" (group level &optional silent))
(declare-function gnus-group-list-groups "gnus-group" (&optional level unread lowest update))
(declare-function gnus-save-newsrc-file "gnus-start" (&optional force))
(defvar gnus-newsrc-alist)
(defvar gnus-newsrc-hashtb)
(defvar gnus-group-buffer)
(defvar gnus-level-subscribed)
(defvar gnus-level-default-unsubscribed)

(defcustom overlook-gnus-filters nil
  "Gnus groups each overlook category hides, as (NAME METHOD GROUPS) entries.
NAME is a category of `overlook-categories'; one with no entry here
shows every group.  METHOD is `only' (hide every group but GROUPS) or
`except' (hide GROUPS).  For example:

  ((\"work\"    only   (\"nnimap+work:INBOX\" \"nntp:gmane.emacs.devel\"))
   (\"leisure\" except (\"nnimap+work:INBOX\")))

Hiding unsubscribes a group; its level is restored afterwards."
  :group 'overlook
  :type
  '(repeat
    (list :tag "Gnus filter"
          (string :tag "Category name")
          (choice :tag "Method"
                  (const :tag "Only -- keep only the groups below, hide all others" only)
                  (const :tag "Except -- hide the groups below, keep all others" except))
          (repeat :tag "Groups" (string :tag "Group")))))

(defcustom overlook-gnus-sticky
  '("nndraft:drafts" "nndraft:delayed")
  "Full names of the groups no overlook ever hides."
  :group 'overlook
  :type '(repeat (string :tag "Group")))

(defcustom overlook-gnus-state-file
  (locate-user-emacs-file "overlook-gnus-state.el")
  "File keeping the levels of the hidden groups across sessions."
  :group 'overlook
  :type 'file)

(defvar overlook-gnus--saved-levels (make-hash-table :test #'equal)
  "Hash table GROUP -> level before the overlook hid it.")

(defun overlook-gnus--alive-p ()
  "Non-nil if Gnus is running."
  (and (fboundp 'gnus-alive-p) (gnus-alive-p)))

(defun overlook-gnus--save-state ()
  "Write the saved levels to `overlook-gnus-state-file'."
  (with-temp-file overlook-gnus-state-file
    (let (print-length print-level)
      (prin1 (map-pairs overlook-gnus--saved-levels) (current-buffer)))))

(defun overlook-gnus--load-state ()
  "Read the saved levels from `overlook-gnus-state-file'.
Keep a copy of an unreadable file and warn: it may be the only record
of groups still hidden."
  (let* ((file  (and (file-readable-p overlook-gnus-state-file)
                     overlook-gnus-state-file))
         (state (and file
                     (with-temp-buffer
                       (insert-file-contents file)
                       (and (> (buffer-size) 0)
                            (condition-case nil
                                (read (current-buffer))
                              (error t)))))))
    (cond
     ((not file))
     ((and (proper-list-p state)
           (seq-every-p (lambda (c)
                          (and (stringp (car-safe c)) (integerp (cdr c))))
                        state))
      (clrhash overlook-gnus--saved-levels)
      (pcase-dolist (`(,group . ,level) state)
        (puthash group level overlook-gnus--saved-levels)))
     (t
      (copy-file file (concat file ".corrupt") t)
      (display-warning
       'overlook
       (format "Unreadable state file %s, copied to %s.corrupt.
Groups hidden by a previous session may still be unsubscribed."
               file file))))))

(defun overlook-gnus--all-groups ()
  "Names of the groups Gnus knows, without its \"dummy.group\" placeholder."
  (delete "dummy.group" (delq nil (mapcar #'car gnus-newsrc-alist))))

(defun overlook-gnus--hidden (filter all sticky)
  "Groups hidden by FILTER, a (NAME METHOD GROUPS) entry or nil.
ALL lists every group, STICKY those never hidden."
  (pcase-let ((`(,_ ,method ,groups) filter))
    (seq-difference (if (eq method 'only) (seq-difference all groups) groups)
                    sticky)))

(defun overlook-gnus--set-level (group hide)
  "Hide GROUP if HIDE, else restore its saved level.
Return non-nil if anything changed.  Only a subscribed group is hidden,
only a hidden one restored."
  (let* ((known (gethash group gnus-newsrc-hashtb))
         (level (and known (gnus-group-level group)))
         (saved (gethash group overlook-gnus--saved-levels)))
    (cond
     ;; Even with SAVED: the user resubscribed GROUP by hand since, and
     ;; that level is the one to restore.
     ((and hide known (<= level gnus-level-subscribed))
      (puthash group level overlook-gnus--saved-levels)
      (gnus-group-set-subscription group gnus-level-default-unsubscribed t)
      t)
     ((and saved (not hide))
      ;; A group deleted while hidden only loses its saved level.
      (remhash group overlook-gnus--saved-levels)
      (and known (/= level saved)
           (gnus-group-set-subscription group saved t))
      t))))

(defun overlook-gnus--sync (hide)
  "Hide the groups in HIDE, restore the other hidden ones.
Return the groups changed."
  ;; A hash set keeps this linear with thousands of groups.
  (let ((set (make-hash-table :test #'equal :size (length hide))))
    (dolist (group hide) (puthash group t set))
    ;; `gnus-group-set-subscription' moves point in the current buffer.
    (with-current-buffer gnus-group-buffer
      (append
       (seq-filter (lambda (g) (overlook-gnus--set-level g t)) hide)
       (seq-filter (lambda (g) (overlook-gnus--set-level g nil))
                   (seq-remove (lambda (g) (gethash g set))
                               (map-keys overlook-gnus--saved-levels)))))))

(defun overlook-gnus-apply (name)
  "Make the Gnus groups match category NAME, nil for none.
For `overlook-apply-functions'.  Do nothing unless Gnus is running."
  (when (and (overlook-gnus--alive-p)
             (overlook-gnus--sync
              (overlook-gnus--hidden (assoc name overlook-gnus-filters)
                                     (overlook-gnus--all-groups)
                                     overlook-gnus-sticky)))
    ;; Both are costly, hence only after a change.
    (overlook-gnus--save-state)
    (with-current-buffer gnus-group-buffer
      (gnus-group-list-groups))))

(defun overlook-gnus--on-start ()
  "Apply the current overlook when Gnus starts.
Read the state file again: after `gnus-group-quit', it is the only
record of the groups the newsrc still hides."
  (overlook-gnus--load-state)
  (overlook-gnus-apply (overlook-current-name)))

(defun overlook-gnus--restore-on-exit ()
  "Restore every hidden group, in memory only, when Gnus exits.
Gnus then saves its newsrc, or not (`gnus-group-quit'); in that case the
state file, left alone, still tells which groups the newsrc hides."
  (when (overlook-gnus--alive-p)
    (overlook-gnus--sync nil)))

(defun overlook-gnus--clear-on-kill ()
  "Restore every hidden group and save the newsrc when Emacs is killed.
Gnus would not save it, and only a forced save writes it for sure."
  (when (and (overlook-gnus--alive-p) (overlook-gnus--sync nil))
    (overlook-gnus--save-state)
    (gnus-save-newsrc-file t)))

;;;###autoload
(defun overlook-gnus-setup ()
  "Wire the Gnus backend, without loading Gnus."
  (overlook-gnus--load-state)
  (add-hook 'overlook-apply-functions #'overlook-gnus-apply)
  (add-hook 'gnus-started-hook   #'overlook-gnus--on-start)
  (add-hook 'gnus-exit-gnus-hook #'overlook-gnus--restore-on-exit)
  (add-hook 'kill-emacs-hook     #'overlook-gnus--clear-on-kill))

(defun overlook-gnus-unsetup ()
  "Unwire the Gnus backend, restoring every hidden group first."
  (overlook-gnus-apply nil)
  (remove-hook 'overlook-apply-functions #'overlook-gnus-apply)
  (remove-hook 'gnus-started-hook   #'overlook-gnus--on-start)
  (remove-hook 'gnus-exit-gnus-hook #'overlook-gnus--restore-on-exit)
  (remove-hook 'kill-emacs-hook     #'overlook-gnus--clear-on-kill))

;;;; Org agenda backend
;;
;; Pull-based and non-destructive: a skip function, meant for
;; `org-agenda-skip-function-global', reads `overlook-current-name' on
;; every agenda construction and hides the entries the active category
;; does not select.  Applying a category just rebuilds the open
;; agendas.  Org is never loaded by this section.

(declare-function org-back-to-heading "org" (&optional invisible-ok))
(declare-function org-before-first-heading-p "org")
(declare-function org-get-heading "org" (&optional no-tags no-todo no-priority no-comment))
(declare-function org-up-heading-safe "org")
(declare-function org-get-category "org" (&optional pos force-refresh))
(declare-function org-get-tags "org" (&optional pos local))
(declare-function org-agenda-redo "org-agenda" (&optional all))
(declare-function outline-next-heading "outline")
(defvar org-agenda-skip-function-global)

(defconst overlook-org-agenda--matcher-widget
  '(choice
    (cons :tag "Headers (any level)" (const :format "" header)
          (repeat :tag "Headers" (string :tag "Heading title")))
    (cons :tag "Categories" (const :format "" category)
          (repeat :tag "Categories" (string :tag "Category")))
    (cons :tag "Tags" (const :format "" tag)
          (repeat :tag "Tags" (string :tag "Tag"))))
  "Customize widget for a (TYPE STRING...) entry matcher.")

(defcustom overlook-org-agenda-filters nil
  "Agenda entries each overlook category shows, as (NAME METHOD MATCHERS).
NAME is a category of `overlook-categories'; one with no entry here
shows every agenda entry.  METHOD is `only' (show only the entries
matching MATCHERS) or `except' (hide them).  MATCHERS is a list of
\(TYPE STRING...), an entry matching when it matches any of them:
- header: the title of the entry or of one of its ancestors;
- category: its Org category;
- tag: one of its tags, inherited ones included.
For example:

  ((\"work\"    only   ((header \"Work\")))
   (\"leisure\" except ((category \"Admin\") (tag \"work\"))))"
  :group 'overlook
  :type
  `(repeat
    (list :tag "Org agenda filter"
          (string :tag "Category name")
          (choice :tag "Method"
                  (const :tag "Only -- show only the matchers below" only)
                  (const :tag "Except -- hide the matchers below" except))
          (repeat :tag "Matchers" ,overlook-org-agenda--matcher-widget))))

(defcustom overlook-org-agenda-sticky nil
  "Matchers of the agenda entries no overlook ever hides.
Same format as the MATCHERS of `overlook-org-agenda-filters', as in
\((header \"Appointments\"))."
  :group 'overlook
  :type `(repeat ,overlook-org-agenda--matcher-widget))

(defvar overlook-org-agenda-inhibit nil
  "Non-nil shows every agenda entry, whatever the overlook.
Meant to be bound in the settings of a custom agenda command:

  (\"#\" \"To archive\" todo \"DONE|CANX\"
   ((overlook-org-agenda-inhibit t)))

Before Org 9.6, such settings are global: rebuilding several sticky
agendas at once may ignore the binding.")

(defun overlook-org-agenda--headings ()
  "Titles of the entry at point and of its ancestors.
Nil before the first heading."
  (unless (org-before-first-heading-p)
    (save-excursion
      (org-back-to-heading t)
      (cons (org-get-heading t t t t)
            (and (org-up-heading-safe) (overlook-org-agenda--headings))))))

(defun overlook-org-agenda--match-p (matchers)
  "Non-nil if the entry at point matches one of MATCHERS."
  (seq-some
   (lambda (m)
     (seq-intersection (cdr m)
                       (pcase (car m)
                         ('header   (overlook-org-agenda--headings))
                         ('category (list (org-get-category)))
                         ('tag      (org-get-tags)))))
   matchers))

(defun overlook-org-agenda-skip ()
  "Return where to skip to if the overlook hides the entry at point.
For `org-agenda-skip-function-global'."
  (pcase-let ((`(,_ ,method ,matchers)
               (and (not overlook-org-agenda-inhibit)
                    (assoc (overlook-current-name)
                           overlook-org-agenda-filters))))
    (and method
         (xor (eq method 'only) (overlook-org-agenda--match-p matchers))
         (not (overlook-org-agenda--match-p overlook-org-agenda-sticky))
         (save-excursion (or (outline-next-heading) (point-max))))))

(defun overlook-org-agenda-apply (&rest _)
  "Rebuild the open agendas, which `overlook-org-agenda-skip' filters.
For `overlook-apply-functions'."
  ;; A live prefix argument would make a tags view prompt again.
  (let ((current-prefix-arg nil) (inhibit-message t))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (derived-mode-p 'org-agenda-mode)
          (ignore-errors (org-agenda-redo t)))))))

(defvar overlook-org-agenda--wrapped nil
  "Cons (WRAPPER . ORIGINAL) when setup wrapped a nil or form value.
`overlook-org-agenda-unsetup' puts ORIGINAL back in
`org-agenda-skip-function-global'.")

;;;###autoload
(defun overlook-org-agenda-setup ()
  "Wire the Org agenda backend, without loading Org.
Add `overlook-org-agenda-skip' to `org-agenda-skip-function-global',
keeping the skip function or form already there."
  (add-hook 'overlook-apply-functions #'overlook-org-agenda-apply)
  (with-eval-after-load 'org-agenda
    (let ((skip org-agenda-skip-function-global))
      ;; Not after an unsetup, nor twice, nor when set there by hand.
      (when (and (memq #'overlook-org-agenda-apply overlook-apply-functions)
                 (not (eq skip #'overlook-org-agenda-skip))
                 (not (advice-function-member-p
                       #'overlook-org-agenda-skip skip)))
        ;; Org also accepts nil or a form, `add-function' does not.  A
        ;; symbol stays as is, even when its function is not defined yet.
        (when (or (null skip) (and (consp skip) (not (functionp skip))))
          (let ((wrapper (lambda () (eval skip t))))
            (setq overlook-org-agenda--wrapped (cons wrapper skip)
                  org-agenda-skip-function-global wrapper)))
        (add-function :after-until org-agenda-skip-function-global
                      #'overlook-org-agenda-skip)))))

(defun overlook-org-agenda-unsetup ()
  "Unwire the Org agenda backend and show every entry again.
Put `org-agenda-skip-function-global' back as setup found it."
  (remove-hook 'overlook-apply-functions #'overlook-org-agenda-apply)
  (when (bound-and-true-p org-agenda-skip-function-global)
    (remove-function org-agenda-skip-function-global
                     #'overlook-org-agenda-skip)
    (let ((skip org-agenda-skip-function-global))
      (cond ((eq skip #'overlook-org-agenda-skip)
             (setq org-agenda-skip-function-global nil))
            ((eq skip (car overlook-org-agenda--wrapped))
             (setq org-agenda-skip-function-global
                   (cdr overlook-org-agenda--wrapped))))))
  (setq overlook-org-agenda--wrapped nil)
  (overlook-org-agenda-apply))

;;;; Setup

;;;###autoload
(defun overlook-setup ()
  "Wire the Gnus and Org agenda backends, loading neither."
  (overlook-gnus-setup)
  (overlook-org-agenda-setup))

(defun overlook-unsetup ()
  "Unwire the Gnus and Org agenda backends."
  (overlook-gnus-unsetup)
  (overlook-org-agenda-unsetup))

(provide 'overlook)
;;; overlook.el ends here
