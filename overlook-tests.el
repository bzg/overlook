;;; overlook-tests.el --- Tests for overlook.el  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Bastien Guerry

;; Author: Bastien Guerry <bzg@gnu.org>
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

;; Run with:
;;
;;   emacs -Q --batch -L . -l overlook-tests.el -f ert-run-tests-batch-and-exit
;;
;; Gnus is loaded but never started: within each test, the functions
;; touching its state are replaced by fakes working on a newsrc built
;; by that test.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'gnus)
(require 'gnus-group)
(require 'gnus-start)
(require 'org)
(require 'org-agenda)
(require 'overlook)

(defvar overlook-tests--log nil)
(defun overlook-tests--time (d h &optional m) (encode-time (list 0 (or m 0) h d 11 2026 nil -1 nil))) ; 17 = Tuesday
(defun overlook-tests--levels () (sort (mapcar (lambda (e) (cons (car e) (cadr e))) (cdr gnus-newsrc-alist))
                          (lambda (a b) (string< (car a) (car b)))))
(defun overlook-tests--saved () (let (l) (maphash (lambda (k v) (push (cons k v) l)) overlook-gnus--saved-levels)
                     (sort l (lambda (a b) (string< (car a) (car b))))))
(defun overlook-tests--file () (with-temp-buffer (insert-file-contents overlook-gnus-state-file)
                    (sort (read (current-buffer)) (lambda (a b) (string< (car a) (car b))))))
(defmacro overlook-tests--gnus (&rest body)
  `(let* ((gnus-newsrc-alist (list (list "dummy.group" 0) (list "a" 3) (list "b" 2) (list "c" 3)
                                   (list "u" 7) (list "nndraft:drafts" 1)))
          (gnus-newsrc-hashtb (make-hash-table :test #'equal))
          (gnus-zombie-list nil) (overlook-tests--log nil)
          (overlook-gnus-state-file (make-temp-file "ovl"))
          (overlook-gnus--saved-levels (make-hash-table :test #'equal))
          (overlook-gnus-sticky '("nndraft:drafts"))
          (overlook-gnus-filters '(("work" only ("a")) ("leisure" except ("a" "nndraft:drafts" "ghost")))))
     (dolist (e gnus-newsrc-alist) (puthash (car e) (list 0 e) gnus-newsrc-hashtb))
     ;; Fakes, undone on exit: the real functions must survive a run in
     ;; the session where Gnus lives.
     (cl-letf (((symbol-function 'gnus-alive-p) (lambda () t))
               ((symbol-function 'gnus-group-set-subscription)
                (lambda (g l &optional _s) (push (list 'sub g l) overlook-tests--log)
                  (setcar (cdr (nth 1 (gethash g gnus-newsrc-hashtb))) l)))
               ((symbol-function 'gnus-group-list-groups)
                (lambda (&rest _) (push 'list overlook-tests--log)))
               ((symbol-function 'gnus-save-newsrc-file)
                (lambda (&rest a) (push (cons 'newsrc a) overlook-tests--log))))
       (unwind-protect
           (with-temp-buffer
             (let ((gnus-group-buffer (buffer-name))) ,@body))
         (dolist (f (list overlook-gnus-state-file (concat overlook-gnus-state-file ".corrupt")))
           (ignore-errors (delete-file f)))))))
(defmacro overlook-tests--with-fn (symbol function &rest body)
  "Run BODY with SYMBOL's function definition set to FUNCTION."
  (declare (indent 2))
  (let ((old (make-symbol "old")))
    `(let ((,old (symbol-function ,symbol)))
       (unwind-protect (progn (fset ,symbol ,function) ,@body)
         (fset ,symbol ,old)))))
(defmacro overlook-tests--at (time &rest body)
  `(let ((overlook-tests--now ,time) (overlook-tests--dt (symbol-function 'decode-time)))
     (overlook-tests--with-fn 'decode-time
         (lambda (&optional time &rest r)
           (apply overlook-tests--dt (or time overlook-tests--now) r))
       ,@body)))
(defmacro overlook-tests--core (&rest body)
  `(let ((overlook-categories '(("work" ((1 2 3 4 5) 9 18)) ("night" (t 22 6)) ("manual" nil) ("leisure" t)))
         (overlook--current 'auto) (overlook--last-broadcast nil) (overlook-apply-functions nil)
         (inhibit-message t))
     ,@body))

(ert-deftest overlook-tests-period ()
  (let ((p '((1 2 3 4 5) 9 18)))
    (should (overlook--period-active-p p (overlook-tests--time 17 9)))
    (should (overlook--period-active-p p (overlook-tests--time 17 17 59)))
    (should-not (overlook--period-active-p p (overlook-tests--time 17 18)))
    (should-not (overlook--period-active-p p (overlook-tests--time 17 8 59)))
    (should-not (overlook--period-active-p p (overlook-tests--time 15 10))))
  (should (overlook--period-active-p '(t 9.5 10) (overlook-tests--time 15 9 30)))
  (should-not (overlook--period-active-p '(t 9.5 10) (overlook-tests--time 15 9 29)))
  ;; crossing midnight, Fri(5) night only
  (let ((p '((5) 22 6)))
    (should (overlook--period-active-p p (overlook-tests--time 20 23)))
    (should (overlook--period-active-p p (overlook-tests--time 21 5)))
    (should-not (overlook--period-active-p p (overlook-tests--time 21 6)))
    (should-not (overlook--period-active-p p (overlook-tests--time 21 23)))
    (should-not (overlook--period-active-p p (overlook-tests--time 20 5))))
  (should (overlook--period-active-p '((6) 22 6) (overlook-tests--time 22 3))) ; sat night -> sunday
  (should (overlook--period-active-p '(t 22 6) (overlook-tests--time 17 2)))
  (should-not (overlook--period-active-p '(t 22 6) (overlook-tests--time 17 12)))
  (should (overlook--period-active-p t)) (should-not (overlook--period-active-p nil))
  ;; no day selected (what Customize saves): never active, no error
  (should-not (overlook--period-active-p '(nil 9 18) (overlook-tests--time 17 10)))
  (should-not (overlook--period-active-p '((nil 9 18) (nil 22 6)) (overlook-tests--time 17 10)))
  (let ((p '(((1 2 3 4 5) 9 12) ((1 2 3 4 5) 14 18))))
    (should (overlook--period-active-p p (overlook-tests--time 17 15)))
    (should-not (overlook--period-active-p p (overlook-tests--time 17 13))))
  (dolist (bad '(foo (t 9) (t 9 9) ((1) "9" 18) ((t 9 18) foo) (t 9 18 3) ((a) 9 18)))
    (should-error (overlook--period-active-p bad (overlook-tests--time 17 10)))))

(ert-deftest overlook-tests-core ()
  (overlook-tests--core
   (let (seen)
     (add-hook 'overlook-apply-functions (lambda (n) (push n seen)))
     (overlook-tests--at (overlook-tests--time 17 10)
       (should (equal (overlook-current-name) "work"))
       (overlook) (should (eq overlook--current 'auto)) (should (equal seen '("work")))
       (overlook) (should (eq overlook--current 'none)) (should (equal (car seen) nil))
       (should-not (overlook-current-name))
       (overlook) (should (eq overlook--current 'auto))
       (overlook-choose "work") (should (equal overlook--current "work"))
       (overlook) (should (eq overlook--current 'auto))
       (overlook) (should (eq overlook--current 'none))
       (overlook-clear)
       (overlook-cycle) (should (equal overlook--current "work"))
       (overlook-cycle) (overlook-cycle) (overlook-cycle) (should (equal overlook--current "leisure"))
       (overlook-cycle) (should (eq overlook--current 'none))
       (overlook-cycle) (should (equal overlook--current "work"))
       (should-error (overlook-choose "nope") :type 'user-error)
       (setq overlook--current "gone") (should-not (overlook-current-name))
       (overlook-cycle) (should (equal overlook--current "work")))
     (overlook-tests--at (overlook-tests--time 17 23)
       (setq overlook--current 'auto) (should (equal (overlook-current-name) "night"))
       (setq overlook--last-broadcast "work")
       (overlook) (should (eq overlook--current 'auto)) (should (equal overlook--last-broadcast "night")))
     (overlook-tests--at (overlook-tests--time 17 10)
       (let ((overlook-categories '(("work" ((1) 9 18)))))
         (setq overlook--current 'auto) (should-not (overlook-current-name))
         (overlook) (overlook) (should (eq overlook--current 'auto))))
     (let ((overlook-categories nil))
       (should-error (overlook-cycle) :type 'user-error)
       (should-error (call-interactively #'overlook-choose) :type 'user-error)))))

(ert-deftest overlook-tests-gnus ()
  (overlook-tests--gnus
   ;; from another buffer: the sync runs in the group buffer
   (let ((group (current-buffer)) seen)
     (cl-letf* ((sub (symbol-function 'gnus-group-set-subscription))
                ((symbol-function 'gnus-group-set-subscription)
                 (lambda (&rest a) (push (current-buffer) seen) (apply sub a))))
       (with-temp-buffer (overlook-gnus-apply "work")))
     (should seen) (should (seq-every-p (lambda (b) (eq b group)) seen)))
   (should (equal (overlook-tests--levels) '(("a" . 3) ("b" . 6) ("c" . 6) ("nndraft:drafts" . 1) ("u" . 7))))
   (should (equal (overlook-tests--saved) '(("b" . 2) ("c" . 3)))) (should (equal (overlook-tests--file) (overlook-tests--saved)))
   (should (memq 'list overlook-tests--log))
   (setq overlook-tests--log nil) (overlook-gnus-apply "work") (should-not overlook-tests--log)
   (overlook-gnus-apply "leisure")
   (should (equal (overlook-tests--levels) '(("a" . 6) ("b" . 2) ("c" . 3) ("nndraft:drafts" . 1) ("u" . 7))))
   (should (equal (overlook-tests--file) '(("a" . 3))))
   ;; manual resubscribe while hidden: fresh level wins
   (funcall 'gnus-group-set-subscription "a" 1) (overlook-gnus-apply "leisure")
   (should (equal (overlook-tests--saved) '(("a" . 1))))
   ;; deleted while hidden
   (puthash "zz" 4 overlook-gnus--saved-levels)
   (setq overlook-tests--log nil) (overlook-gnus-apply "leisure")
   (should (equal (overlook-tests--saved) '(("a" . 1)))) (should (equal (overlook-tests--file) '(("a" . 1))))
   (overlook-gnus-apply "unknown")
   (should (equal (overlook-tests--levels) '(("a" . 1) ("b" . 2) ("c" . 3) ("nndraft:drafts" . 1) ("u" . 7))))
   (should-not (overlook-tests--saved)) (should-not (overlook-tests--file))
   (setq overlook-tests--log nil) (overlook-gnus-apply nil) (should-not overlook-tests--log)
   ;; exit: memory only
   (overlook-gnus-apply "work") (setq overlook-tests--log nil)
   (overlook-gnus--restore-on-exit)
   (should (equal (cdr (assoc "b" (overlook-tests--levels))) 2)) (should-not (overlook-tests--saved))
   (should (equal (overlook-tests--file) '(("b" . 2) ("c" . 3)))) (should-not (assq 'newsrc overlook-tests--log))
   ;; kill
   (overlook-gnus-apply "work") (setq overlook-tests--log nil)
   (overlook-gnus--clear-on-kill)
   (should (equal (cdr (assoc "c" (overlook-tests--levels))) 3)) (should-not (overlook-tests--file))
   (should (equal (assq 'newsrc overlook-tests--log) '(newsrc t)))
   (setq overlook-tests--log nil) (overlook-gnus--clear-on-kill) (should-not overlook-tests--log)
   ;; restored at same level: no subscription call but cell dropped
   (puthash "a" 1 overlook-gnus--saved-levels) (setq overlook-tests--log nil) (overlook-gnus-apply nil)
   (should-not (assq 'sub overlook-tests--log)) (should-not (overlook-tests--saved)) (should (memq 'list overlook-tests--log))))

(ert-deftest overlook-tests-gnus-state ()
  (overlook-tests--gnus
   ;; Gnus restarted after `gnus-group-quit': only the file knows
   (with-temp-file overlook-gnus-state-file (insert "((\"b\" . 2))"))
   (funcall 'gnus-group-set-subscription "b" 6)
   (let ((overlook--current 'none)) (overlook-gnus--on-start))
   (should (equal (cdr (assoc "b" (overlook-tests--levels))) 2))
   (should-not (overlook-tests--saved)) (should-not (overlook-tests--file))
   (with-temp-file overlook-gnus-state-file (insert "((\"b\" . 2))"))
   (overlook-gnus--load-state) (should (equal (overlook-tests--saved) '(("b" . 2))))
   (with-temp-file overlook-gnus-state-file)
   (overlook-gnus--load-state) (should-not (overlook-tests--saved))
   (puthash "k" 1 overlook-gnus--saved-levels)
   (dolist (bad '("((\"b\" . 2)" "foo" "((b . 2))" "((\"b\" . \"2\"))" "  " "(\"b\" . 2)"))
     (with-temp-file overlook-gnus-state-file (insert bad))
     (ignore-errors (delete-file (concat overlook-gnus-state-file ".corrupt")))
     (let ((warned nil))
       (overlook-tests--with-fn 'display-warning (lambda (&rest _) (setq warned t))
         (overlook-gnus--load-state))
       (should warned)
       (should (file-exists-p (concat overlook-gnus-state-file ".corrupt")))
       (should (equal (overlook-tests--saved) '(("k" . 1))))))
   ;; no state file: nothing loaded, nothing lost
   (delete-file overlook-gnus-state-file)
   (overlook-gnus--load-state) (should (equal (overlook-tests--saved) '(("k" . 1))))))

(defmacro overlook-tests--org (&rest body)
  `(with-temp-buffer
     (insert "#+CATEGORY: Home\n* Work [1/2]\n** TODO Sub :x:\n*** Deep\n* Admin :adm:\n:PROPERTIES:\n:CATEGORY: Admin\n:END:\n** Appointments\nbody\n* Other\n")
     (let ((org-inhibit-startup t)) (org-mode))
     (let ((overlook-categories '(("work" t))) (overlook--current "work")
           (overlook-org-agenda-sticky nil) (overlook-org-agenda-inhibit nil))
       ,@body)))
(defun overlook-tests--skip (re) (goto-char (point-min)) (re-search-forward re) (overlook-org-agenda-skip))
(defun overlook-tests--hidden () (seq-filter #'overlook-tests--skip '("Work" "Sub" "Deep" "Admin" "Appointments" "body" "Other")))

(ert-deftest overlook-tests-org ()
  (overlook-tests--org
   (let ((overlook-org-agenda-filters nil)) (should-not (overlook-tests--hidden)))
   (let ((overlook-org-agenda-filters '(("work" only ((header "Work [1/2]"))))))
     (should (equal (overlook-tests--hidden) '("Admin" "Appointments" "body" "Other")))
     (should (= (overlook-tests--skip "Other") (point-max)))
     ;; before the first heading: hidden, no error
     (should (integerp (progn (goto-char (point-min)) (overlook-org-agenda-skip))))
     (let ((overlook-org-agenda-sticky '((header "Work [1/2]"))))
       (should (integerp (progn (goto-char (point-min)) (overlook-org-agenda-skip)))))
     (should (= (overlook-tests--skip "Admin") (save-excursion (goto-char (point-min)) (re-search-forward "^\\*\\* App") (line-beginning-position))))
     (let ((overlook-org-agenda-sticky '((header "Appointments"))))
       (should (equal (overlook-tests--hidden) '("Admin" "Other"))))
     (let ((overlook-org-agenda-inhibit t)) (should-not (overlook-tests--hidden)))
     (let ((overlook--current 'none)) (should-not (overlook-tests--hidden))))
   (let ((overlook-org-agenda-filters '(("work" only ((header "Work"))))))
     (should (equal (length (overlook-tests--hidden)) 7)))
   (let ((overlook-org-agenda-filters '(("work" except ((category "Admin") (tag "x"))))))
     (should (equal (overlook-tests--hidden) '("Sub" "Deep" "Admin" "Appointments" "body"))))
   (let ((overlook-org-agenda-filters '(("work" except ((tag "adm") (header "Deep" "Other"))))))
     (should (equal (overlook-tests--hidden) '("Deep" "Admin" "Appointments" "body" "Other"))))
   (let ((overlook-org-agenda-filters '(("work" only nil))))
     (should (equal (length (overlook-tests--hidden)) 7)))
   (let ((overlook-org-agenda-filters '(("work" except nil)))) (should-not (overlook-tests--hidden)))))

(ert-deftest overlook-tests-org-setup ()
  (overlook-tests--org
   (let ((overlook-org-agenda-filters '(("work" only ((header "Other")))))
         (overlook-apply-functions nil))
     (dolist (init (list nil (lambda () (and (looking-at-p ".*Other") 42)) '(and (looking-at-p ".*Other") 42)))
       (let ((org-agenda-skip-function-global init))
         (overlook-org-agenda-setup) (overlook-org-agenda-setup)
         (should (memq #'overlook-org-agenda-apply overlook-apply-functions))
         (goto-char (point-min)) (forward-line 1)
         (should (integerp (org-agenda-skip-eval org-agenda-skip-function-global)))
         (re-search-forward "Other") (beginning-of-line)
         (should (eq (org-agenda-skip-eval org-agenda-skip-function-global) (and init 42)))
         (overlook-org-agenda-unsetup)
         (should (eq org-agenda-skip-function-global init))
         (should-not (memq #'overlook-org-agenda-apply overlook-apply-functions))
         (goto-char (point-min)) (forward-line 1)
         (should-not (and org-agenda-skip-function-global (org-agenda-skip-eval org-agenda-skip-function-global)))
         (re-search-forward "Other") (beginning-of-line)
         (should (eq (and org-agenda-skip-function-global (org-agenda-skip-eval org-agenda-skip-function-global)) (and init 42)))))
     ;; a symbol whose function is defined after setup
     (let ((org-agenda-skip-function-global 'overlook-tests--late))
       (unwind-protect
           (progn
             (fmakunbound 'overlook-tests--late)
             (overlook-org-agenda-setup)
             (defalias 'overlook-tests--late (lambda () (and (looking-at-p ".*Other") 42)))
             (goto-char (point-min)) (forward-line 1)
             (should (integerp (org-agenda-skip-eval org-agenda-skip-function-global)))
             (re-search-forward "Other") (beginning-of-line)
             (should (eq (org-agenda-skip-eval org-agenda-skip-function-global) 42))
             (overlook-org-agenda-unsetup)
             (should (eq org-agenda-skip-function-global 'overlook-tests--late)))
         (fmakunbound 'overlook-tests--late)))
     ;; the skip function set by hand: not stacked, and unsetup clears it
     (let ((org-agenda-skip-function-global #'overlook-org-agenda-skip))
       (overlook-org-agenda-setup)
       (should (eq org-agenda-skip-function-global #'overlook-org-agenda-skip))
       (overlook-org-agenda-unsetup)
       (should-not org-agenda-skip-function-global)))))

(provide 'overlook-tests)
;;; overlook-tests.el ends here
