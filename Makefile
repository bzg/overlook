# Makefile - byte-compile overlook.el and run its tests

# SPDX-FileCopyrightText: 2026 Bastien Guerry <bzg@gnu.org>
# SPDX-License-Identifier: GPL-3.0-or-later

EMACS ?= emacs

.PHONY: all compile test clean

all: compile

compile: overlook.elc

overlook.elc: overlook.el
	$(EMACS) -Q --batch -L . -f batch-byte-compile overlook.el

test:
	$(EMACS) -Q --batch -L . -l overlook-tests.el -f ert-run-tests-batch-and-exit

clean:
	rm -f overlook.elc overlook-tests.elc
