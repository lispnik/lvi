# Makefile for lvi
#
# SPDX-License-Identifier: MIT
# Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
#
# Dependencies (cl-ppcre, fiveam) are fetched by ocicl through the ocicl
# runtime loaded from ~/.sbclrc. Run `ocicl install` once to fetch the
# versions locked in ocicl.csv.

SBCL ?= sbcl
PREFIX ?= $(HOME)/.local

SOURCES := lvi.asd $(wildcard src/*.lisp) $(wildcard src/hex/*.lisp)

.PHONY: all test install clean deps

all: lvi

# The heap size is saved into the executable; SBCL's default (often 1GB) is too
# small to edit files of a few tens of megabytes.
HEAP ?= 8GB

lvi: $(SOURCES) build.lisp
	$(SBCL) --dynamic-space-size $(HEAP) --non-interactive --load build.lisp

test:
	$(SBCL) --non-interactive \
	  --eval '(require :asdf)' \
	  --eval '(handler-case (asdf:test-system :lvi) (error (e) (format t "~&~A~%" e) (uiop:quit 1)))'

deps:
	ocicl install cl-ppcre swank fiveam

install: lvi
	install -d $(PREFIX)/bin
	install -m 755 lvi $(PREFIX)/bin/lvi

clean:
	rm -f lvi
	find . -name '*.fasl' -delete
