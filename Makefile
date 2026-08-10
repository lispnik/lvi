# Makefile for lvi.
#
# Targets:
#   make build   build the bin/lvi executable (default)
#   make test    load the test system and run the FiveAM suite
#   make deps    restore the vendored dependencies from ocicl.csv
#   make run     build and then edit FILE (make run FILE=notes.txt)
#   make clean   remove the executable and every compiled fasl
#
# LISP overrides the Lisp used, but lvi is SBCL-only: src/term.lisp uses
# sb-posix for termios and sb-alien for the TIOCGWINSZ ioctl.  Dependencies are
# resolved by ASDF through the usual ocicl setup; run `make deps` first if the
# ocicl/ directory is not there.

LISP ?= sbcl
BIN  := bin/lvi
FILE ?=

.PHONY: all build test deps run clean

all: build

# Restore the dependency sources pinned in ocicl.csv.  The lockfile is
# committed; ocicl/ is not.
deps:
	ocicl install

# Build the standalone editor via ASDF's program-op.  The output path and entry
# point are declared in the lvi/cli system.
build:
	$(LISP) --non-interactive --eval '(asdf:make :lvi/cli)'

# Run the suite, exiting non-zero if any check fails.  RUN-TESTS explains the
# failures and returns the status; fiveam:run! alone would print them but exit
# 0 either way, which is how a broken build stays green.
test:
	$(LISP) --non-interactive \
	  --eval '(asdf:load-system :lvi/test)' \
	  --eval '(uiop:quit (if (lvi/test:run-tests) 0 1))'

run: build
	./$(BIN) $(FILE)

clean:
	rm -rf bin
	rm -f *.fasl
	rm -rf $(HOME)/.cache/common-lisp/*/$(CURDIR)
