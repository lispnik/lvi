;;;; build.lisp — build the lvi executable
;;;;
;;;; SPDX-License-Identifier: MIT
;;;; Copyright (C) 2026 Matthew Kennedy <burnsidemk@gmail.com>
;;;;
;;;; Usage: sbcl --non-interactive --load build.lisp
;;;; Dependencies come from ocicl (via your ~/.sbclrc) or any ASDF source registry.

(require :asdf)
(asdf:load-system :lvi)
(sb-ext:save-lisp-and-die "lvi"
                          :executable t
                          :toplevel #'lvi:toplevel
                          :save-runtime-options t)
