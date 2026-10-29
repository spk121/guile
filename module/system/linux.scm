;;; SPDX-License-Identifier: LGPL-3.0-or-later
;;;
;;; Copyright (c) 2026 Olivier Dion <olivier.dion@polymtl.ca>
;;;
;;; Commentary:
;;;
;;; Linux specific stuffs.
;;;
;;; Code:

(define-module (system linux)
  #:export (clone))

(eval-when (load eval compile)
  (load-extension (string-append "libguile-" (effective-version))
                  "scm_init_linux_builtins"))
