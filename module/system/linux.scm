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

(define nosys
  (let ((error-string (list (strerror ENOSYS)))
        (errorno (list ENOSYS)))
    (lambda (subr)
      (throw 'system-error subr "~A" error-string errorno))))

;;; Stubs if not on linux.
(define (clone . args)
  (nosys "clone"))

(eval-when (load eval compile)
  (when (string-contains %host-type "-linux-")
    (load-extension (string-append "libguile-" (effective-version))
                    "scm_init_linux_builtins")))
