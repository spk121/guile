;;;; test-suite/data.scm --- test data
;;;; coding: utf-8
;;;;
;;;; Copyright (C) 2023 Free Software Foundation, Inc.
;;;;
;;;; This program is free software; you can redistribute it and/or
;;;; modify it under the terms of the GNU Lesser General Public
;;;; License as published by the Free Software Foundation; either
;;;; version 3, or (at your option) any later version.
;;;;
;;;; This program is distributed in the hope that it will be useful,
;;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;;; GNU Lesser General Public License for more details.
;;;;
;;;; You should have received a copy of the GNU Lesser General Public
;;;; License along with this software; see the file COPYING.LESSER.
;;;; If not, write to the Free Software Foundation, Inc., 51 Franklin
;;;; Street, Fifth Floor, Boston, MA 02110-1301 USA

(define-module (test-suite data)
  ;; Limit external dependencies to minimize entanglements with the code
  ;; being tested.
  :use-module ((ice-9 match) :select (match-lambda*))
  :use-module ((srfi srfi-1) :select (unfold))
  :export (long-random-string
           random-char
           random-mutable-string
           random-string
           short-random-string))

(define designated-unicode-chars (char-set->string char-set:designated))

(define random-char
  (match-lambda*
    (() (random-char designated-unicode-chars))
    ((source) (string-ref source (1+ (random (1- (string-length source))))))))

(set-procedure-property!
 random-char 'documentation
 "Return a random character from the source string.  When the source is
not specified, defaults to all the characters in char-set:designated.")

(define random-mutable-string
  ;; Avoid dependencies so that it'll be more suitable for testing.
  (match-lambda*
    ((min) (random-string min (1+ min) designated-unicode-chars))
    ((min max) (random-string min max designated-unicode-chars))
    ((min max source)
     (let ((range (- max min)))
       (when (negative? range)
         (scm-error 'out-of-range 'random-string
                    "min (~a) must not be greater than max (~a)"
                    (list min max) (list min max)))
       (let ((len (if (positive? range)
                      (+ min (random (1+ (- max min))))
                      min)))
         (apply string (unfold (lambda (i) (= i len))
                               (lambda (_) (random-char source))
                               1+ 0)))))))

(define random-string
  ;; Avoid dependencies so that it'll be more suitable for testing.
  (match-lambda*
    ((min) (random-string min min designated-unicode-chars))
    ((min max) (random-string min max designated-unicode-chars))
    ((min max source)
     (substring/read-only (random-mutable-string min max source)))))

(set-procedure-property!
 random-string 'documentation
 "Return a random string of at least min chars, and at most max from the
given source string.  When max is not specified, defaults to min.  When
the source is not specified, defaults to all the characters in
char-set:designated.")


;; Include at least one internal null fairly often
(define short-random-string
  (if (odd? (random 10))
      (random-string 5 15)
      (string-append (random-string 0 7) (string #\null) (random-string 0 7))))

;; The long string is over 4k to try to catch most stack optimizations, etc.
;; FIXME: common (private) C and Scheme value (e.g. SCM_I_MAX_STACK_ALLOC)?
(define long-random-string (random-string (1+ (* 1024 4)) (* 1024 5)))
