(format #f "~y" 1)

(define-module
  (test-suite analyze-example)
  #:use-module (ice-9 q)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 format)
  #:export (foo)
  )

(format #f "foo~a ~abar")

(format #f "foo~{~abar" (list 1))
(format #f "foo~[~abar" 1)
(format #f "foo~;bar")
(format #f "foo~]bar")
(format 1 "1")
(format #f 1)
(let ((fmt (const "foo")))
  (format #f (fmt)))

(format)

(define (buz) #f)

(define buz 1)

(define bol
  (let ((bar #f))
    (define bar bar)
    1))

(define (foo)
  (let ((x 2))
    (let* ((y 1)
           (y 2))
      (bar))))

(+ x)

(define x (make-q))

(define make-q (const 1))

(define (try-arity)
  (const)
  (let ((lexical-const (lambda (x) (lambda () x))))
    (lexical-const)))

(case 1
  ((1) 1)
  ((1) 2))

(case 1
  (("1") 1))
