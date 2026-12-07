;;; Temporary diagnostic for "fluids are GC'd" in fluids.test.
;;;
;;; Guards N objects of several kinds and counts how many the guardian
;;; returns after some collections.  If fluids are retained but pairs
;;; and vectors are not, something holds fluids; if every kind is
;;; retained about equally, it is conservative scanning.

(use-modules (ice-9 format))

(define n 100)

(define kinds
  `(("pair" . ,(lambda () (cons 1 2)))
    ("vector" . ,(lambda () (make-vector 2 #f)))
    ("fluid" . ,(lambda () (make-fluid)))
    ("unbound-fluid" . ,(lambda () (make-unbound-fluid)))
    ("thread-local-fluid" . ,(lambda () (make-thread-local-fluid)))
    ("fluid-ref'd" . ,(lambda () (let ((f (make-fluid))) (fluid-ref f) f)))
    ("fluid-set" . ,(lambda () (let ((f (make-fluid))) (fluid-set! f 1) f)))
    ("with-fluids" . ,(lambda () (let ((f (make-fluid)))
                                   (with-fluids ((f 1)) (fluid-ref f))
                                   f)))))

(define (guard-n! g make)
  (let lp ((i 0))
    (when (< i n)
      (g (make))
      (lp (1+ i)))))

(define (drain g)
  (let lp ((count 0))
    (if (g) (lp (1+ count)) count)))

(define (probe name make)
  (let ((g (make-guardian)))
    (guard-n! g make)
    (let lp ((round 0) (total 0))
      (if (= round 10)
          (format #t "~20a ~3d/~d collected~%" name total n)
          (begin
            (iota 10000)
            (gc)
            (lp (1+ round) (+ total (drain g))))))))

;; Exactly the shape of the test in fluids.test.
(define (fluids-test-shape)
  (let ((g (make-guardian)))
    (g (make-fluid))
    (let loop ((i 0))
      (iota 10000)
      (cond
       ((= i 100) #f)
       ((fluid? (g)) #t)
       (else (sleep 0) (gc) (loop (1+ i)))))))

(format #t "host ~a, threads ~a~%" %host-type (provided? 'threads))
(for-each (lambda (k) (probe (car k) (cdr k))) kinds)
(format #t "fluids.test shape: ~a~%" (fluids-test-shape))
