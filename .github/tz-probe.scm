;;; Temporary diagnostic for time zone handling on 64-bit Windows,
;;; where srfi-19.test and time.test see TZ changes ignored.

(use-modules (ice-9 format))

(define (show label thunk)
  (format #t "~28a ~s~%" label
          (catch #t thunk (lambda args (cons 'exception args)))))

(define (probe tz)
  (format #t "--- TZ=~a~%" tz)
  (putenv (string-append "TZ=" tz))
  (tzset)
  (show "getenv TZ" (lambda () (getenv "TZ")))
  (let ((tm (localtime 991396800)))     ; 2001-06-01 12:00 UTC
    (show "localtime gmtoff isdst zone"
          (lambda () (list (tm:gmtoff tm) (tm:isdst tm) (tm:zone tm))))
    (show "localtime hour" (lambda () (tm:hour tm)))
    (show "strftime %z %Z" (lambda () (strftime "%z %Z" tm)))
    (show "mktime" (lambda () (car (mktime tm))))
    (show "mktime gmtoff" (lambda () (tm:gmtoff (cdr (mktime tm))))))
  (when (defined? 'strptime)
    (for-each
     (lambda (str)
       (show (string-append "strptime %s " str)
             (lambda ()
               (let ((r (strptime "%s" str)))
                 (list (tm:year (car r)) (tm:hour (car r))
                       (tm:gmtoff (car r)) (cdr r))))))
     '("0" "86400" "991396800")))
  (let ((tm (localtime 0 tz)))
    (show "localtime with zone arg"
          (lambda () (list (tm:gmtoff tm) (tm:isdst tm) (tm:zone tm))))))

(show "initial TZ" (lambda () (getenv "TZ")))
(show "current-time" current-time)
(show "time_t past 2038" (lambda () (tm:year (gmtime 4102444800))))
(for-each probe '("GMT+0" "EST+5" "EST5EDT" "PST8PDT"))
(let ((t (localtime (current-time))))
  (set-tm:zone t "ZOW")
  (set-tm:isdst t 0)
  (show "strftime %Z with ZOW" (lambda () (strftime "%Z" t))))
