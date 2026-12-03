(use-modules (weft transport) (srfi srfi-64))

(test-begin "transport-request")
(define runner (test-runner-current))
(define module (resolve-module '(weft transport)))
(define names '(transport-open transport-write transport-read transport-close))
(define originals (map (lambda (name) (module-ref module name)) names))
(define opened '())
(define escape #f)
(define fail? #f)

(dynamic-wind
  (lambda ()
    (for-each
      (lambda (name procedure) (module-set! module name procedure))
      names
      (list
        (lambda (arguments)
          (let ((client (vector '() #f)))
            (set! opened (cons client opened))
            client))
        (lambda (client request)
          (vector-set! client 0 (append (vector-ref client 0) (list request))))
        (lambda (client)
          (when escape (escape 'escaped))
          (when fail? (error "Read failed"))
          (let ((reply (car (vector-ref client 0))))
            (vector-set! client 0 (cdr (vector-ref client 0)))
            reply))
        (lambda (client) (vector-set! client 1 #t)))))
  (lambda ()
    (test-equal "nonlocal escape leaves the request" 'escaped
      (call-with-current-continuation
        (lambda (return)
          (set! escape return)
          (transport-request "/test/escape" 'old))))
    (set! escape #f)
    (test-assert "escaped request closes its stream" (vector-ref (car opened) 1))
    (test-equal "next request cannot consume the abandoned reply" 'new
      (transport-request "/test/escape" 'new))
    (test-equal "successful stream is reused" 'again
      (transport-request "/test/escape" 'again))
    (test-equal "only the escaped stream is replaced" 2 (length opened))
    (set! fail? #t)
    (test-error "read failure propagates" #t
      (transport-request "/test/escape" 'failed))
    (set! fail? #f)
    (test-assert "failed stream is closed" (vector-ref (car opened) 1))
    (test-equal "request after failure gets a clean reply" 'fresh
      (transport-request "/test/escape" 'fresh)))
  (lambda ()
    (for-each (lambda (name procedure) (module-set! module name procedure)) names originals)))
(test-end "transport-request")
(exit (if (zero? (test-runner-fail-count runner)) 0 1))
