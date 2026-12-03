(use-modules (weft state) (json) (srfi srfi-64))
(test-begin "state")
(define runner (test-runner-current))

(define (refused? thunk) (catch #t (lambda () (thunk) #f) (lambda _ #t)))
(define (tagged-string text) (scm->json-string (vector "string" text)))
(define over-default (make-string 131073 #\a))
(define at-owner (make-string owner-string-limit #\a))
(define over-owner (make-string (+ owner-string-limit 1) #\a))

(test-assert "ordinary data keeps the 128 KiB string bound" (data? (make-string 131072 #\a)))
(test-assert "ordinary data refuses a longer string" (not (data? over-default)))
(test-assert "the default codec refuses to encode an overlong string"
  (refused? (lambda () (encode-data over-default))))
(test-assert "the default codec refuses to decode an overlong string"
  (refused? (lambda () (decode-data (tagged-string over-default)))))
(test-equal "an explicit owner budget round-trips an artifact-sized string" at-owner
  (decode-data (encode-data at-owner #:string-limit owner-string-limit) 1048576 #:string-limit owner-string-limit))
(test-assert "the owner budget still refuses past its limit on encode"
  (refused? (lambda () (encode-data over-owner #:string-limit owner-string-limit))))
(test-assert "the owner budget still refuses past its limit on decode"
  (refused? (lambda () (decode-data (tagged-string over-owner) 1048576 #:string-limit owner-string-limit))))
(test-assert "the owner budget does not lift the document limit"
  (refused? (lambda () (decode-data (tagged-string at-owner) 65536 #:string-limit owner-string-limit))))
(test-equal "ordinary values round-trip unchanged" '(a "b" #(1 2) (c . #t))
  (decode-data (encode-data '(a "b" #(1 2) (c . #t)))))

(define failures (test-runner-fail-count runner))
(test-end "state")
(exit (if (zero? failures) 0 1))
