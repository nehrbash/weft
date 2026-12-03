(define-module (weft database)
  #:use-module (weft transport)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-1)
  #:export (database-call database-close! sql sql-query))

(define connections '())
(define mutex (make-recursive-mutex))

(define (sql text . parameters)
  `(("sql" . ,text) ("params" . ,(list->vector parameters))))

(define (sql-query text . parameters)
  (acons "query" #t (apply sql text parameters)))

(define (check-private path)
  (unless (equal? path ":memory:")
    (for-each
      (lambda (entry)
        (when (file-exists? entry)
          (let ((info (lstat entry)))
            (unless (and (= (stat:uid info) (getuid))
                         (zero? (logand (stat:perms info) #o077))
                         (memq (stat:type info) '(directory regular)))
              (error "Database path must be private to its owner" entry)))))
      (list (dirname path) path (string-append path "-wal") (string-append path "-shm")))))

(define* (database-close! path #:key (graceful? #t))
  (with-mutex mutex
    (let ((connection (assoc-ref connections path)))
      (when connection
        (set! connections (alist-delete path connections equal?))
        (when graceful?
          (false-if-exception
            (begin
              (transport-write connection '(("close" . #t)))
              (when (transport-ready? connection 5) (transport-read connection)))))
        (transport-close connection)))))

(define* (database-call path statements #:key transaction?)
  "Execute parameterized statements; never retry an ambiguous commit."
  (with-mutex mutex
    (check-private path)
    (let ((connection
            (or (assoc-ref connections path)
                (begin
                  (when (>= (length connections) 16)
                    (database-close! (caar (last-pair connections))))
                  (let ((connection (transport-open (list "database" path)))
                        (registered? #f))
                    (dynamic-wind
                      (lambda () #t)
                      (lambda ()
                        (unless (and (transport-ready? connection 15)
                                     (assoc-ref (transport-read connection) "ready"))
                          (error "Database failed to open" path))
                        (set! connections (acons path connection connections))
                        (set! registered? #t)
                        connection)
                      (lambda ()
                        (unless registered? (transport-close connection)))))))))
      (let ((completed? #f))
        (dynamic-wind
          (lambda () #t)
          (lambda ()
            (transport-write connection `(("transaction" . ,(and transaction? #t))
                                          ("statements" . ,(list->vector statements))))
            (unless (transport-ready? connection 30)
              (error "Database response timed out; commit outcome is unknown"))
            (let ((reply (transport-read connection)))
              (when (eof-object? reply)
                (error "Database closed; commit outcome is unknown"))
              (unless (assoc-ref reply "ok")
                (error "Database operation failed" (assoc-ref reply "error")))
              (let ((result (vector->list (assoc-ref reply "result"))))
                (set! completed? #t)
                result)))
          (lambda ()
            ;; Deadline escapes can leave a partial request or an unread reply.
            (unless completed? (database-close! path #:graceful? #f))))))))
