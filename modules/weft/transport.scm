(define-module (weft transport)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 threads)
  #:use-module (json)
  #:use-module (srfi srfi-1)
  #:export (transport-program transport-open transport-read transport-write
            transport-ready? transport-close transport-listen transport-request transport-pid))

(define source-root
  (canonicalize-path (dirname (dirname (dirname (search-path %load-path "weft/transport.scm"))))))

(define (transport-program)
  (or (getenv "WEFT_TRANSPORT")
      (find (lambda (path) (access? path X_OK))
            (list (string-append source-root "/target/debug/weft-transport")
                  (string-append source-root "/target/release/weft-transport")))
      (search-path (string-split (or (getenv "PATH") "") #\:) "weft-transport")
      (error "Rust transport is not installed; build it with cargo build --locked")))

(define (private-port! port)
  (fcntl port F_SETFD FD_CLOEXEC)
  (setvbuf port 'none)
  (set-port-encoding! port "UTF-8")
  port)

(define* (transport-open arguments #:key (environment (environ)))
  (let* ((input (pipe)) (output (pipe))
         ;; Evaluation capture ports have no file descriptor for spawn.
         (errors (fdopen (dup 2) "w"))
         (program (transport-program)))
    (for-each private-port! (list (car input) (cdr input) (car output) (cdr output) errors))
    (catch #t
      (lambda ()
        (let ((pid (spawn program (cons program arguments)
                          #:environment environment
                          #:input (car input) #:output (cdr output)
                          #:error errors)))
          (close-port (car input)) (close-port (cdr output)) (close-port errors)
          (vector pid (car output) (cdr input) (make-mutex) #f (make-mutex))))
      (lambda args
        (for-each (lambda (port) (false-if-exception (close-port port)))
                  (list (car input) (cdr input) (car output) (cdr output) errors))
        (apply throw args)))))

(define (transport-read transport)
  (let ((line (read-line (vector-ref transport 1))))
    (if (eof-object? line) line (json-string->scm line))))

(define (transport-pid transport) (vector-ref transport 0))

(define (transport-write transport value)
  (let ((frame (string-append (scm->json-string value #:unicode #t) "\n")))
    (with-mutex (vector-ref transport 3)
      (when (vector-ref transport 4) (error "Transport is closed"))
      (let ((port (vector-ref transport 2)))
        (display frame port) (force-output port)))))

(define (transport-ready? transport seconds)
  (let* ((port (vector-ref transport 1))
         (deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (let loop ()
      (let* ((remaining (max 0 (/ (- deadline (get-internal-real-time)) internal-time-units-per-second)))
             (whole (inexact->exact (floor remaining)))
             (fraction (inexact->exact (floor (* 1000000 (- remaining whole))))))
        (or (char-ready? port)
            (pair? (car (select (list port) '() '() whole fraction)))
            (and (< (get-internal-real-time) deadline) (loop)))))))

(define (transport-close transport)
  (with-mutex (vector-ref transport 5)
    (unless (vector-ref transport 4)
      (vector-set! transport 4 #t)
      (let ((pid (vector-ref transport 0)))
        ;; Termination wakes readers before Guile closes their locked ports.
        (false-if-exception (kill pid SIGTERM))
        (let loop ((remaining 600))
          (let ((status (false-if-exception (waitpid pid WNOHANG))))
            (when (and status (zero? (car status)))
              (if (zero? remaining)
                  (begin (false-if-exception (kill pid SIGKILL))
                         (false-if-exception (waitpid pid)))
                  (begin (usleep 20000) (loop (- remaining 1)))))))
        (for-each (lambda (port) (false-if-exception (close-port port)))
                  (list (vector-ref transport 1) (vector-ref transport 2)))))))

(define* (transport-listen path #:key (clients 32) (dispatch 1))
  (let ((transport (transport-open (list "serve" path (number->string clients)
                                          (number->string dispatch)))))
    (catch #t
      (lambda ()
        (unless (and (transport-ready? transport 12)
                     (let ((ready (transport-read transport)))
                       (and (not (eof-object? ready)) (assoc-ref ready "ready"))))
          (error "Rust transport listener failed to start" path))
        transport)
      (lambda args (transport-close transport) (apply throw args)))))

(define clients '())
(define clients-lock (make-mutex))

(define* (transport-request path request #:key (seconds 15))
  (let* ((key (cons path seconds))
         (client
          (with-mutex clients-lock
            (or (let ((idle (find (lambda (entry)
                                   (and (equal? key (vector-ref entry 0))
                                        (not (vector-ref entry 2)))) clients)))
                  (and idle (begin (vector-set! idle 2 #t) idle)))
                (begin
                  (when (>= (length clients) 32)
                    (let ((idle (find (lambda (entry) (not (vector-ref entry 2))) clients)))
                      (unless idle (error "Transport client limit reached"))
                      (transport-close (vector-ref idle 1))
                      (set! clients (delq idle clients))))
                  (let ((client (vector key
                                        (transport-open (list "request-loop" path (number->string seconds))) #t)))
                    (set! clients (cons client clients))
                    client))))))
    (let ((completed? #f))
      (dynamic-wind
        (lambda () #t)
        (lambda ()
          (transport-write (vector-ref client 1) request)
          (let ((reply (transport-read (vector-ref client 1))))
            (when (eof-object? reply)
              (error "Transport closed; operation outcome may be unknown"))
            (set! completed? #t)
            reply))
        (lambda ()
          (with-mutex clients-lock
            (if completed?
                (vector-set! client 2 #f)
                (set! clients (delq client clients))))
          ;; Deadline escapes can leave an unread reply in the pooled stream.
          (unless completed? (transport-close (vector-ref client 1))))))))
