(define-module (weft emacs)
  #:use-module (ice-9 match)
  #:use-module (ice-9 textual-ports)
  #:use-module (ice-9 threads)
  #:export (elisp-string emacs-eval emacs-status emacs-on-transition!))

;;; Every evaluation in the user's Emacs goes through this module so calls are serialized and
;;; their health is visible. A recursive mutex lets a caller already inside a call nest another.
(define lock (make-recursive-mutex))
(define reachable 'unknown)
(define calls 0)
(define failures 0)
(define current #f)
(define last-call #f)
(define last-error #f)
(define slowest #f)
(define listeners '())

(define (elisp-string text)
  "Return TEXT as an Elisp string literal."
  (string-append "\""
                 (string-concatenate (map (match-lambda
                                            (#\" "\\\"")
                                            (#\\ "\\\\")
                                            (char (string char)))
                                          (string->list text)))
                 "\""))

(define (seconds-since start)
  (/ (round (* 100.0 (/ (- (get-internal-real-time) start) internal-time-units-per-second))) 100))

;;; emacsclient's own --timeout does not fire while Emacs is busy in a loop, so a deadline this
;;; long past TIMEOUT kills the client; otherwise one call holds the lock and every caller waits.
(define client-grace 2)

(define (spawn-emacsclient form timeout)
  "Run emacsclient on FORM; return (EXIT . TEXT). Kills the client if the caller unwinds first
or it outlives TIMEOUT by client-grace seconds."
  (match-let* (((read-end . write-end) (pipe))
               (null (open-input-file "/dev/null"))
               (pid (spawn "emacsclient"
                           (list "emacsclient"
                                 (format #f "--timeout=~a" (max 1 (inexact->exact (ceiling timeout))))
                                 "-e" form)
                           #:input null #:output write-end #:error write-end))
               (reaped #f)
               (expired #f)
               (watchdog (call-with-new-thread
                          (lambda ()
                            (usleep (inexact->exact (round (* 1000000 (+ timeout client-grace)))))
                            (unless reaped
                              (set! expired #t)
                              (false-if-exception (kill pid SIGKILL)))))))
    (close-port null)
    (close-port write-end)
    (dynamic-wind
      (lambda () #t)
      (lambda ()
        (let ((text (string-trim-right (get-string-all read-end))))
          (match (waitpid pid)
            ((_ . status)
             (set! reaped #t)
             (if expired
                 (cons 1 (format #f "emacsclient timed out after ~as: Emacs is not responding"
                                 (+ timeout client-grace)))
                 (cons (or (status:exit-val status) 1) text))))))
      (lambda ()
        (set! reaped #t)
        (cancel-thread watchdog)
        (close-port read-end)
        (unless reaped
          (false-if-exception (kill pid SIGKILL))
          (false-if-exception (waitpid pid)))))))

;;; emacsclient's own exit text when no server answers, as opposed to an Elisp error.
(define (unreachable-text? text)
  (or (string-contains text "can't find socket")
      (string-contains text "No socket or alias")
      (string-contains text "connect: ")
      (string-contains text "timed out")))

(define (record! purpose start ok? text)
  (let ((entry `((purpose . ,purpose) (seconds . ,(seconds-since start)) (ok . ,ok?))))
    (set! calls (+ calls 1))
    (set! last-call entry)
    (unless ok?
      (set! failures (+ failures 1))
      (set! last-error `((purpose . ,purpose) (message . ,text) (at . ,(current-time)))))
    (when (or (not slowest) (> (assq-ref entry 'seconds) (assq-ref slowest 'seconds)))
      (set! slowest entry))))

(define (set-reachable! state)
  "Record STATE; return (STATE) when it changed, else '()."
  (if (eq? state reachable)
      '()
      (begin (set! reachable state) (list state))))

(define (notify! transitions)
  (for-each (lambda (state)
              (for-each (lambda (listener) (false-if-exception (listener state))) listeners))
            transitions))

(define* (emacs-eval form #:key (timeout 5) (purpose "evaluate"))
  "Evaluate FORM (Elisp source) in the user's Emacs and return its printed value; a printed
string is read back as a string. Calls are serialized and recorded for emacs-status. Raises
an error naming the cause when Emacs is unreachable, FORM fails, or TIMEOUT seconds pass."
  (unless (and (string? form) (string? purpose) (real? timeout) (> timeout 0))
    (error "emacs-eval expects FORM string, #:timeout seconds and #:purpose string"))
  (match-let (((ok? text transitions)
               (with-mutex lock
                 (let ((start (get-internal-real-time)))
                   (dynamic-wind
                     (lambda () (set! current (cons purpose start)))
                     (lambda ()
                       (match (spawn-emacsclient form timeout)
                         ((0 . text)
                          (record! purpose start #t text)
                          (list #t text (set-reachable! #t)))
                         ((_ . text)
                          (record! purpose start #f text)
                          (list #f text (if (unreachable-text? text) (set-reachable! #f) '())))))
                     (lambda () (set! current #f)))))))
    (notify! transitions)
    (cond ((not ok?) (error text))
          ((string-prefix? "\"" text) (call-with-input-string text read))
          (else text))))

(define (modified-buffers)
  (catch #t
    (lambda ()
      (call-with-input-string
        (emacs-eval "(prin1-to-string (delq nil (mapcar (lambda (b) (and (buffer-file-name b) (buffer-modified-p b) (buffer-file-name b))) (buffer-list))))"
                    #:timeout 2 #:purpose "emacs-status")
        (lambda (port)
          (let ((value (read port)))
            (if (list? value) (map (lambda (name) (if (symbol? name) (symbol->string name) name)) value) '())))))
    (lambda _ #f)))

(define (emacs-status)
  "Return the Emacs resource after probing it for file buffers with unsaved edits (#f when the
probe failed or a call is running): reachable (#t, #f or unknown), calls, failures, the running
call, the last and slowest calls, and the last error."
  (let* ((running (and current `((purpose . ,(car current)) (seconds . ,(seconds-since (cdr current))))))
         (modified (and (not running) (modified-buffers))))
    `((reachable . ,reachable)
      (calls . ,calls)
      (failures . ,failures)
      (current . ,running)
      (last . ,last-call)
      (slowest . ,slowest)
      (last-error . ,last-error)
      (modified . ,modified))))

(define (emacs-on-transition! listener)
  "Call LISTENER with #t or #f whenever Emacs becomes reachable or unreachable."
  (set! listeners (cons listener listeners)))
