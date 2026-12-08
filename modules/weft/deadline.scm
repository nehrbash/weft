(define-module (weft deadline)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-1)
  #:export (call-with-deadline))

;; One ITIMER_REAL serves the whole process, so deadlines nest on a single owning thread: the timer is armed
;; for the earliest pending deadline and re-armed for the outer ones when an inner deadline exits. Another
;; thread arming it would silently cancel the owner's limits, so that is an error rather than a race.

(define owner #f)
(define owner-lock (make-mutex))
(define pending '())

(define (seconds->ticks seconds)
  (max 1 (inexact->exact (round (* seconds internal-time-units-per-second)))))

(define (arm!)
  (if (null? pending)
      (setitimer ITIMER_REAL 0 0 0 0)
      (let* ((earliest (reduce min #f (map car pending)))
             (ticks (max 1 (- earliest (get-internal-real-time))))
             (usecs (max 1 (quotient (* ticks 1000000) internal-time-units-per-second))))
        (setitimer ITIMER_REAL 0 0 (quotient usecs 1000000) (remainder usecs 1000000)))))

;; The timer can fire a little early after rounding; then it is simply re-armed. When several deadlines have
;; passed, the outermost wins so the abort unwinds every expired computation at once.
(define (alarm signal)
  (let* ((now (get-internal-real-time))
         (expired (filter (lambda (entry) (<= (car entry) now)) pending)))
    (if (null? expired)
        (arm!)
        (false-if-exception (abort-to-prompt (cdr (last expired)))))))

(define (claim-owner!)
  (with-mutex owner-lock
    (cond
      ((not owner)
       (set! owner (current-thread))
       (sigaction SIGALRM alarm))
      ((not (eq? owner (current-thread)))
       (error "Deadlines run only on the thread that owns the process timer")))))

(define (call-with-deadline seconds thunk on-timeout)
  "Call THUNK; if SECONDS of wall-clock time pass first, abort it and call ON-TIMEOUT in tail position.
Deadlines nest, and only the first thread to use one may use them afterwards."
  (claim-owner!)
  (let* ((tag (make-prompt-tag))
         (entry (cons (+ (get-internal-real-time) (seconds->ticks seconds)) tag)))
    (call-with-prompt tag
      (lambda ()
        (dynamic-wind
          (lambda () (set! pending (cons entry pending)) (arm!))
          thunk
          (lambda () (set! pending (delq entry pending)) (arm!))))
      (lambda (k) (on-timeout)))))
