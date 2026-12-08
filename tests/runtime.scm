(use-modules (weft runtime)
             (weft deadline)
             (ice-9 threads)
             (srfi srfi-64))

(test-begin "runtime")
(define runner (test-runner-current))
(define workspace
  (make-workspace
   #:initialize (lambda (module)
                  (module-define! module 'application-value 42))))

(define (evaluate code . timeout)
  (workspace-evaluate workspace code
                      #:seconds (if (null? timeout) 30 (car timeout))))

(define (value code)
  (call-with-input-string (assq-ref (evaluate code) 'value) read))

(test-equal "initializer populates evaluation module" 42
            (value "application-value"))
(test-equal "state binding matches host API"
            (workspace-state workspace)
            (value "(workspace-state)"))
(test-equal "help binding matches host API"
            (workspace-help workspace)
            (value "(workspace-help)"))
(test-assert "all job bindings are callable"
  (value "(not (memq #f (map procedure? (list job-start job-list job-status job-wait job-cancel job-forget))))"))
(test-equal "workspace starts with no jobs" '() (value "(job-list)"))
(test-equal "definitions persist" 8
            (begin (evaluate "(define saved 8)") (value "saved")))
(test-equal "error returns error status" 'error
            (assq-ref (evaluate "(error \"fixture\")") 'status))
(test-equal "evaluation recovers after error" 8 (value "saved"))
(test-equal "timeout returns timeout status" 'timeout
            (assq-ref (evaluate "(let loop () (loop))" 0.05) 'status))
(test-equal "evaluation recovers after timeout" 8 (value "saved"))
(test-equal "earlier effects survive error" 9
            (begin (evaluate "(set! saved 9) (error \"fixture\")")
                   (value "saved")))
(test-equal "bounded stdout preserved" "hello"
            (assq-ref (evaluate "(display \"hello\")") 'output))
(define bounded
  (workspace-evaluate workspace
                      "(display (make-string 100 #\\x)) (make-string 100 #\\y)"
                      #:limit 12))
(test-assert "output and result independently bounded"
  (and (assq-ref bounded 'truncated)
       (= 12 (string-length (assq-ref bounded 'output)))
       (= 12 (string-length (assq-ref bounded 'value)))))
(test-equal "job bindings capture the workspace manager" "runtime-job"
  (begin
    (evaluate "(define launched (job-start (list \"printf\" \"runtime-job\")))")
    (value "(assq-ref (job-wait (assq-ref launched (quote id)) 2) (quote stdout))")))
(test-equal "job status is retained across evaluations" (quote exited)
  (value "(assq-ref (job-status (assq-ref launched (quote id))) (quote state))"))
(test-assert "completed job can be forgotten"
  (value "(job-forget (assq-ref launched (quote id)))"))
(test-equal "job keyword arguments reach manager" "input"
  (begin
    (evaluate "(define piped (job-start (list \"cat\") #:stdin \"input\" #:cwd \"/tmp\" #:output-limit 5))")
    (value "(assq-ref (job-wait (assq-ref piped 'id) 2) 'stdout)")))
(evaluate "(define seen 0) (command-register! 'handler (lambda (event) (set! seen 1))) (event-on! 'fixture 'fixture 'handler) (event-emit! 'fixture #f)")
(workspace-tick! workspace)
(test-equal "queued hook resolves registered command" 1 (value "seen"))
(evaluate "(define (handler event) (set! seen 2)) (event-emit! 'fixture #f)")
(workspace-tick! workspace)
(test-equal "redefinition changes live hook behavior" 2 (value "seen"))
(evaluate "(event-off! 'fixture) (event-emit! 'fixture #f)")
(workspace-tick! workspace)
(test-equal "removed hook stops dispatch" 2 (value "seen"))

(test-equal "an inner deadline leaves the outer one armed" 'outer
  (call-with-deadline 0.3
    (lambda ()
      (call-with-deadline 5 (lambda () 'done) (lambda () 'inner))
      (let loop () (loop)))
    (lambda () 'outer)))
(test-equal "the outermost expired deadline wins" 'outer
  (call-with-deadline 0.2
    (lambda () (call-with-deadline 10 (lambda () (let loop () (loop))) (lambda () 'inner)))
    (lambda () 'outer)))
(test-equal "another thread cannot arm the process timer" 'refused
  (join-thread
    (call-with-new-thread
      (lambda ()
        (catch #t
          (lambda () (call-with-deadline 1 (lambda () 'armed) (lambda () 'timeout)))
          (lambda _ 'refused))))))

(define (weft-messages)
  (value "(length (filter (lambda (m) (eq? 'weft (assq-ref m 'from))) (owner-messages)))"))
(evaluate "(define (slow-notify message) (usleep 50000)) (owner-notify! 'slow-notify)")
(test-equal "allocation by other threads never fails a tick" (weft-messages)
  (let* ((stop? #f)
         (churn (call-with-new-thread
                  (lambda () (let loop () (unless stop? (make-vector 200000 0) (loop)))))))
    (do ((n 0 (+ n 1))) ((= n 20))
      (evaluate "(owner-post! \"reply\" #:from 'fixture)")
      (workspace-tick! workspace))
    (set! stop? #t)
    (join-thread churn)
    (weft-messages)))
(evaluate "(owner-notify! #f)")

(define orchestration (resolve-module '(weft orchestration)))
(define original-tick (module-ref orchestration 'orchestration-tick!))
(evaluate "(define (pass-through next) (next)) (advice-add! 'wrap 'workspace-tick 'around 'pass-through)")
(module-set! orchestration 'orchestration-tick! (lambda (state) (error "orchestration fixture")))
(workspace-tick! workspace)
(module-set! orchestration 'orchestration-tick! original-tick)
(test-equal "an orchestration failure does not disable tick advice" '(wrap)
  (value "(map car (advice-list))"))
(evaluate "(define (spin next) (let loop () (loop))) (advice-add! 'wrap 'workspace-tick 'around 'spin)")
(workspace-tick! workspace)
(test-equal "looping tick advice is disabled by its time limit" '() (value "(advice-list)"))
(test-assert "the disabled advice notice names the time limit"
  (string-contains (value "(assq-ref (car (last-pair (owner-messages))) 'text)") "exceeded its time limit"))
(define other (make-workspace))
(test-equal "legacy constructor creates isolated workspace" 'error
            (assq-ref (workspace-evaluate other "saved") 'status))
(test-assert "initialization errors propagate"
  (catch 'fixture
    (lambda ()
      (make-workspace #:initialize (lambda (module) (throw 'fixture)))
      #f)
    (lambda _ #t)))
(workspace-close other)
(workspace-close workspace)
(workspace-close workspace)
(define soak (make-workspace))
(test-equal "thousands of evaluations do not exhaust GC root sets" "3"
  (let loop ((n 0) (last #f))
    (if (= n 4000) (assq-ref last 'value)
        (loop (+ n 1) (workspace-evaluate soak "(+ 1 2)")))))
(test-equal "multiple values are returned together" "(1 2)"
  (assq-ref (workspace-evaluate soak "(values 1 2)") 'value))
(test-equal "definitions persist between interpreted evaluations" "42"
  (begin (workspace-evaluate soak "(define soak-answer 42)")
         (assq-ref (workspace-evaluate soak "soak-answer") 'value)))
(workspace-close soak)
(test-end "runtime")
(exit (if (zero? (test-runner-fail-count runner)) 0 1))
