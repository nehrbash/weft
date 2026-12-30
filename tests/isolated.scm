(use-modules (weft isolated) (weft daemon) (weft state)
             (json) (srfi srfi-64) (ice-9 rdelim))
(test-begin "isolated")
(define runner (test-runner-current))
(define directory (mkdtemp "/tmp/weft-workspace-test-XXXXXX"))
(define socket-path (string-append directory "/workspace.sock"))
(define state-path (string-append directory "/state.scm"))
(define token-path (string-append directory "/token"))
(define token (make-string 64 #\a))
(define child #f)
(define observed-generation #f)
(call-with-output-file token-path (lambda (port) (display token port)))
(chmod token-path #o600)
(define (verify credential)
  (if (equal? credential "good")
      '(("participant" . "claude:iso") ("sessionId" . "s-iso") ("provider" . "claude")
        ("credentialId" . "c-iso") ("owner" . "me"))
      (error "Invalid participant credential")))
(define (start!)
  (force-output)
  (set! child (primitive-fork))
  (when (zero? child)
    (catch #t
      (lambda ()
        (parameterize ((participant-verifier verify))
          (serve-isolated socket-path state-path token-path
            #:agents (lambda () '(("owner" . "isolated-fixture")
                                  ("sessions" . #((("sessionId" . "peer") ("status" . "idle"))))))
            #:execute (lambda (type payload) (list type payload))))
        (primitive-exit 0))
      (lambda args (write args (current-error-port)) (newline (current-error-port)) (primitive-exit 1))))
  (let loop ((remaining 250))
    (unless (and (file-exists? socket-path)
                 (catch #t (lambda () (remote-evaluate socket-path "#t") #t) (lambda _ #f)))
      (when (zero? remaining) (error "Workspace did not start"))
      (usleep 20000) (loop (- remaining 1)))))
(define (stop!)
  (when child (kill child SIGTERM) (waitpid child) (set! child #f)))
(define (evaluate code) (remote-evaluate socket-path code))
(define (propose code) (remote-evaluate socket-path code #:credential "good"))
(define (value code) (call-with-input-string (assq-ref (evaluate code) 'value) read))
(define (owner operation . args) (apply owner-request socket-path token operation args))
(dynamic-wind
  start!
  (lambda ()
    (test-equal "isolated evaluation" 42 (value "(+ 20 22)"))
    (let ((agents (remote-agent-list socket-path)))
      (test-equal "isolated host exposes its configured broker" "isolated-fixture"
        (assoc-ref agents "owner"))
      (test-equal "isolated discovery includes idle hosted peers" "idle"
        (assoc-ref (vector-ref (assoc-ref agents "sessions") 0) "status")))
    (test-equal "broker-managed workspace advertises durable recovery" 'snapshot
      (value "(assq-ref (workspace-state) 'persistence)"))
    (value "(saved-set! 'stock 20)")
    (test-equal "separate clients cannot commit the same stale observation" '(#t #f 10)
      (list (value "(saved-cas! 'stock 20 10)")
            (value "(saved-cas! 'stock 20 8)")
            (value "(saved-ref 'stock)")))
    (test-equal "shared live definitions" 9 (begin (evaluate "(define x 9)") (value "x")))
    (let ((reply (owner 'evaluate "(stage-publish! 'mine 'text \"hi\") (whoami)" 30 "t1")))
      (test-equal "the owner console evaluates as the owner" '(ok "owner")
        (list (assq-ref reply 'status)
              (assq-ref (call-with-input-string (assq-ref reply 'value) read) 'participant))))
    (test-equal "the owner's code can remove any zone" 'ok
      (assq-ref (owner 'evaluate "(stage-remove! 'mine)" 30 "t2") 'status))
    (let* ((log (json-string->scm (assq-ref (owner 'evaluations -1) 'value)))
           (last (car (reverse (vector->list (assoc-ref log "entries"))))))
      (test-equal "the evaluation log names who ran what" '("owner" "t2" "ok" "(stage-remove! 'mine)")
        (map (lambda (key) (assoc-ref last key)) '("who" "tag" "status" "code")))
      (test-assert "an unchanged log is not resent"
        (assoc-ref (json-string->scm (assq-ref (owner 'evaluations (assoc-ref log "revision")) 'value)) "unchanged")))
    (test-equal "workspace formatting avoids string assembly boilerplate" "5/5"
      (value "(format #f \"~a/~a\" 5 5)"))
    (test-equal "workspace formatting output stays captured" "5/5"
      (assq-ref (evaluate "(format #t \"~a/~a\" 5 5)") 'output))
    (test-assert "invalid metric explains its shape"
      (string-contains (assq-ref (evaluate "(zone-set! 'counts 'metric '((passed . 5)))") 'value)
                       "metric=one number/string"))
    (for-each
      (lambda (code)
        (let ((reply (remote-evaluate socket-path code #:seconds 0.2)))
          (test-equal "blocking wait is rejected instead of holding the workspace" 'error
            (assq-ref reply 'status))
          (test-assert "blocking wait explains how peers can proceed"
            (string-contains (assq-ref reply 'value) "wait outside evaluate"))))
      '("(sleep 10)" "(usleep 10000000)"))
    (for-each
      (lambda (code)
        (test-equal (string-append "denies " code) 'error (assq-ref (evaluate code) 'status)))
      '("(open-input-file \"/etc/passwd\")" "(system* \"sh\")"
        "(socket AF_INET SOCK_STREAM 0)" "(use-modules (ice-9 popen))"
        "(@ (guile) system*)" "(@@ (guile) system*)"
        "(module-ref (resolve-module '(guile)) 'system*)"))
    (test-equal "forged owner channel rejected" 'error
      (assq-ref (owner-request socket-path "not-the-token" 'inspect) 'status))
    (test-equal "owner channel never runs the Scheme reader before authentication" 'error
      (assq-ref (evaluate "WEFT-OWNER #1@0:100000000()") 'status))
    (test-equal "broker survives malformed owner request" 42 (value "(+ 20 22)"))
    (test-equal "an anonymous proposal is refused" 'error
      (assq-ref (evaluate "(effect-propose! 'notify \"anonymous text\")") 'status))
    (test-equal "proposal has no automatic effect" "(1)"
      (assq-ref (propose "(effect-propose! 'notify \"approved text\")") 'proposals))
    (set! observed-generation (assq-ref (owner 'inspect) 'generation))
    (test-equal "guarded decision still requires exact content" 'error
      (assq-ref (owner 'decide-generation observed-generation 1 '(notify "different text") 'approve) 'status))
    (test-equal "guarded decision rejects a missing generation" 'error
      (assq-ref (owner 'decide-generation #f 1 '(notify "approved text") 'approve) 'status))
    (test-equal "changed payload cannot be approved" 'error
      (assq-ref (owner 'decide 1 '(notify "different text") 'approve) 'status))
    (test-equal "owner approves exact content" 'ok
      (assq-ref (owner 'decide-generation observed-generation 1 '(notify "approved text") 'approve) 'status))
    (test-equal "approval is single use" 'error
      (assq-ref (owner 'decide-generation observed-generation 1 '(notify "approved text") 'approve) 'status))
    (value "(saved-set! 'durable 17)")
    (value "(zone-set! 'status 'text \"ready\")")
    (value "(zone-set! 'count 'metric 17)")
    (test-equal "workspace messages need no effect approval" "()"
      (assq-ref (evaluate "(message-post! 'claude 'codex \"API ready\")") 'proposals))
    (test-equal "workspace direct data lookup" 17 (value "(saved-ref 'durable)"))
    (test-equal "workspace direct zone lookup" "ready" (value "(zone-ref 'status)"))
    (propose "(effect-propose! 'notify \"pending across restart\")")
    (test-equal "large saved values fit through short evaluations" 'ok
      (assq-ref (evaluate "(saved-set! 'large-state (vector (make-string 80000 #\\a) (make-string 80000 #\\b)))") 'status))
    (test-equal "public evaluation retains its source limit" 'error
      (assq-ref (evaluate (string-append "#t" (make-string 131072 #\space))) 'status))
    (stop!) (start!)
    (test-equal "saved state larger than public source limit survives restart" '(80000 80000 #\a #\b)
      (value "(let ((data (saved-ref 'large-state))) (list (string-length (vector-ref data 0)) (string-length (vector-ref data 1)) (string-ref (vector-ref data 0) 79999) (string-ref (vector-ref data 1) 79999)))"))
    (test-equal "isolated state survives restart" 17 (value "durable"))
    (test-equal "conditional update survives broker restart" 10 (value "(saved-ref 'stock)"))
    (test-equal "workspace inbox survives restart" '((1 claude "API ready"))
      (value "(message-inbox 'codex)"))
    (test-equal "workspace reply keeps message cursor" 2
      (value "(message-post! 'codex 'claude \"Tests ready\")"))
    (test-equal "isolated zones preserve order across restart" '((count metric 17) (status text "ready")) (value "(zone-list)"))
    (test-assert "broker generation changes across restart"
      (not (equal? observed-generation (assq-ref (owner 'inspect) 'generation))))
    (for-each
      (lambda (decision)
        (test-equal "old generation cannot approve or reject surviving pending content" 'error
          (assq-ref (owner 'decide-generation observed-generation 2 '(notify "pending across restart") decision) 'status)))
      '(approve reject))
    (test-equal "stale decisions leave the proposal pending" 'pending
      (assq-ref (assv-ref (assq-ref (call-with-input-string (assq-ref (owner 'inspect) 'value) read) 'effects) 2) 'state))
    (test-equal "fresh generation can reject the surviving pending proposal" 'ok
      (assq-ref (owner 'decide-generation (assq-ref (owner 'inspect) 'generation)
                      2 '(notify "pending across restart") 'reject) 'status))
    (propose "(effect-propose! 'notify \"legacy manual rejection\")")
    (test-equal "legacy manual rejection remains supported" 'ok
      (assq-ref (owner 'decide 3 '(notify "legacy manual rejection") 'reject) 'status))
    (test-equal "archive removes decided proposal" 'ok (assq-ref (owner 'archive 1) 'status)))
  stop!)
(system* "rm" "-rf" directory)
(test-end "isolated")
(exit (if (zero? (test-runner-fail-count runner)) 0 1))
