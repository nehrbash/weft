(use-modules (weft isolated) (weft daemon) (weft state) (json)
             (srfi srfi-64) (ice-9 rdelim))
(test-begin "stage-isolated")
(define runner (test-runner-current))
(define directory (mkdtemp "/tmp/weft-stage-isolated-XXXXXX"))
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
      '(("participant" . "claude:abc") ("sessionId" . "s1") ("provider" . "claude")
        ("credentialId" . "cid") ("owner" . "me"))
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
(define (evaluate code) (remote-evaluate socket-path code #:credential "good"))
(define (anonymous code) (remote-evaluate socket-path code))
(define (value code) (call-with-input-string (assq-ref (evaluate code) 'value) read))
(define (owner operation . args) (apply owner-request socket-path token operation args))
(define (snapshot) (json-string->scm (assq-ref (owner 'stage-snapshot) 'value)))
(define (stage . args) (json-string->scm (assq-ref (apply owner 'stage args) 'value)))
(define (zone-of snap id)
  (let loop ((zones (vector->list (assoc-ref snap "zones"))))
    (cond ((null? zones) #f) ((equal? id (assoc-ref (car zones) "id")) (car zones)) (else (loop (cdr zones))))))
(dynamic-wind
  start!
  (lambda ()
    (test-equal "sandbox queues a publish" 'ok
      (assq-ref (evaluate "(stage-publish! 'f 'form '((who \"Who\" text)))") 'status))
    (test-assert "host applied it with the verified participant as author"
      (equal? "claude:abc" (assoc-ref (zone-of (snapshot) "f") "participant")))
    (test-assert "sandbox publish can be refused with a concrete error"
      (let ((reply (evaluate "(stage-publish! 'a 'audio \"x\")")))
        (and (eq? 'error (assq-ref reply 'status))
             (string-contains (assq-ref reply 'output) "unsupported-kind"))))
    (test-assert "an absent credential cannot author on the stage"
      (let ((reply (anonymous "(stage-publish! 'anon 'text \"x\")")))
        (and (eq? 'error (assq-ref reply 'status))
             (string-contains (assq-ref reply 'output) "unverified")
             (string-contains (assq-ref reply 'output) "reconnect")
             (not (zone-of (snapshot) "anon")))))
    (test-assert "an absent credential cannot overwrite a verified author's zone"
      (begin (anonymous "(stage-publish! 'f 'form '((who \"Hijack\" text)))")
             (equal? "Who" (assoc-ref (vector-ref (assoc-ref (assoc-ref (zone-of (snapshot) "f") "data") "fields") 0) "label"))))
    (test-assert "an absent credential cannot cancel another participant's decision"
      (begin (evaluate "(stage-ask! 'q \"Proceed?\" '(\"yes\" \"no\"))")
             (anonymous "(stage-cancel! 'q)")
             (equal? "pending" (assoc-ref (let loop ((d (vector->list (assoc-ref (snapshot) "decisions"))))
                                             (if (equal? "q" (assoc-ref (car d) "id")) (car d) (loop (cdr d)))) "state"))))
    (test-assert "an anonymous legacy zone stays off the authenticated stage"
      (begin (anonymous "(zone-set! 'legacy-anon 'text \"z\")")
             (and (not (zone-of (snapshot) "legacy-anon"))
                  (string-contains (assq-ref (anonymous "(zone-list)") 'value) "legacy-anon"))))
    (test-assert "anonymous callers keep read-only stage discovery"
      (equal? 'ok (assq-ref (anonymous "(stage-snapshot)") 'status)))
    (test-assert "a verified legacy zone lands on the stage under its author"
      (begin (evaluate "(zone-set! 'legacy-verified 'text \"v\")")
             (equal? "claude:abc" (assoc-ref (zone-of (snapshot) "legacy-verified") "participant"))))
    (test-assert "a verified participant without lease is told it is locked"
      (string-contains (assq-ref (evaluate "(stage-acquire!)") 'output) "locked"))
    (test-assert "sandbox reads the mirrored stage"
      (equal? "f" (assoc-ref (vector-ref (assoc-ref (call-with-input-string (assq-ref (evaluate "(stage-snapshot)") 'value) read) "zones") 0) "id")))
    (test-equal "sandbox has no raw dispatch" 'error
      (assq-ref (evaluate "(stage-store-dispatch! #f #f 'lock)") 'status))
    (test-equal "sandbox has no owner constructor" 'error
      (assq-ref (evaluate "(owner-actor)") 'status))
    (test-assert "a symbol-named zone is removed by the same symbol"
      (begin (evaluate "(stage-publish! 'sym 'text \"x\")")
             (and (zone-of (snapshot) "sym")
                  (eq? 'ok (assq-ref (evaluate "(stage-remove! 'sym)") 'status))
                  (not (zone-of (snapshot) "sym")))))
    (test-assert "the composite snapshot keeps the raw stage revision"
      (let ((snap (snapshot)))
        (and (integer? (assoc-ref snap "stageRevision"))
             (>= (assoc-ref snap "revision") (assoc-ref snap "stageRevision")))))
    (let ((envelope (lambda (connection operation . arguments)
                      (remote-evaluate socket-path
                        (string-append "WEFT-OWNER "
                          (scm->json-string `((token . ,token) (operation . ,operation)
                                              (arguments . ,(encode-data arguments))
                                              (connection . ,connection))))))))
      (test-equal "a malformed owner connection is refused" 'error
        (assq-ref (envelope "bad conn" "stage" 'take-control) 'status))
      (test-assert "a bridge connection becomes the driving connection"
        (begin (envelope "conn-it-1" "stage" 'take-control)
               (equal? "conn-it-1" (assoc-ref (assoc-ref (snapshot) "control") "connection"))))
      (test-equal "another connection cannot release it" "not-driver"
        (assoc-ref (json-string->scm (assq-ref (envelope "conn-it-2" "stage" 'release
                                                          (assoc-ref (assoc-ref (snapshot) "control") "epoch"))
                                               'value))
                   "code")))
    (let* ((snap (snapshot)) (generation (assoc-ref snap "generation"))
           (revision (assoc-ref (zone-of snap "f") "revision")))
      (test-assert "owner channel answers the form"
        (assoc-ref (stage 'input generation "f" revision "submit" '(("who" . "me"))) "ok"))
      (test-assert "agent reads the owner's answer"
        (string-contains (assq-ref (evaluate "(assoc-ref (assoc-ref (stage-look 'f) \"outputs\") \"submit\")") 'value) "me"))
      (test-equal "stale generation is refused" "stale-generation"
        (assoc-ref (stage 'input "old" "f" revision "submit" '(("who" . "x"))) "code"))
      (test-assert "owner reports the actual render"
        (assoc-ref (stage 'report-render "f" revision "error" "label missing" '("no label")) "ok"))
      (test-assert "agent sees render errors"
        (string-contains (assq-ref (evaluate "(assoc-ref (assoc-ref (stage-look 'f) \"render\") \"errors\")") 'value) "no label")))
    (test-assert "snapshot carries the workspace generation"
      (string? (assoc-ref (snapshot) "workspace")))
    (test-equal "stage-expect refuses a stale generation" "stale-generation"
      (assoc-ref (json-string->scm (assq-ref (owner 'stage-expect "old" 'lock) 'value)) "code"))
    (test-assert "stage-expect dispatches under the current generation"
      (assoc-ref (json-string->scm (assq-ref (owner 'stage-expect (assoc-ref (snapshot) "generation") 'unlock) 'value)) "ok"))
    (test-assert "stage-look returns the zone with its render report"
      (equal? "f" (assoc-ref (assoc-ref (json-string->scm (assq-ref (owner 'stage-look "f") 'value)) "value") "id")))
    (test-equal "stage-look reports unknown zones" "unknown-zone"
      (assoc-ref (json-string->scm (assq-ref (owner 'stage-look "nope") 'value)) "code"))
    (test-equal "wrong owner token cannot touch the stage" 'error
      (assq-ref (remote-evaluate socket-path
                  (string-append "WEFT-OWNER " "{\"token\":\"x\",\"operation\":\"stage\",\"arguments\":\"[\\\"null\\\"]\"}")) 'status))
    (let ((generation (assoc-ref (snapshot) "generation")))
      (stop!) (start!)
      (test-assert "stage survives broker restart"
        (zone-of (snapshot) "f"))
      (test-assert "new generation after restart"
        (not (equal? generation (assoc-ref (snapshot) "generation"))))
      (test-equal "no lease after restart" 'null
        (assoc-ref (assoc-ref (snapshot) "control") "driver"))))
  stop!)
(system* "rm" "-rf" directory)
(test-end "stage-isolated")
(exit (if (zero? (test-runner-fail-count runner)) 0 1))
