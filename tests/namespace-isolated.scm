(use-modules (weft isolated) (weft daemon) (weft database) (weft state)
             (srfi srfi-64) (srfi srfi-1) (srfi srfi-13) (ice-9 rdelim))
(test-begin "namespace-isolated")
(define runner (test-runner-current))
(define directory (mkdtemp "/tmp/weft-namespace-isolated-XXXXXX"))
(define socket-path (string-append directory "/workspace.sock"))
(define state-path (string-append directory "/state.scm"))
(define token-path (string-append directory "/token"))
(define token (make-string 64 #\a))
(define child #f)
(call-with-output-file token-path (lambda (port) (display token port)))
(chmod token-path #o600)
(write-state! state-path
  `((version . 1) (next . 1)
    (saved (share! . (quote 5)) (car . (quote 1)) (broken . (+ undefined-variable 1))
           (bare . (define inner 1)) (good . (quote 7))
           ,@(map (lambda (i) `(,(string->symbol (format #f "bad~a" i)) . (+ undefined-variable ,i))) (iota 70)))
    (zones) (advice (ghost workspace-evaluate before missing-handler)) (effects)))
(database-close! state-path)
(define (verify credential)
  (cond ((equal? credential "a")
         '(("participant" . "claude:abc") ("sessionId" . "s1") ("provider" . "claude")
           ("credentialId" . "cid") ("owner" . "me")))
        ((equal? credential "b")
         '(("participant" . "claude:def") ("sessionId" . "s2") ("provider" . "claude")
           ("credentialId" . "cid2") ("owner" . "me")))
        (else (error "Invalid participant credential"))))
(define (start!)
  (force-output)
  (set! child (primitive-fork))
  (when (zero? child)
    (catch #t
      (lambda ()
        (parameterize ((participant-verifier verify))
          (serve-isolated socket-path state-path token-path
            #:agents (lambda () '(("owner" . "fixture") ("sessions" . #())))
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
(define (as-a code) (remote-evaluate socket-path code #:credential "a"))
(define (as-b code) (remote-evaluate socket-path code #:credential "b"))
(define (anonymous code . rest) (apply remote-evaluate socket-path code rest))
(define (ok? reply) (eq? 'ok (assq-ref reply 'status)))
(define (owner operation . args) (apply owner-request socket-path token operation args))
(define (rows)
  (assq-ref (call-with-input-string (assq-ref (owner 'inspect) 'value) read) 'shared))
(define (names) (map (lambda (row) (string-append (car row) "/" (cadr row))) (rows)))
(define double "(define (double x) \"Doubles x.\" (* 2 x)) (share! 'double)")
(dynamic-wind
  start!
  (lambda ()
    (as-a "#t") (as-b "#t")
    (test-equal "legacy state with colliding and invalid saved code still starts and restores the rest" "7"
      (assq-ref (as-a "(saved-ref 'good)") 'value))
    (test-assert "recovery quarantines every colliding or invalid entry, past the 64-per-evaluation cap"
      (let ((names (map (lambda (e) (assq-ref e 'name))
                        (assq-ref (call-with-input-string (assq-ref (as-a "(workspace-state)") 'value) read)
                                  'quarantined))))
        (and (= 74 (length names)) (every (lambda (n) (member n names)) '("bare" "broken" "car" "share!" "bad69"))
             (not (member "good" names)))))
    (test-assert "advice whose handler is missing stays stored and does not block startup"
      (assq-ref (call-with-input-string (assq-ref (owner 'inspect) 'value) read) 'advice))
    (test-equal "recovered dormant advice is visible through the worker socket" '("ghost")
      (map (lambda (entry) (assq-ref entry 'name))
           (call-with-input-string (assq-ref (as-a "(advice-dormant)") 'value) read)))
    (test-equal "workspace state exposes the same dormant advice" '("ghost")
      (map (lambda (entry) (assq-ref entry 'name))
           (assq-ref (call-with-input-string (assq-ref (as-a "(workspace-state)") 'value) read) 'dormant-advice)))
    (test-assert "quarantined payloads stay stored with the host"
      (let ((saved (assq-ref (call-with-input-string (assq-ref (owner 'inspect) 'value) read) 'saved)))
        (and (equal? '(quote 5) (assq-ref saved 'share!)) (assq-ref saved 'broken) (assq-ref saved 'bare)
             (equal? '(quote 1) (assq-ref saved 'car)))))
    (test-assert "advice-remove! drops advice the worker could not replay"
      (begin (as-a "(advice-remove! 'ghost)")
             (null? (assq-ref (call-with-input-string (assq-ref (owner 'inspect) 'value) read) 'advice))))
    (test-assert "A shares a documented function" (ok? (as-a double)))
    (test-equal "ledger row names the authenticated actor" '("claude:abc/double") (names))
    (test-assert "first_shared_at is an integer timestamp" (exact-integer? (caddr (car (rows)))))
    (test-equal "B's next ordinary evaluation calls A's function across both syncs" "8"
      (assq-ref (as-b "(shared-call \"claude:abc/double\" 4)") 'value))
    (test-equal "the share survives further ordinary evaluations of both" "10"
      (assq-ref (as-a "(shared-call \"claude:abc/double\" 5)") 'value))
    (let ((first (caddr (car (rows)))))
      (sleep 2)
      (as-a double)
      (test-equal "re-share keeps first_shared_at" first (caddr (car (rows)))))
    (test-assert "an unauthenticated trusted field on the host socket is ignored"
      (begin
        (anonymous "(define (evil) \"x\" 1) (share! 'evil)"
                   #:trusted '(("actor" . "claude:abc") ("retired" . #()) ("directory" . #())))
        (equal? '("claude:abc/double") (names))))
    (test-assert "anonymous callers cannot share"
      (not (ok? (anonymous "(define (g) \"x\" 1) (share! 'g)"))))
    (test-assert "a forged effects mirror cannot create a shared function"
      (begin
        (as-b "(%effects-mirror! '((participant . \"claude:abc\") (next . 1) (proposals)))")
        (equal? '("claude:abc/double") (names))))
    (test-assert "B shares the same name under its own owner"
      (and (ok? (as-b "(define (double x) \"Triples x.\" (* 3 x)) (share! 'double)"))
           (equal? '("claude:abc/double" "claude:def/double") (names))))
    (test-equal "the two functions stay distinct" '("8" "12")
      (list (assq-ref (as-a "(shared-call \"claude:abc/double\" 4)") 'value)
            (assq-ref (as-a "(shared-call \"claude:def/double\" 4)") 'value)))
    (test-assert "unshare! removes only the caller's row"
      (and (ok? (as-b "(unshare! 'double)")) (equal? '("claude:abc/double") (names))))
    (test-equal "A's row is untouched by B's unshare" '("claude:abc/double") (names))
    (test-assert "failed evaluation cannot publish a new shared function"
      (and (not (ok? (as-a "(define (failed) \"F.\" 1) (share! 'failed) (error \"failed\")")))
           (not (member "claude:abc/failed" (names)))
           (not (ok? (as-b "(shared-call \"claude:abc/failed\")")))))
    (test-assert "failed re-share removes the existing ledger entry"
      (and (not (ok? (as-a "(define (double x) \"New.\" 99) (share! 'double) (error \"failed\")")))
           (not (member "claude:abc/double" (names)))
           (not (ok? (as-b "(shared-call \"claude:abc/double\" 1)")))))
    (test-assert "unshare and re-share in one evaluation commits the final definition"
      (and (ok? (as-a "(share! 'double) (unshare! 'double) (share! 'double)"))
           (equal? "99" (assq-ref (as-b "(shared-call \"claude:abc/double\" 1)") 'value)))))
  (lambda () (stop!)))
(test-error "a ledger row for an unknown participant violates the foreign key" #t
  (database-call state-path
    (list (sql "INSERT INTO shared_functions(owner,name,first_shared_at) VALUES('nobody','f',1)"))
    #:transaction? #t))
(database-call state-path
  (list (sql "CREATE TRIGGER poison BEFORE INSERT ON shared_functions WHEN NEW.name='poison' BEGIN SELECT RAISE(ABORT,'poisoned'); END")
        (sql "CREATE TRIGGER poison_state_update BEFORE UPDATE ON state WHEN NEW.payload LIKE '%poison-snapshot%' BEGIN SELECT RAISE(ABORT,'poisoned'); END")
        (sql "CREATE TRIGGER poison_state_insert BEFORE INSERT ON state WHEN NEW.payload LIKE '%poison-snapshot%' BEGIN SELECT RAISE(ABORT,'poisoned'); END"))
  #:transaction? #t)
(database-close! state-path)
(dynamic-wind
  start!
  (lambda ()
    (as-a "#t") (as-b "#t")
    (test-assert "restarting the host starts with an empty ledger" (null? (rows)))
    (test-assert "removed dormant advice is not replayed or resurrected after the restart"
      (null? (assq-ref (call-with-input-string (assq-ref (owner 'inspect) 'value) read) 'advice)))
    (as-a double)
    (test-assert "a failed ledger commit refuses the evaluation"
      (not (ok? (as-a "(define (poison) \"x\" 1) (share! 'poison)"))))
    (test-assert "the failed share is absent from the ledger and from the next directory"
      (and (equal? '("claude:abc/double") (names))
           (not (ok? (as-b "(shared-call \"claude:abc/poison\")")))))
    (test-assert "a failed snapshot commit on a re-share withdraws the name instead of publishing the uncommitted closure"
      (begin
        (as-a "(define (rs) \"Old.\" 1) (share! 'rs)")
        (and (equal? "1" (assq-ref (as-b "(shared-call \"claude:abc/rs\")") 'value))
             (not (ok? (as-a "(define (rs) \"New.\" 2) (share! 'rs) (saved-set! 'poison-snapshot 1)")))
             (not (ok? (as-b "(saved-remove! 'poison-snapshot) (shared-call \"claude:abc/rs\")")))
             (not (member "claude:abc/rs" (names))))))
    (test-assert "bounds: the 33rd share by one participant is refused"
      (let loop ((i 0))
        (cond ((= i 33) #f)
              ((ok? (as-a (format #f "(define (f~a) \"d\" ~a) (share! 'f~a)" i i i))) (loop (+ i 1)))
              (else (= i 31)))))
    (test-assert "the ledger never exceeds 32 rows per owner"
      (<= (count (lambda (row) (equal? "claude:abc" (car row))) (rows)) 32))
    (test-assert "retiring B drops B's rows and refuses B's later evaluations"
      (begin
        (as-b "(define (keep) \"k\" 1) (share! 'keep)")
        (owner 'stage 'leave "claude:def")
        (and (not (member "claude:def/keep" (names)))
             (not (ok? (as-b "1"))))))
    (test-assert "A cannot call a retired participant's function"
      (not (ok? (as-a "(shared-call \"claude:def/keep\")"))))
    (test-assert "a worker restart clears the ledger and the registry"
      (begin
        (system* "pkill" "-KILL" "-P" (number->string child) "-f" "bwrap")
        (usleep 300000)
        (as-a "#t")
        (and (null? (rows))
             (not (ok? (as-a "(shared-call \"claude:abc/double\" 1)")))))))
  (lambda () (stop!)))
(test-end "namespace-isolated")
(exit (if (zero? (test-runner-fail-count runner)) 0 1))
