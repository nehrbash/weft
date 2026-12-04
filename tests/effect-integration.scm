(use-modules (weft isolated) (weft daemon) (weft console) (weft mcp) (weft database) (json)
             (srfi srfi-1) (srfi srfi-64) (ice-9 rdelim) (ice-9 threads) (ice-9 match))
(test-begin "effect-integration")
(define runner (test-runner-current))
(define directory (mkdtemp "/tmp/weft-effect-integration-XXXXXX"))
(define socket-path (string-append directory "/workspace.sock"))
(define console-path (string-append socket-path ".console"))
(define state-path (string-append directory "/state.scm"))
(define token-path (string-append directory "/token"))
(define exec-log (string-append directory "/exec.log"))
(call-with-output-file token-path (lambda (port) (display (make-string 64 #\e) port)))
(chmod token-path #o600)

(define participants
  '(("alpha-cred" "claude:alpha" "s-alpha" "claude" "cid-alpha")
    ("beta-cred" "codex:beta" "s-beta" "codex" "cid-beta")))
(define (verify credential)
  (match (assoc credential participants)
    ((_ participant session provider credential-id)
     `(("participant" . ,participant) ("sessionId" . ,session) ("provider" . ,provider)
       ("credentialId" . ,credential-id) ("owner" . "me")))
    (_ (error "Invalid participant credential"))))

(define child #f)
(define (start!)
  (force-output)
  (set! child (primitive-fork))
  (when (zero? child)
    (catch #t
      (lambda ()
        (parameterize ((participant-verifier verify))
          (serve-isolated socket-path state-path token-path
            #:agents (lambda () '(("owner" . "fixture") ("sessions" . #())))
            #:execute (lambda (type payload)
                        (let ((port (open-file exec-log "a")))
                          (write payload port) (newline port) (close-port port))
                        (usleep (if (string-contains (object->string payload) "slow") 8000000 300000))
                        (list type payload))))
        (primitive-exit 0))
      (lambda args (write args (current-error-port)) (newline (current-error-port)) (primitive-exit 1))))
  (let loop ((remaining 400))
    (unless (and (file-exists? socket-path) (file-exists? console-path)
                 (catch #t (lambda () (remote-evaluate socket-path "#t") #t) (lambda _ #f)))
      (when (zero? remaining) (error "Workspace did not start"))
      (usleep 20000) (loop (- remaining 1)))))
(define* (stop! #:optional (signal SIGTERM))
  (when child (kill child signal) (waitpid child) (set! child #f)))

(define (executions text)
  (if (file-exists? exec-log)
      (call-with-input-file exec-log
        (lambda (port)
          (let loop ((count 0))
            (let ((line (read-line port)))
              (cond ((eof-object? line) count)
                    ((string-contains line text) (loop (+ count 1)))
                    (else (loop count)))))))
      0))

(define (as credential code)
  (remote-evaluate socket-path code #:credential credential))
(define (value-of reply)
  (and (eq? 'ok (assq-ref reply 'status))
       (call-with-input-string (assq-ref reply 'value) read)))
(define (refused? reply text)
  (and (eq? 'error (assq-ref reply 'status))
       (string-contains (string-append (or (assq-ref reply 'value) "") (or (assq-ref reply 'output) "")) text)
       #t))
(define (status-of credential id)
  (value-of (as credential (format #f "(effect-status ~a)" id))))
(define (list-of credential)
  (value-of (as credential "(effect-list)")))
(define (find-id items id)
  (find (lambda (item) (equal? id (assoc-ref item "id"))) (vector->list items)))

;; The owner path Hearth uses: JSON lines through serve-stage-bridge on the console socket.
(define (bridge . requests)
  (let ((input (open-input-string
                 (string-concatenate
                   (map (lambda (request) (string-append (scm->json-string request) "\n")) requests))))
        (output (open-output-string)))
    (serve-stage-bridge #:call (owner-stage-call console-path token-path)
                        #:input input #:output output)
    (map json-string->scm
         (filter (lambda (line) (not (string-null? line)))
                 (string-split (get-output-string output) #\newline)))))
(define (owner-snapshot)
  (assoc-ref (cadr (bridge '(("id" . 1) ("method" . "hello")) '(("id" . 2) ("method" . "snapshot"))))
             "result"))
(define (owner-decide id expected decision)
  "Snapshot then decide in one bridge session, returning the decide reply."
  (let* ((replies (bridge '(("id" . 1) ("method" . "hello"))
                          '(("id" . 2) ("method" . "snapshot"))))
         (workspace (assoc-ref (assoc-ref (cadr replies) "result") "workspace")))
    (caddr (bridge '(("id" . 1) ("method" . "hello"))
                   '(("id" . 2) ("method" . "snapshot"))
                   `(("id" . 3) ("method" . "decide")
                     ("params" . (("generation" . ,workspace) ("id" . ,id)
                                  ("expected" . ,expected) ("decision" . ,decision))))))))

;; The agent's MCP wait tool, served exactly as connect-workspace serves it.
(define (mcp-wait since seconds)
  (let* ((input (open-input-string
                  (string-append
                    (scm->json-string '(("jsonrpc" . "2.0") ("id" . 1) ("method" . "initialize") ("params" . ()))) "\n"
                    (scm->json-string
                      `(("jsonrpc" . "2.0") ("id" . 2) ("method" . "tools/call")
                        ("params" . (("name" . "wait")
                                     ("arguments" . (("generation" . ,(assoc-ref since "generation"))
                                                     ("revision" . ,(assoc-ref since "revision"))
                                                     ("render_seq" . ,(assoc-ref since "render_seq"))
                                                     ("seconds" . ,seconds)))))))
                    "\n")))
         (output (open-output-string))
         (start (get-internal-real-time)))
    (serve-mcp input output
               #:evaluate (lambda (code seconds) '((generation . "g") (status . ok) (value . "()") (output . "")))
               #:look (lambda (zone) (remote-look socket-path zone)) #:isolated? #t)
    (let* ((replies (map json-string->scm (filter (lambda (l) (not (string-null? l)))
                                                   (string-split (get-output-string output) #\newline))))
           (result (assoc-ref (cadr replies) "result")))
      (cons (/ (- (get-internal-real-time) start) internal-time-units-per-second 1.0)
            (assoc-ref result "structuredContent")))))
(define (look) (remote-look socket-path))
(define (field entry key) (assq-ref entry key))
(define (state-of entry)
  (let ((state (and entry (field entry 'state))))
    (if (string? state) (string->symbol state) state)))

(dynamic-wind
  start!
  (lambda ()
    (let ((before (vector-length (assoc-ref (owner-snapshot) "effects")))
          (reply (remote-evaluate socket-path "(effect-propose! 'notify \"anonymous-note\")")))
      (test-assert "anonymous proposal is refused for want of a credential"
        (refused? reply "verified participant credential"))
      (test-assert "the refusal names the reason and points at whoami"
        (and (refused? reply "no credential presented") (refused? reply "(whoami)")))
      (test-equal "anonymous proposal records nothing" before
        (vector-length (assoc-ref (owner-snapshot) "effects"))))

    (define (effect-count) (vector-length (assoc-ref (owner-snapshot) "effects")))
    (define (effect-with text)
      (find (lambda (e) (and (string? (assoc-ref e "payload")) (string-contains (assoc-ref e "payload") text)))
            (vector->list (assoc-ref (owner-snapshot) "effects"))))
    (let* ((before (effect-count))
           (reply (remote-evaluate socket-path
                    "(begin (%effects-mirror! '((next . 1) (proposals) (participant . \"claude:alpha\")))
                            (effect-propose! 'notify \"forged-anonymous\"))")))
      (test-equal "anonymous caller forging a participant mirror is refused" 'error (assq-ref reply 'status))
      (test-equal "the forged anonymous batch commits no effects" before (effect-count)))
    (let* ((before (effect-count))
           (reply (as "alpha-cred"
                    "(begin (effect-propose! 'notify \"batch-then-error\") (error \"boom\"))")))
      (test-assert "a failing evaluation says its proposals were discarded"
        (refused? reply "discarded because the evaluation failed"))
      (test-equal "a failing evaluation commits none of its proposals" before (effect-count)))
    (let* ((before (effect-count))
           (reply (as "alpha-cred"
                    "(begin (%effects-mirror! '((next . 9999) (proposals) (participant . \"codex:beta\")))
                            (effect-propose! 'notify \"forged-next\"))")))
      (test-assert "a forged mirror next is refused as an id mismatch" (refused? reply "proposal id mismatch"))
      (test-equal "the forged batch commits no effects" before (effect-count))
      (test-assert "a forged mirror cannot create the forged id" (not (find-id (assoc-ref (owner-snapshot) "effects") 9999))))
    (define (own-ids) (map (lambda (e) (field e 'id)) (or (list-of "alpha-cred") '())))
    (for-each
      (lambda (case)
        (let* ((label (car case)) (text (format #f "mixed-~a" label))
               (before (effect-count)) (listed (own-ids))
               (reply (as "alpha-cred" (format #f "(begin ~a (effect-propose! 'notify ~s))" (cadr case) text))))
          (test-equal (format #f "~a with a proposal reports an error" label) 'error (assq-ref reply 'status))
          (test-equal (format #f "~a with a proposal commits zero proposals" label) before (effect-count))
          (test-assert (format #f "~a leaves no hidden proposal in effect-list" label)
            (equal? listed (own-ids)))))
      '(("invalid stage-publish!" "(stage-publish! 'mixed-zone 'no-such-kind '((a 1)))")
        ("stale-epoch stage-layout!" "(stage-layout! 987654 '((nowhere 1 1 10 10)))")))

    (let* ((reply (as "alpha-cred" "(effect-propose! 'notify \"alpha-note\")"))
           (id (value-of reply))
           (beta-id (value-of (as "beta-cred" "(effect-propose! 'notify \"beta-note\")")))
           (snapshot (owner-snapshot))
           (record (find-id (assoc-ref snapshot "effects") id)))
      (test-assert "propose returns an integer id" (integer? id))
      (test-equal "reply proposals list the same id" (list id)
        (call-with-input-string (assq-ref reply 'proposals) read))
      (test-assert "participants get distinct host ids" (and (integer? beta-id) (not (= id beta-id))))
      (test-assert "the owner sees the returned id" record)
      (test-equal "owner sees the verified proposer" "claude:alpha" (and record (assoc-ref record "proposer")))
      (test-equal "owner sees the proposing session" "s-alpha" (and record (assoc-ref record "session")))
      (test-equal "owner sees the exact pending payload" "pending" (and record (assoc-ref record "state")))
      (test-assert "pending payload is exact content"
        (and record (string-contains (assoc-ref record "payload") "alpha-note")))
      (test-equal "proposer sees its pending proposal" 'pending
        (state-of (status-of "alpha-cred" id)))

      (test-assert "other participant cannot read the status"
        (refused? (as "beta-cred" (format #f "(effect-status ~a)" id)) "no retained proposal of yours"))
      (test-assert "other participant's list omits it"
        (let ((items (list-of "beta-cred")))
          (and (list? items) (not (any (lambda (e) (eqv? id (field e 'id))) items))
               (any (lambda (e) (eqv? beta-id (field e 'id))) items))))
      (test-equal "anonymous caller cannot read the status" 'error
        (assq-ref (remote-evaluate socket-path (format #f "(effect-status ~a)" id)) 'status))

      (test-assert "changed content cannot be approved"
        (not (assoc-ref (owner-decide id "(notify \"other\")" "approve") "ok")))
      (test-equal "refused decision executed nothing" 0 (executions "alpha-note"))

      (let* ((since (look)) (woken #f)
             (waiter (call-with-new-thread (lambda () (set! woken (mcp-wait since 20))))))
        (usleep 500000)
        (test-assert "owner approval through the bridge succeeds"
          (assoc-ref (owner-decide id "(notify \"alpha-note\")" "approve") "ok"))
        (join-thread waiter)
        (test-assert "MCP wait wakes on the decision, not its deadline" (< (car woken) 10))
        (test-assert "wait reports a new revision"
          (not (equal? (assoc-ref (cdr woken) "revision") (assoc-ref since "revision"))))
        (let loop ((since (cdr woken)) (rounds 0))
          (let ((s (status-of "alpha-cred" id)))
            (unless (or (> rounds 10) (eq? 'completed (state-of s)))
              (let ((next (mcp-wait since 5)))
                (loop (cdr next) (+ rounds 1)))))))
      (let ((s (status-of "alpha-cred" id)))
        (test-equal "proposer reads the completed outcome" 'completed (state-of s))
        (test-assert "outcome carries the connector receipt"
          (and s (string? (field s 'receipt)) (string-contains (field s 'receipt) "alpha-note")))
        (test-assert "outcome is timestamped" (and s (number? (field s 'decided)) (number? (field s 'finished)))))
      (test-equal "approved effect executed once" 1 (executions "alpha-note"))
      (let ((record (find-id (assoc-ref (owner-snapshot) "effects") id)))
        (test-equal "owner sees the outcome attributed" "claude:alpha" (and record (assoc-ref record "proposer")))
        (test-assert "owner record has outcome and times"
          (and record (assoc-ref record "outcome") (number? (assoc-ref record "decidedAt"))
               (number? (assoc-ref record "finishedAt")))))
      (let* ((text (make-string 3000 #\r))
             (long (value-of (as "alpha-cred" (format #f "(effect-propose! 'notify ~s)" text))))
             (full (string-length (object->string (list 'notify text)))))
        (test-assert "a long-receipt effect is approved"
          (assoc-ref (owner-decide long (object->string (list 'notify text)) "approve") "ok"))
        (let loop ((n 100))
          (unless (or (zero? n) (eq? 'completed (state-of (status-of "alpha-cred" long))))
            (usleep 100000) (loop (- n 1))))
        (let ((s (status-of "alpha-cred" long)))
          (test-equal "receipt preview is clipped to 1024" 1024 (and s (string? (field s 'receipt)) (string-length (field s 'receipt))))
          (test-equal "receipt-length is the full receipt length" full (and s (field s 'receipt-length)))
          (test-equal "receipt-truncated says so" #t (and s (field s 'receipt-truncated))))
        (let ((record (find-id (assoc-ref (owner-snapshot) "effects") long)))
          (test-equal "owner outcome marks truncation" #t (and record (assoc-ref record "outcomeTruncated")))
          (test-assert "owner outcome preview is at most 200 characters"
            (and record (string? (assoc-ref record "outcome")) (<= (string-length (assoc-ref record "outcome")) 200))))
        (let ((s (status-of "alpha-cred" id)))
          (test-equal "a short receipt is not marked truncated" #f (and s (field s 'receipt-truncated)))))
      (test-equal "a second approval of the same effect is refused" #f
        (assoc-ref (owner-decide id "(notify \"alpha-note\")" "approve") "ok"))
      (test-equal "still executed once" 1 (executions "alpha-note"))

      (let* ((slow (value-of (as "beta-cred" "(effect-propose! 'notify \"slow-beta\")"))))
        (test-assert "slow approval returns without waiting for the connector"
          (let ((start (get-internal-real-time)))
            (and (assoc-ref (owner-decide slow "(notify \"slow-beta\")" "approve") "ok")
                 (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 5))))
        (let loop ((n 100)) (unless (or (zero? n) (= 1 (executions "slow-beta"))) (usleep 50000) (loop (- n 1))))
        (stop! SIGKILL)
        (start!)
        (test-equal "restart reads the completed outcome again" 'completed
          (let ((s (status-of "alpha-cred" id))) (state-of s)))
        (test-assert "receipt survives restart"
          (let ((s (status-of "alpha-cred" id))) (and s (string? (field s 'receipt)) (string-contains (field s 'receipt) "alpha-note"))))
        (test-assert "other participant still denied after restart"
          (refused? (as "beta-cred" (format #f "(effect-status ~a)" id)) "no retained proposal of yours"))
        (test-equal "interrupted effect is reported, not resumed" 'interrupted
          (let ((s (status-of "beta-cred" slow))) (state-of s)))
        (usleep 1000000)
        (test-equal "restart replays nothing" '(1 1) (list (executions "alpha-note") (executions "slow-beta")))
        (test-equal "attribution survives restart" "codex:beta"
          (assoc-ref (find-id (assoc-ref (owner-snapshot) "effects") slow) "proposer"))
        (test-assert "the interrupted effect cannot be approved again"
          (not (assoc-ref (owner-decide slow "(notify \"slow-beta\")" "approve") "ok"))))

      (as "alpha-cred" (string-append "(begin " (string-join (map (lambda (n) (format #f "(effect-propose! 'notify \"filler-~a\")" n)) (iota 20)) " ") ")"))
      (as "alpha-cred" (string-append "(begin " (string-join (map (lambda (n) (format #f "(effect-propose! 'notify \"filler-b~a\")" n)) (iota 14)) " ") ")"))
      (test-equal "effect-list stays bounded at 32" 32 (length (or (list-of "alpha-cred") '())))
      (test-equal "an owned record older than the latest 32 is still readable" 'completed
        (let ((s (status-of "alpha-cred" id))) (state-of s)))
      (test-assert "the next effect-list page reaches the older record"
        (let* ((page (list-of "alpha-cred"))
               (oldest (and (pair? page) (field (last page) 'id)))
               (older (and oldest (value-of (as "alpha-cred" (format #f "(effect-list #:before ~a)" oldest))))))
          (and (list? older) (any (lambda (e) (eqv? id (field e 'id))) older)))))

    ;; The host holds the database open exclusively: the trigger is installed and
    ;; removed only while it is stopped, and this process closes its handle first.
    (define (with-stopped-database statements)
      (stop!)
      (database-call state-path (map sql statements))
      (database-close! state-path)
      (start!))
    (with-stopped-database
      '("CREATE TRIGGER effect_integration_refuse BEFORE INSERT ON stage_effects BEGIN SELECT RAISE(ABORT, 'effect-integration rollback'); END"))
    (let* ((before (owner-snapshot)) (count (vector-length (assoc-ref before "effects"))) (listed (own-ids))
           (reply (as "alpha-cred" "(effect-propose! 'notify \"rollback-note\")")))
      (test-assert "a refused database transaction fails the proposal" (refused? reply "effect-integration rollback"))
      (test-equal "the refused transaction leaves no effect in memory" count (effect-count))
      (test-equal "the refused transaction does not advance the look revision"
        (assoc-ref before "revision") (assoc-ref (owner-snapshot) "revision"))
      (test-assert "the proposer sees no hidden rollback proposal"
        (equal? listed (own-ids))))
    (with-stopped-database '("DROP TRIGGER effect_integration_refuse"))
    (test-assert "after restart the rolled-back proposal never existed"
      (not (effect-with "rollback-note")))
    (let* ((ids (map (lambda (e) (assoc-ref e "id")) (vector->list (assoc-ref (owner-snapshot) "effects"))))
           (fresh (value-of (as "alpha-cred" "(effect-propose! 'notify \"after-rollback\")"))))
      (test-assert "proposals resume with a fresh id after rollback"
        (and (integer? fresh) (not (member fresh ids))
             (equal? fresh (assoc-ref (effect-with "after-rollback") "id")))))

    ;; The host holds the database open exclusively, so inspect it stopped.
    (stop!)
    (test-assert "state database opens once the host stops"
      (catch #t (lambda () (database-call state-path (list (sql-query "SELECT 1"))) #t)
        (lambda args (format (current-error-port) "database-call: ~s~%" args) #f)))
    (let ((tables (map (lambda (row) (vector-ref row 0))
                       (vector->list (car (database-call state-path
                                            (list (sql-query "SELECT name FROM sqlite_master WHERE type='table'"))))))))
      (test-assert "control: the state database enforces stage foreign keys"
        (catch #t
          (lambda ()
            (database-call state-path
              (list (sql "INSERT INTO stage_zones (id, kind, data, revision, participant, access, inputs, outputs) VALUES ('ghost-zone', 'text', '\"x\"', 1, 'nobody:ghost', 'creator', '{}', '{}')"))
              #:transaction? #t)
            #f)
          (lambda args (string-contains (string-upcase (object->string args)) "FOREIGN KEY"))))
      (test-assert "an effects table exists in the state database" (member "stage_effects" tables))
      (define (insert-effect id proposer legacy)
        (database-call state-path
          (list (sql "INSERT INTO stage_effects (id, proposer, legacy, type, payload, state) VALUES (?, ?, ?, 'notify', '\"x\"', 'pending')"
                     id proposer legacy))
          #:transaction? #t))
      (define (rejected-with? thunk text)
        (catch #t (lambda () (thunk) #f)
          (lambda args (and (string-contains (string-upcase (object->string args)) text) #t))))
      (test-assert "an effect with an unknown proposer is rejected by a foreign key"
        (and (member "stage_effects" tables)
             (rejected-with? (lambda () (insert-effect 999999 "nobody:ghost" 0)) "FOREIGN KEY")))
      (test-assert "a non-legacy effect must name a proposer"
        (and (member "stage_effects" tables)
             (rejected-with? (lambda () (insert-effect 999998 (quote null) 0)) "CHECK")))
      (test-assert "control: a real participant is accepted as proposer"
        (and (member "stage_effects" tables)
             (catch #t (lambda () (insert-effect 999997 "claude:alpha" 0) #t) (lambda _ #f))))))
  (lambda ()
    (stop!)
    (system* "rm" "-rf" directory)))
(define failures (test-runner-fail-count runner))
(test-end "effect-integration")
(exit (if (zero? failures) 0 1))
