(use-modules (weft isolated) (weft daemon) (weft state) (weft console) (weft database) (json)
             (srfi srfi-64) (srfi srfi-1) (srfi srfi-13) (ice-9 rdelim))
(test-begin "stage-isolated")
(define runner (test-runner-current))
(define directory (mkdtemp "/tmp/weft-stage-isolated-XXXXXX"))
(define socket-path (string-append directory "/workspace.sock"))
(define state-path (string-append directory "/state.scm"))
(define token-path (string-append directory "/token"))
(define inventory-path (string-append directory "/inventory"))
(define token (make-string 64 #\a))
(define child #f)
(define observed-generation #f)
(call-with-output-file token-path (lambda (port) (display token port)))
(chmod token-path #o600)
(define (inventory! value)
  (call-with-output-file inventory-path (lambda (port) (write value port))))
(define (sessions! . statuses)
  (inventory! `(("owner" . "me")
                ("sessions" . ,(list->vector
                                 (map (lambda (status) `(("ownerId" . "claude:abc") ("status" . ,status)))
                                      statuses))))))
(sessions! "active")
(define (verify credential)
  (cond ((equal? credential "good")
         '(("participant" . "claude:abc") ("sessionId" . "s1") ("provider" . "claude")
           ("credentialId" . "cid") ("owner" . "me")))
        ((equal? credential "other")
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
            #:agents (lambda ()
                       (let ((inventory (call-with-input-file inventory-path read)))
                         (if (eq? 'unavailable inventory) (error "Broker unavailable") inventory)))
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
(define (as-other code) (remote-evaluate socket-path code #:credential "other"))
(define (value code) (call-with-input-string (assq-ref (evaluate code) 'value) read))
(define (owner operation . args) (apply owner-request socket-path token operation args))
(define (snapshot) (json-string->scm (assq-ref (owner 'stage-snapshot) 'value)))
(define (wait-snapshot before)
  (let ((output (open-output-string)))
    (serve-stage-bridge
      #:call (owner-stage-call (string-append socket-path ".console") token-path)
      #:input (open-input-string
                (string-append (scm->json-string
                                 `(("id" . 1) ("method" . "wait")
                                   ("params" . (("generation" . ,(assoc-ref before "generation"))
                                                ("revision" . ,(assoc-ref before "revision")) ("seconds" . 1))))) "\n"))
      #:output output)
    (assoc-ref (json-string->scm (get-output-string output)) "result")))
(define (peer snap)
  (find (lambda (p) (equal? "claude:abc" (assoc-ref p "id")))
        (vector->list (assoc-ref snap "participants"))))
(define (presence snap) (and (peer snap) (assoc-ref (peer snap) "presence")))
(define (stage . args) (json-string->scm (assq-ref (apply owner 'stage args) 'value)))
(define (zone-of snap id)
  (let loop ((zones (vector->list (assoc-ref snap "zones"))))
    (cond ((null? zones) #f) ((equal? id (assoc-ref (car zones) "id")) (car zones)) (else (loop (cdr zones))))))
(let* ((project (@@ (weft isolated) participant-presence))
       (durable (list->vector
                  (cons '(("id" . "owner") ("kind" . "owner"))
                        (map (lambda (n) `(("id" . ,(format #f "old:~a" n)) ("kind" . "agent") ("origin" . "me")))
                             (iota 127)))))
       (inventory `(("owner" . "me")
                    ("sessions" . ,(list->vector
                                     (map (lambda (n) `(("ownerId" . ,(format #f "new:~a" n)) ("status" . "idle")))
                                          (iota 128))))))
       (projected (project durable inventory '#())))
  (test-equal "roster fits all durable and live-only peers" 256 (vector-length projected))
  (test-equal "failed observation retains bounded live-only membership" 256
    (vector-length (project durable #f projected)))
  (test-assert "failed observation retains no cached live status"
    (every (lambda (p) (equal? "unknown" (assoc-ref p "presence"))) (cdr (vector->list (project durable #f projected)))))
  (test-equal "reserved and malformed identities cannot synthesize participants" 128
    (vector-length
      (project durable '(("owner" . "me")
                         ("sessions" . #((("ownerId" . "owner") ("status" . "active"))
                                         (("ownerId" . "bad id") ("status" . "idle"))))) '#())))
  (let ((peers (project durable
                       `(("owner" . "me")
                         ("sessions" . #((("ownerId" . ,(make-string 129 #\a)) ("status" . "idle"))
                                         (("ownerId" . "new:peer") ("status" . "idle"))
                                         (("ownerId" . "new:peer") ("status" . "active"))))) '#())))
    (test-equal "oversized identity does not hide representable peers or duplicate sessions" 129 (vector-length peers))
    (test-equal "live-only duplicate sessions aggregate working presence" "working"
      (assoc-ref (vector-ref peers 128) "presence")))
  (test-equal "foreign broker cannot replace a durable identity" "unknown"
    (assoc-ref (vector-ref
                 (project durable '(("owner" . "foreign")
                                    ("sessions" . #((("ownerId" . "old:0") ("status" . "active"))))) '#()) 1)
               "presence")))
(dynamic-wind
  start!
  (lambda ()
    (let ((before (snapshot)))
      (test-equal "live peer appears before its first workspace evaluation" "working" (presence before))
      (test-equal "discovery does not fabricate a stage credential" #f (assoc-ref (peer before) "verified"))
      (test-equal "anonymous worker sees the live peer before it joins" "working"
        (presence (call-with-input-string (assq-ref (anonymous "(stage-snapshot)") 'value) read)))
      (sessions! "idle")
      (test-equal "live-only peer follows broker turn completion" "idle" (presence (wait-snapshot before)))
      (inventory! 'unavailable)
      (test-equal "failed discovery retains a live-only peer as unknown" "unknown" (presence (snapshot)))
      (inventory! '(("owner" . "me") ("sessions" . #((("ownerId" . "claude:abc") ("status" . "broken"))))))
      (test-equal "malformed inventory retains a live-only peer as unknown" "unknown" (presence (snapshot)))
      (sessions! "retained")
      (test-equal "successful retained inventory removes a live-only peer" #f (peer (snapshot)))
      (sessions! "active")
      (test-equal "live-only peer reappears after recovery" "working" (presence (snapshot)))
      (sessions!)
      (test-equal "successful absent inventory removes a live-only peer" #f (peer (snapshot)))
      (sessions! "active")
      (test-assert "observation grants no anonymous stage authority"
        (string-contains (assq-ref (anonymous "(stage-acquire!)") 'output) "unverified"))
      (let ((after (snapshot)))
        (test-equal "roster changes do not mutate durable stage revision" (assoc-ref before "stageRevision")
          (assoc-ref after "stageRevision"))
        (test-equal "roster changes preserve driver control" (assoc-ref before "control") (assoc-ref after "control")))
      (stop!)
      (test-equal "observation creates no participant database row" 1
        (vector-ref (vector-ref (car (database-call state-path
                                       (list (sql-query "SELECT COUNT(*) FROM stage_participants")))) 0) 0))
      (database-close! state-path)
      (inventory! 'unavailable)
      (start!)
      (test-equal "restart restores no cached live-only membership" #f (peer (snapshot)))
      (sessions! "active"))
    (test-equal "sandbox queues a publish" 'ok
      (assq-ref (evaluate "(stage-publish! 'f 'form '((who \"Who\" text)))") 'status))
    (test-assert "host applied it with the verified participant as author"
      (equal? "claude:abc" (assoc-ref (zone-of (snapshot) "f") "participant")))
    (test-equal "first authenticated evaluation deduplicates live and durable identities" 1
      (count (lambda (p) (equal? "claude:abc" (assoc-ref p "id"))) (vector->list (assoc-ref (snapshot) "participants"))))
    (test-assert "authenticated join supplies the durable credential" (assoc-ref (peer (snapshot)) "verified"))
    (test-equal "active broker session is working" "working" (presence (snapshot)))
    (let ((before (snapshot)))
      (sessions! "idle")
      (let ((after (wait-snapshot before)))
        (test-equal "loaded broker session is idle" "idle" (presence after))
        (test-assert "presence wakes revision-based observers"
          (> (assoc-ref after "revision") (assoc-ref before "revision")))
        (test-equal "presence does not mutate the durable stage" (assoc-ref before "stageRevision")
          (assoc-ref after "stageRevision"))
        (test-equal "unchanged presence keeps the revision" (assoc-ref after "revision")
          (assoc-ref (snapshot) "revision"))))
    (test-equal "worker mirror has the same host-owned presence" "idle"
      (presence (value "(stage-snapshot)")))
    (sessions! "retained")
    (test-equal "retained history is offline" "offline" (presence (snapshot)))
    (sessions!)
    (test-equal "absent session in a successful inventory is offline" "offline" (presence (snapshot)))
    (inventory! 'unavailable)
    (test-equal "broker failure is unknown, not offline" "unknown" (presence (snapshot)))
    (inventory! '(("owner" . "me") ("sessions" . #((("ownerId" . "claude:abc") ("status" . "broken"))))))
    (test-equal "malformed broker inventory is unknown" "unknown" (presence (snapshot)))
    (inventory! '(("owner" . "another-host") ("sessions" . #((("ownerId" . "claude:abc") ("status" . "active"))))))
    (test-equal "matching name from another broker is not presence" "unknown" (presence (snapshot)))
    (sessions! "retained" "idle" "active")
    (test-equal "any active attachment wins over retained duplicates" "working" (presence (snapshot)))
    (sessions! "retained" "idle")
    (test-equal "idle attachment wins over retained duplicates" "idle" (presence (snapshot)))
    (sessions! "retained")
    (stop!) (start!)
    (test-equal "restart does not resurrect cached presence" "offline" (presence (snapshot)))
    (test-equal "offline authors retain their zones" "claude:abc"
      (assoc-ref (zone-of (snapshot) "f") "participant"))
    (sessions! "active")
    (test-equal "reconnected session resumes working presence" "working" (presence (snapshot)))
    (stage 'leave "claude:abc")
    (test-equal "retirement does not stop a working session" "working" (presence (snapshot)))
    (stage 'readmit "claude:abc")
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
    ;; btn (controls, press: string) -> shown (text, value: string)
    (let* ((inputs (lambda () (assoc-ref (zone-of (snapshot) "shown") "inputs")))
           (btn-revision (lambda () (assoc-ref (zone-of (snapshot) "btn") "revision")))
           (emit-output (lambda (reply) (assq-ref reply 'output))))
      (evaluate "(stage-publish! 'btn 'controls '((buttons ((id . \"go\")) ((id . \"stop\")))))")
      (evaluate "(stage-publish! 'shown 'text \"idle\")")
      (test-assert "the owner wires the route"
        (assoc-ref (stage 'connect (assoc-ref (assoc-ref (snapshot) "control") "epoch")
                          "r-press" "btn" "press" "shown" "value") "ok"))
      (test-assert "an emit by the zone's writer is delivered without a driving lease"
        (let* ((before (assoc-ref (snapshot) "control"))
               (reply (evaluate "(stage-emit! 'btn 'press \"go\")")))
          (and (eq? 'ok (assq-ref reply 'status))
               (equal? "go" (assoc-ref (inputs) "value"))
               (equal? before (assoc-ref (snapshot) "control")))))
      (test-assert "an emit leaves the target's own outputs alone"
        (null? (or (assoc-ref (zone-of (snapshot) "shown") "outputs") '())))
      (test-assert "the writer's emit is recorded on its zone output"
        (equal? "go" (assoc-ref (assoc-ref (zone-of (snapshot) "btn") "outputs") "press")))
      (test-assert "an anonymous caller cannot emit"
        (let ((reply (anonymous "(stage-emit! 'btn 'press \"anon\")")))
          (and (eq? 'error (assq-ref reply 'status))
               (string-contains (emit-output reply) "unverified")
               (equal? "go" (assoc-ref (inputs) "value")))))
      (test-assert "a verified non-writer cannot emit"
        (let ((reply (as-other "(stage-emit! 'btn 'press \"intruder\")")))
          (and (eq? 'error (assq-ref reply 'status))
               (equal? "go" (assoc-ref (inputs) "value")))))
      (test-assert "a stale expected revision is refused and nothing changes"
        (let ((reply (evaluate (format #f "(stage-emit! 'btn 'press \"late\" ~a)" (+ 7 (btn-revision))))))
          (and (eq? 'error (assq-ref reply 'status))
               (string-contains (emit-output reply) "stale-revision")
               (equal? "go" (assoc-ref (inputs) "value")))))
      (test-assert "the current expected revision is accepted"
        (let ((reply (evaluate (format #f "(stage-emit! 'btn 'press \"stop\" ~a)" (btn-revision)))))
          (and (eq? 'ok (assq-ref reply 'status))
               (equal? "stop" (assoc-ref (inputs) "value")))))
      (test-assert "an unknown output port is a reported failure, not a success"
        (let ((reply (evaluate "(stage-emit! 'btn 'nope \"x\")")))
          (and (eq? 'error (assq-ref reply 'status))
               (string-contains (emit-output reply) "invalid-port"))))
      (test-assert "a value that is not an allowed button is refused and delivers nothing"
        (let ((reply (evaluate "(stage-emit! 'btn 'press 42)")))
          (and (eq? 'error (assq-ref reply 'status))
               (equal? "stop" (assoc-ref (inputs) "value")))))
      (test-equal "emitting a missing zone is a reported failure" 'error
        (assq-ref (evaluate "(stage-emit! 'ghost 'press \"x\")") 'status))
      (test-equal "a malformed call is a reported failure" 'error
        (assq-ref (evaluate "(stage-emit! 'btn)") 'status))
      (test-assert "the existing image and publish APIs still work beside emit"
        (eq? 'ok (assq-ref (evaluate "(stage-publish! 'after 'text \"still here\")") 'status))))
    (let ((gi-value (lambda () (assoc-ref (assoc-ref (zone-of (snapshot) "gi") "inputs") "value")))
          (out (lambda (reply) (assq-ref reply 'output))))
      (test-assert "an anonymous caller cannot publish a graph"
        (let ((reply (anonymous "(stage-publish! 'anon 'graph '((nodes ((id . \"a\")))))")))
          (and (eq? 'error (assq-ref reply 'status)) (not (zone-of (snapshot) "anon")))))
      (test-assert "a malformed graph is a reported failure and publishes nothing"
        (let ((reply (evaluate "(stage-publish! 'bad 'graph '((nodes ((id . \"a\")) ((id . \"a\")))))")))
          (and (eq? 'error (assq-ref reply 'status)) (string-contains (out reply) "invalid-data")
               (not (zone-of (snapshot) "bad")))))
      (test-equal "a verified participant publishes a graph" 'ok
        (assq-ref (evaluate "(stage-publish! 'gr 'graph '((nodes ((id . \"a\") (label . \"Alpha\")) ((id . \"b\"))) (edges ((from . \"a\") (to . \"b\")) ((from . \"a\") (to . \"a\")))))") 'status))
      (test-equal "with the verified participant as author" "claude:abc" (assoc-ref (zone-of (snapshot) "gr") "participant"))
      (test-equal "labels are normalized" '("Alpha" "b")
        (map (lambda (n) (assoc-ref n "label")) (vector->list (assoc-ref (assoc-ref (zone-of (snapshot) "gr") "data") "nodes"))))
      (evaluate "(stage-publish! 'gi 'inspector '((entries)))")
      (test-assert "the owner wires graph node to an inspector"
        (assoc-ref (stage 'connect (assoc-ref (assoc-ref (snapshot) "control") "epoch") "r-node" "gr" "node" "gi" "value") "ok"))
      (test-assert "the writer selects a node by id"
        (eq? 'ok (assq-ref (evaluate "(stage-emit! 'gr 'selection \"a\")") 'status)))
      (test-equal "the inspector receives the derived record" '("a" "Alpha" 1 2)
        (map (lambda (k) (assoc-ref (gi-value) k)) '("id" "label" "in_degree" "out_degree")))
      (test-assert "an unknown node id is refused and changes nothing"
        (let ((reply (evaluate "(stage-emit! 'gr 'selection \"nope\")")))
          (and (eq? 'error (assq-ref reply 'status)) (string-contains (out reply) "invalid-port")
               (equal? "a" (assoc-ref (gi-value) "id")))))
      (test-assert "an index is not a node id"
        (eq? 'error (assq-ref (evaluate "(stage-emit! 'gr 'selection 1)") 'status)))
      (test-assert "the derived node output is not emittable"
        (let ((reply (evaluate "(stage-emit! 'gr 'node '((id . \"b\")))")))
          (and (eq? 'error (assq-ref reply 'status)) (string-contains (out reply) "invalid-port"))))
      (test-assert "an anonymous caller cannot emit"
        (let ((reply (anonymous "(stage-emit! 'gr 'selection \"b\")")))
          (and (eq? 'error (assq-ref reply 'status)) (equal? "a" (assoc-ref (gi-value) "id")))))
      (test-assert "a verified non-writer cannot emit"
        (let ((reply (as-other "(stage-emit! 'gr 'selection \"b\")")))
          (and (eq? 'error (assq-ref reply 'status)) (equal? "a" (assoc-ref (gi-value) "id")))))
      (test-assert "republishing changed content clears the selection and the inspector value"
        (begin (evaluate "(stage-publish! 'gr 'graph '((nodes ((id . \"b\")))))")
               (and (not (assoc "selection" (assoc-ref (zone-of (snapshot) "gr") "outputs")))
                    (not (assoc "value" (assoc-ref (zone-of (snapshot) "gi") "inputs")))))))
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
    (test-assert "a cold agent finds stage-emit! through the real evaluator"
      (let ((listing (value "(workspace-functions #:prefix \"stage-e\")")))
        (and (member 'stage-emit! (map (lambda (e) (assq-ref e 'name)) (assq-ref listing 'entries)))
             (= (assq-ref listing 'remaining) 0))))
    (test-assert "describe documents a function and a docstring-bearing user procedure"
      (begin (evaluate "(define (cold-helper x) \"Helps cold agents.\" x)")
             (let ((emit (value "(workspace-describe 'stage-emit!)"))
                   (mine (value "(workspace-describe 'cold-helper)")))
               (and (string-contains (assq-ref emit 'signature) "EXPECTED-REVISION")
                    (eq? 'user-defined (assq-ref mine 'origin))
                    (equal? "Helps cold agents." (assq-ref mine 'documentation))))))
    (test-assert "the real worker lists no internal or trusted-only names"
      (let ((names (map (lambda (e) (symbol->string (assq-ref e 'name)))
                        (assq-ref (value "(workspace-functions #:limit 128)") 'entries))))
        (and (not (any (lambda (n) (string-prefix? "%" n)) names))
             (not (member "job-start" names)) (not (member "session-list" names)))))
    (test-assert "an anonymous caller can read the guide"
      (eq? 'ok (assq-ref (anonymous "(workspace-describe 'stage-emit!)") 'status)))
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
        (assoc-ref (assoc-ref (snapshot) "control") "driver")))
    (let* ((read-value (lambda (reply) (call-with-input-string (assq-ref reply 'value) read)))
           (out (lambda (reply) (or (assq-ref reply 'output) "")))
           (text (lambda (reply) (string-append (or (assq-ref reply 'value) "") (out reply)))))
      ;; Identity: every hosted session carries its own credential, and whoami says so.
      (test-assert "two verified participants both publish in the same host"
        (and (eq? 'ok (assq-ref (evaluate "(stage-publish! 'cz1 'text \"a\")") 'status))
             (eq? 'ok (assq-ref (as-other "(stage-publish! 'cz2 'text \"b\")") 'status))
             (equal? "claude:abc" (assoc-ref (zone-of (snapshot) "cz1") "participant"))
             (equal? "claude:def" (assoc-ref (zone-of (snapshot) "cz2") "participant"))))
      (let ((me (read-value (evaluate "(whoami)"))))
        (test-equal "whoami reports a verified participant" '(#t "claude:abc" "cid" "joined")
          (map (lambda (key) (assq-ref me key)) '(verified participant credential-id reason)))
        (test-assert "whoami never carries the raw credential"
          (not (string-contains (assq-ref (evaluate "(whoami)") 'value) "good"))))
      (let ((nobody (read-value (anonymous "(whoami)"))))
        (test-assert "whoami as an anonymous caller says no credential was presented"
          (and (not (assq-ref nobody 'verified)) (not (assq-ref nobody 'participant))
               (string-contains (assq-ref nobody 'reason) "no credential"))))
      (let ((bad (read-value (remote-evaluate socket-path "(whoami)" #:credential "bogus"))))
        (test-assert "whoami with a rejected credential says rejected"
          (and (not (assq-ref bad 'verified)) (string-contains (assq-ref bad 'reason) "rejected"))))
      (test-equal "stage-credential follows the verification" '(#t #f)
        (list (value "(stage-credential)") (read-value (anonymous "(stage-credential)"))))
      (test-assert "workspace-state carries the caller's identity"
        (eq? #t (assq-ref (assq-ref (value "(workspace-state)") 'identity) 'verified)))
      (test-assert "a refused anonymous write names the caller, the reason and whoami"
        (let ((reply (anonymous "(stage-publish! 'anon2 'text \"x\")")))
          (and (eq? 'error (assq-ref reply 'status))
               (string-contains (out reply) "refused")
               (string-contains (out reply) "unverified")
               (string-contains (out reply) "caller is anonymous")
               (string-contains (out reply) "no credential presented")
               (string-contains (out reply) "(whoami)"))))
      (test-assert "the help topics point at whoami"
        (every (lambda (topic) (string-contains (value (format #f "(workspace-help '~a)" topic)) "(whoami)"))
               '(stage effects collaboration)))
      ;; Live panels: a saved value drives a zone under its binder's authority.
      (let* ((wxz (lambda () (zone-of (snapshot) "wxz")))
             (rows (lambda () (vector->list (assoc-ref (assoc-ref (wxz) "data") "rows"))))
             (revision (lambda () (assoc-ref (wxz) "revision")))
             (follows (lambda () (vector->list (value "(stage-follows)")))))
        (test-equal "follow publishes immediately" 'ok
          (assq-ref (evaluate "(begin (saved-set! 'wx '((name t) (a 1) (b 2))) (stage-follow! 'wxz 'table 'wx))") 'status))
        (test-equal "the followed zone is a table authored by the binder"
          '("table" "claude:abc" (#("a" 1) #("b" 2)))
          (list (assoc-ref (wxz) "kind") (assoc-ref (wxz) "participant") (rows)))
        (test-equal "binding in the same evaluation publishes once" 1 (revision))
        (let ((reply (anonymous "(saved-set! 'wx '((name t) (a 9)))")))
          (test-equal "an anonymous saved-set! refreshes without an error" '(ok "")
            (list (assq-ref reply 'status) (out reply)))
          (test-equal "the zone shows the new data under the binder" '((#("a" 9)) "claude:abc")
            (list (rows) (assoc-ref (wxz) "participant")))
          (test-equal "and its revision advanced" 2 (revision)))
        (test-equal "another participant's saved-set! refreshes too" '(ok (#("a" 5)))
          (list (assq-ref (as-other "(saved-set! 'wx '((name t) (a 5)))") 'status) (rows)))
        (let ((before (revision)))
          (anonymous "(saved-set! 'wx '((name t) (a 5)))")
          (test-equal "an unchanged saved value does not republish" before (revision)))
        (test-assert "an anonymous caller cannot bind a zone"
          (let ((reply (anonymous "(stage-follow! 'qz 'table 'wx)")))
            (and (eq? 'error (assq-ref reply 'status)) (string-contains (out reply) "caller is anonymous")
                 (= 1 (length (follows))) (not (zone-of (snapshot) "qz")))))
        (test-equal "binding needs an existing saved name" 'error
          (assq-ref (evaluate "(stage-follow! 'qz 'table 'missing)") 'status))
        (test-assert "another participant cannot unfollow the binder's zone"
          (let ((reply (as-other "(stage-unfollow! 'wxz)")))
            (and (eq? 'error (assq-ref reply 'status)) (string-contains (out reply) "claude:abc")
                 (= 1 (length (follows))))))
        (test-equal "the binder unfollows" 'ok (assq-ref (evaluate "(stage-unfollow! 'wxz)") 'status))
        (anonymous "(saved-set! 'wx '((name t) (a 6)))")
        (test-equal "an unfollowed zone keeps its content" '(#("a" 5)) (rows))
        (evaluate "(stage-follow! 'wxz 'table 'wx)")
        (stop!) (start!)
        (anonymous "(saved-set! 'wx '((name t) (a 7)))")
        (test-equal "bindings survive a restart" '(#("a" 7)) (rows))
        (stage 'leave "claude:abc")
        (let ((reply (anonymous "(saved-set! 'wx '((name t) (a 8)))")))
          (stage 'readmit "claude:abc")
          (test-assert "a retired binder's follow reports once and is dropped"
            (and (eq? 'error (assq-ref reply 'status)) (string-contains (out reply) "follow wxz forbidden")
                 (null? (follows)))))
        (test-equal "the dropped binding no longer errors" 'ok
          (assq-ref (anonymous "(saved-set! 'wx '((name t) (a 9)))") 'status))
        (evaluate "(begin (saved-set! 'bad '((name t) (a 1))) (stage-follow! 'wxb 'table 'bad))")
        (let ((reply (anonymous "(saved-set! 'bad 42)")))
          (test-assert "data invalid for the kind reports and keeps the zone"
            (and (eq? 'error (assq-ref reply 'status)) (string-contains (out reply) "follow wxb invalid-data")
                 (equal? '(#("a" 1)) (vector->list (assoc-ref (assoc-ref (zone-of (snapshot) "wxb") "data") "rows")))))))
      ;; Selection follows the row key across a republish; json-string->scm yields members reversed, so row undoes that.
      (let* ((sel (lambda () (zone-of (snapshot) "sel")))
             (outputs (lambda () (assoc-ref (sel) "outputs")))
             (row (lambda () (reverse (assoc-ref (outputs) "row")))))
        (evaluate "(stage-publish! 'sel 'table '((name cpu) (a 1) (b 2) (c 3)))")
        (evaluate "(stage-emit! 'sel 'selection 1)")
        (evaluate "(stage-publish! 'sel 'table '((name cpu) (c 3) (a 1) (b 9)))")
        (test-equal "a reordered republish moves the selection with its key and refreshes the row"
          '(2 (("name" . "b") ("cpu" . 9)))
          (list (assoc-ref (outputs) "selection") (row)))
        (test-equal "patching rows keeps the selection on its key" 'ok
          (assq-ref (evaluate "(stage-patch-rows! 'sel #:upserts '((b 4)) #:deletes '(c))") 'status))
        (test-equal "the patched row and index are current" '(1 (("name" . "b") ("cpu" . 4)))
          (list (assoc-ref (outputs) "selection") (row)))
        (evaluate "(stage-publish! 'sel 'table '((name cpu) (a 1)))")
        (test-equal "a republish without the selected key clears selection and row" '(#f #f)
          (list (assoc "selection" (outputs)) (assoc "row" (outputs))))))
    )
  stop!)
(system* "rm" "-rf" directory)
(test-end "stage-isolated")
(exit (if (zero? (test-runner-fail-count runner)) 0 1))
