(use-modules (rnrs bytevectors) (weft console) (weft conversation) (weft daemon) (weft transport) (ice-9 rdelim) (ice-9 ftw)
             (json) (ice-9 threads) (srfi srfi-1) (srfi srfi-64))

(test-begin "console")
(define root (dirname (dirname (canonicalize-path (current-filename)))))
(define directory (mkdtemp "/tmp/weft-console-XXXXXX"))

;; Fake host domain: stage-expect checks the generation inside the dispatch, as the host does.
(define (make-domain)
  (let ((generation "g1") (revision 1) (epoch 0) (driver #f) (log '()) (stale 0))
    (define (snapshot)
      `(("ok" . #t) ("revision" . ,revision)
        ("value" . (("protocol" . "weft-stage/1") ("generation" . ,generation) ("revision" . ,revision)
                    ("zones" . #()) ("layout" . #()) ("routes" . #())
                    ("control" . (("locked" . #f) ("driver" . ,(or driver 'null)) ("epoch" . ,epoch)))))))
    (define (ok value) `(("ok" . #t) ("value" . ,value) ("revision" . ,revision)))
    (define (run op args)
      (set! log (cons (cons op args) log))
      (cond
        ((equal? op "snapshot") (snapshot))
        ((equal? op "take-control") (set! epoch (+ epoch 1)) (set! driver "owner") (ok epoch))
        ((equal? op "release") (set! driver #f) (ok #t))
        ((equal? op "lock") (set! driver #f) (ok #t))
        ((equal? op "input") (set! revision (+ revision 1)) (ok #t))
        ((equal? op "layout") `(("ok" . #f) ("code" . "stale-epoch") ("message" . "lease fenced")))
        ((equal? op "join")
         (if (equal? (car args) "bad")
             `(("ok" . #f) ("code" . "unverified") ("message" . "no such session"))
             (ok #t)))
        (else (ok #t))))
    (define (call op args connection)
      (cond ((equal? op "stage-expect")
             (if (equal? (car args) generation)
                 (run (cadr args) (cddr args))
                 (begin (set! stale (+ stale 1))
                        `(("ok" . #f) ("code" . "stale-generation") ("message" . "stage restarted")))))
            (else (run op args))))
    (lambda (what)
      (case what
        ((call) call) ((log) (reverse log)) ((driver) driver) ((stale) stale)
        ((bump) (set! generation "g2") (set! revision (+ revision 1)) (set! driver #f))
        ((count) (lambda (name) (length (filter (lambda (entry) (equal? name (car entry))) log))))))))

(define (session input-lines domain)
  (let* ((input (open-input-string (string-append (string-join input-lines "\n") "\n")))
         (output (open-output-string)))
    (serve-stage-bridge #:call (domain 'call) #:input input #:output output
                        #:sessions (lambda () '((("id" . "claude:1")))))
    (map json-string->scm
         (filter (lambda (line) (not (string-null? line)))
                 (string-split (get-output-string output) #\newline)))))

(define (frame id method . params)
  (scm->json-string `(("id" . ,id) ("method" . ,method) ("params" . ,params))))
(define (ok? reply) (assoc-ref reply "ok"))
(define (code reply) (assoc-ref (assoc-ref reply "error") "code"))

(define act-args '(("generation" . "g1") ("zone" . "a") ("revision" . 1) ("port" . "submit") ("value" . "x")))
(define (act . override) (apply frame 9 "act" (append override (filter (lambda (e) (not (assoc (car e) override))) act-args))))

(let* ((domain (make-domain))
       (replies (session (list (frame 1 "hello")
                               (act)
                               (frame 3 "snapshot")
                               (act)
                               (frame 6 "route" '("generation" . "g1") '("op" . "bogus"))
                               (frame 5 "layout" '("epoch" . 0) '("generation" . "g1")
                                      (cons "layout" (vector '(("zone" . "a") ("x" . 0) ("y" . 0) ("width" . 1) ("height" . 1))))))
                         domain)))
  (test-equal "hello names the protocol and owner channel"
    '("weft-stage/1" "owner") (let ((r (assoc-ref (car replies) "result")))
                                (list (assoc-ref r "protocol") (assoc-ref r "channel"))))
  (test-equal "mutation before a snapshot is refused" "baseline-required" (code (cadr replies)))
  (test-assert "snapshot yields the stage" (assoc-ref (assoc-ref (caddr replies) "result") "generation"))
  (test-assert "mutation after snapshot succeeds" (ok? (cadddr replies)))
  (test-equal "domain refusal code returns to the viewer" "stale-epoch" (code (list-ref replies 5)))
  (test-equal "bad args are refused locally" "bad-args" (code (list-ref replies 4)))
  (test-equal "act became a positional input op" '("input" "g1" "a" 1 "submit" "x")
    (find (lambda (entry) (equal? "input" (car entry))) (domain 'log)))
  (test-equal "refused mutation never reached the domain" 1 ((domain 'count) "input")))

(let* ((domain (make-domain))
       (replies (session (list (frame 1 "snapshot") (act '("generation" . "g0")) (act)) domain)))
  (test-equal "stale generation refused before the domain" "stale-generation" (code (cadr replies)))
  (test-equal "stale error clears the baseline; the retry is not replayed" "baseline-required"
    (code (caddr replies)))
  (test-equal "no action reached the domain" 0 ((domain 'count) "input")))

;; The REPL merges its own evaluations with the workspace log, which wins once it shows a tag.
(let* ((logged '()) (revision 0)
       (evaluators
         `((run . ,(lambda (scope code tag connection)
                     (when (equal? scope "workspace")
                       (set! revision (+ revision 1))
                       (set! logged (append logged (list `(("at" . 1) ("who" . "owner") ("code" . ,code) ("tag" . ,tag) ("status" . "ok"))))))
                     '((status . ok) (value . "3") (output . ""))))
           (log . ,(lambda (since connection)
                     `(("revision" . ,revision) ("entries" . ,(list->vector logged)))))))
       (in (pipe)) (out (pipe))
       (ask (lambda (request)
              (display request (cdr in)) (newline (cdr in)) (force-output (cdr in))
              (json-string->scm (read-line (car out))))))
  (call-with-new-thread
    (lambda () (serve-stage-bridge #:call ((make-domain) 'call) #:input (car in) #:output (cdr out) #:evaluators evaluators)))
  (test-equal "an unknown scope is refused" "bad-args"
    (code (ask (frame 1 "evaluate" '("code" . "1") '("scope" . "root")))))
  (for-each (lambda (scope) (ask (frame 2 "evaluate" '("code" . "(+ 1 2)") (cons "scope" scope)))) '("workspace" "trusted"))
  (let wait ((left 200))
    (let ((entries (vector->list (assoc-ref (assoc-ref (ask (frame 3 "evaluations")) "result") "entries"))))
      (if (and (positive? left) (not (every (lambda (e) (equal? "ok" (assoc-ref e "status"))) entries)))
          (begin (usleep 10000) (wait (- left 1)))
          (test-equal "each evaluation is listed once" '("trusted" "workspace")
            (sort (map (lambda (e) (assoc-ref e "scope")) entries) string<?)))))
  (close-port (cdr in)))

(let* ((domain (make-domain))
       (replies (session (list (frame 1 "snapshot")
                               (frame 2 "control" '("generation" . "g1") '("op" . "take"))
                               (act '("owner" . "me"))
                               (act '("token" . "x"))
                               (frame 5 "evaluate")
                               "{not json"
                               "[1]")
                         domain)))
  (test-assert "owner takes control" (ok? (cadr replies)))
  (test-equal "forged owner field denied" "forged-authority" (code (caddr replies)))
  (test-equal "forged token field denied" "forged-authority" (code (cadddr replies)))
  (test-equal "arbitrary methods are not exposed" "unknown-method" (code (list-ref replies 4)))
  (test-equal "bad JSON is a reply, not a crash" "bad-request" (code (list-ref replies 5)))
  (test-equal "nothing forged reached the domain" 0 ((domain 'count) "input")))

;; Host restarts after the snapshot: the host refuses every mutation atomically.
(for-each
  (lambda (case)
    (let* ((domain (make-domain)) (inner (domain 'call)) (snapshots 0)
           (call (lambda (op args connection)
                   (let ((reply (inner op args connection)))
                     (when (equal? op "snapshot")
                       (set! snapshots (+ snapshots 1))
                       (when (= snapshots 1) (domain 'bump)))
                     reply)))
           (output (open-output-string)))
      (serve-stage-bridge #:call call #:output output
        #:input (open-input-string (string-append (frame 1 "snapshot") "\n" (car (cdr case)) "\n")))
      (let ((replies (map json-string->scm (string-split (string-trim-right (get-output-string output)) #\newline))))
        (test-equal (string-append "restart between snapshot and " (car case) " is refused by the host")
          "stale-generation" (code (cadr replies)))
        (test-equal (string-append "restarted host applied no " (car case)) 0 ((domain 'count) (caddr case))))))
  (list (list "control" (frame 2 "control" '("generation" . "g1") '("op" . "take")) "take-control")
        (list "answer" (frame 2 "answer" '("generation" . "g1") '("id" . "q") '("answer" . "yes")) "answer")
        (list "layout" (frame 2 "layout" '("generation" . "g1") '("epoch" . 0) (cons "layout" #())) "layout")
        (list "route" (frame 2 "route" '("generation" . "g1") '("op" . "remove") '("epoch" . 0) '("route" . "r")) "disconnect")
        (list "input" (frame 2 "act" '("generation" . "g1") '("zone" . "a") '("revision" . 1) '("port" . "p") '("value" . 1)) "input")))

;; Owner takeover does not outlive its bridge; a deliberate lock does.
(let ((domain (make-domain)))
  (session (list (frame 1 "snapshot") (frame 2 "control" '("generation" . "g1") '("op" . "take"))) domain)
  (test-equal "bridge EOF released the owner takeover" 1 ((domain 'count) "release")))
(let ((domain (make-domain)))
  (session (list (frame 1 "snapshot") (frame 2 "control" '("generation" . "g1") '("op" . "take"))
                 (frame 3 "control" '("generation" . "g1") '("op" . "lock"))) domain)
  (test-equal "lock does not end the owner lease, so EOF still releases it" 1 ((domain 'count) "release"))
  (test-equal "EOF sends no unlock" 0 ((domain 'count) "unlock")))

;; Missing provenance is reported, not skipped; the bridge never joins participants itself.
(let* ((domain (make-domain)) (output (open-output-string))
       (inner (domain 'call))
       (call (lambda (op args connection)
               (let ((reply (inner op args connection)))
                 (if (equal? op "snapshot")
                     (let* ((value (assoc-ref reply "value")))
                       `(("ok" . #t) ("revision" . 1)
                         ("value" . ,(acons "participants"
                                            (vector '(("id" . "owner") ("kind" . "owner") ("verified" . #t))
                                                    '(("id" . "agent:sandbox") ("kind" . "agent") ("verified" . #f))
                                                    '(("id" . "claude:ok") ("kind" . "agent") ("verified" . #t)))
                                            (alist-delete "participants" value)))))
                     reply)))))
  (serve-stage-bridge #:call call #:output output
    #:input (open-input-string (string-append (frame 1 "hello") "\n" (frame 2 "snapshot") "\n")))
  (let* ((replies (map json-string->scm (string-split (string-trim-right (get-output-string output)) #\newline)))
         (provenance (assoc-ref (assoc-ref (cadr replies) "result") "provenance")))
    (test-equal "only the unverified agent is listed" '("agent:sandbox")
      (map (lambda (p) (assoc-ref p "id")) (vector->list (assoc-ref provenance "unverified"))))
    (test-equal "broker is reachable" "ok" (assoc-ref provenance "broker"))
    (test-equal "the bridge never joins participants (re-join would revoke leases)" 0 ((domain 'count) "join"))))
(let* ((domain (make-domain)) (output (open-output-string)))
  (serve-stage-bridge #:call (domain 'call) #:output output
    #:sessions (lambda () (error "broker down"))
    #:input (open-input-string (string-append (frame 1 "hello") "\n" (frame 2 "snapshot") "\n")))
  (test-equal "an unreachable broker is visible" "unavailable"
    (assoc-ref (assoc-ref (assoc-ref (cadr (map json-string->scm (string-split (string-trim-right (get-output-string output)) #\newline))) "result") "provenance") "broker")))

;; decide fences on the workspace generation; render reports carry the bridge's viewer id and a validated PNG.
(define png "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNkYPhfDwAChwGA60e6kgAAAABJRU5ErkJggg==")
(let* ((domain (make-domain)) (inner (domain 'call)) (seen '())
       (call (lambda (op args connection)
               (set! seen (cons (list op args connection) seen))
               (if (equal? op "snapshot")
                   `(("ok" . #t) ("revision" . 1)
                     ("value" . (("generation" . "g1") ("workspace" . "w1") ("revision" . 1))))
                   (inner op args connection))))
       (output (open-output-string)))
  (define (report . inspection)
    (frame 4 "renderer-report" '("generation" . "g1") '("zone" . "a") '("revision" . 1) '("state" . "presented") '("status" . "ok")
           '("summary" . "drawn") '("errors" . #()) (cons "inspection" (apply list inspection))))
  (serve-stage-bridge #:call call #:output output
    #:input (open-input-string
              (string-append
                (frame 1 "snapshot") "\n"
                (frame 2 "decide" '("generation" . "w0") '("id" . 1) '("expected" . "(notify \"x\")") '("decision" . "approve")) "\n"
                (frame 3 "decide" '("generation" . "w1") '("id" . 1) '("expected" . "(notify \"x\")") '("decision" . "approve")) "\n"
                (report `("mime" . "image/png") `("base64" . ,png) '("width" . 1) '("height" . 1)) "\n"
                (report `("mime" . "image/png") `("base64" . "not a png") '("width" . 1) '("height" . 1)) "\n"
                (report `("mime" . "image/png") `("base64" . ,png) '("width" . 1) '("height" . 1) '("path" . "/etc/passwd")) "\n"
                (report `("mime" . "image/jpeg") `("base64" . ,png) '("width" . 1) '("height" . 1)) "\n")))
  (let ((replies (map json-string->scm (string-split (string-trim-right (get-output-string output)) #\newline))))
    (test-equal "decide with a stale workspace generation is refused" "stale-generation" (code (cadr replies)))
    (test-equal "the retry after a stale error needs a new baseline" "baseline-required" (code (caddr replies)))
    (test-equal "report after the stale error also needs a baseline" "baseline-required" (code (cadddr replies))))
  (let* ((output (open-output-string)))
    (serve-stage-bridge #:call call #:output output
      #:input (open-input-string
                (string-append
                  (frame 1 "snapshot") "\n"
                  (frame 3 "decide" '("generation" . "w1") '("id" . 1) '("expected" . "(notify \"x\")") '("decision" . "approve")) "\n"
                  (report `("mime" . "image/png") `("base64" . ,png) '("width" . 1) '("height" . 1)) "\n"
                  (report `("mime" . "image/png") `("base64" . "not a png") '("width" . 1) '("height" . 1)) "\n"
                  (report `("mime" . "image/png") `("base64" . ,png) '("width" . 1) '("height" . 1) '("path" . "/etc/passwd")) "\n"
                  (report `("mime" . "image/jpeg") `("base64" . ,png) '("width" . 1) '("height" . 1)) "\n")))
    (let ((replies (map json-string->scm (string-split (string-trim-right (get-output-string output)) #\newline))))
      (test-assert "decide with the workspace generation reaches the host" (ok? (cadr replies)))
      (test-assert "a PNG inspection is accepted" (ok? (caddr replies)))
      (test-equal "non-PNG bytes are refused" "bad-args" (code (cadddr replies)))
      (test-equal "a path field is refused" "bad-args" (code (list-ref replies 4)))
      (test-equal "a non-PNG mime is refused" "bad-args" (code (list-ref replies 5)))
      (let ((entry (find (lambda (e) (equal? "stage-expect" (car e))) (reverse seen))))
        (test-assert "report-render got the bridge connection id as viewer and the artifact"
          (let ((args (find (lambda (e) (and (equal? "stage-expect" (car e)) (equal? "render-report" (car (cdr (car (cdr e)))))))
                            (reverse seen))))
            (and args
                 (let ((operation (cdr (car (cdr args)))))
                   (and (equal? "render-report" (car operation))
                        (string-prefix? "conn-" (list-ref operation 1))
                        (equal? '("hearth-overlay") (list (assoc-ref (list-ref operation 8) "source")))
                        (equal? png (assoc-ref (list-ref operation 8) "png")))))))))))

;; Reconnect: a second connection starts without baseline.
(let* ((domain (make-domain)))
  (session (list (frame 1 "snapshot")) domain)
  (let ((replies (session (list (act) (frame 2 "snapshot")) domain)))
    (test-equal "fresh connection needs a baseline" "baseline-required" (code (car replies)))
    (test-assert "reconnect snapshot recovers state" (ok? (cadr replies)))))

;; wait: bounded, polls short snapshots, wakes on change.
(let* ((domain (make-domain)) (naps 0) (now 0) (calls 0)
       (inner (domain 'call))
       (call (lambda (op args connection)
               (when (equal? op "snapshot") (set! calls (+ calls 1)))
               (when (= calls 4) (domain 'bump))
               (inner op args connection)))
       (output (open-output-string)))
  (serve-stage-bridge #:call call #:clock (lambda () now) #:pause (lambda () (set! now (+ now 0.1)))
                      #:input (open-input-string
                                (string-append (frame 1 "wait" '("generation" . "g1") '("revision" . 1) '("seconds" . 100)) "\n"
                                               (frame 2 "wait" '("generation" . "g2") '("revision" . 99) '("seconds" . 0)) "\n"))
                      #:output output)
  (let ((replies (map json-string->scm (string-split (string-trim-right (get-output-string output)) #\newline))))
    (test-equal "wait wakes on a moved revision" "g2"
      (assoc-ref (assoc-ref (car replies) "result") "generation"))
    (test-equal "wait polls are short snapshots, never one long call" #t (< 3 calls 8))
    (test-assert "wait with a moved baseline returns immediately" (ok? (cadr replies)))))

(let* ((now 0) (output (open-output-string)) (inner (make-domain)))
  (serve-stage-bridge #:call (inner 'call) #:clock (lambda () now) #:pause (lambda () (set! now (+ now 1)))
                      #:input (open-input-string (string-append (frame 1 "wait" '("generation" . "g1") '("revision" . 1) '("seconds" . 100)) "\n"))
                      #:output output)
  (test-equal "wait is capped at six seconds" #t (<= now 7)))

(define (utf8-size text) (bytevector-length (string->utf8 text)))
(define (replies-of output)
  (map json-string->scm (string-split (string-trim-right (get-output-string output)) #\newline)))

(let* ((huge (make-string (+ max-stage-frame 10) #\a))
       (multibyte (make-string 600000 #\é))
       (output (open-output-string))
       (domain (make-domain)))
  (serve-stage-bridge #:call (domain 'call) #:output output
    #:input (open-input-string
              (string-append (string-append "{\"id\":1,\"method\":\"" huge "\"}") "\n"
                             (string-append "{\"id\":2,\"method\":\"" multibyte "\"}") "\n"
                             (frame 3 "snapshot") "\n")))
  (let ((replies (replies-of output)))
    (test-equal "oversized ASCII frame refused" "frame-too-large" (code (car replies)))
    (test-assert "600000 two-byte characters exceed the byte limit though under it in characters"
      (< 600000 max-stage-frame (utf8-size multibyte)))
    (test-equal "oversized multibyte frame refused" "frame-too-large" (code (cadr replies)))
    (test-assert "the bridge recovers and answers the next request" (ok? (caddr replies)))
    (test-equal "no extra replies for the drained frames" 3 (length replies))))

(let* ((big-id (make-string 300000 #\i))
       (calls 0) (domain (make-domain)) (inner (domain 'call))
       (call (lambda (op args connection)
               (if (and (equal? op "snapshot") (= 0 calls))
                   (begin (set! calls 1)
                          `(("ok" . #t) ("revision" . 1)
                            ("value" . (("generation" . "g1") ("zones" . #((("id" . "z") ("data" . ,(make-string 600000 #\é)))))))))
                   (inner op args connection))))
       (output (open-output-string)))
  (serve-stage-bridge #:call call #:output output
    #:input (open-input-string
              (string-append (scm->json-string `(("id" . ,big-id) ("method" . "snapshot"))) "\n"
                             (scm->json-string '(("id" . 2) ("method" . "snapshot"))) "\n"
                             (frame 3 "snapshot") "\n")))
  (let* ((text (get-output-string output))
         (lines (string-split (string-trim-right text) #\newline))
         (replies (map json-string->scm lines)))
    (test-assert "every reply frame is within the byte limit" (every (lambda (l) (< (utf8-size l) max-stage-frame)) lines))
    (test-equal "an oversized domain reply becomes a small error" "frame-too-large" (code (car replies)))
    (test-assert "the error is small" (< (utf8-size (car lines)) 512))
    (test-equal "an oversized caller id is not echoed" 'null (assoc-ref (car replies) "id"))
    (test-assert "the next request is served normally" (ok? (cadr replies)))
    (test-assert "no truncated JSON: every line parses" (= 3 (length replies)))))

;; Owner channel: token file holder only, through the real daemon transport.
(define token-file (string-append directory "/owner-token"))
(call-with-output-file token-file (lambda (port) (display (make-string 64 #\a) port) (newline port)))
(chmod token-file #o600)
(define socket (string-append directory "/isolated.sock"))
(use-modules (weft state))
(define (host-evaluate code seconds . participant)
  (if (not (string-prefix? "WEFT-OWNER " code))
      '((generation . "g1") (status . ok) (value . "#t") (output . "") (truncated . #f))
      (let* ((request (json-string->scm (substring code 11)))
             (token (assoc-ref request "token")))
        (catch #t
          (lambda ()
            (unless (equal? token (make-string 64 #\a)) (error "Owner authentication failed"))
            (let ((arguments (decode-data (assoc-ref request "arguments")))
                  (operation (assoc-ref request "operation")))
              (define (json value) `((generation . "g1") (status . ok) (value . ,(scm->json-string value))))
              (cond ((equal? operation "stage-snapshot")
                     (json '(("generation" . "g1") ("revision" . 5) ("echo" . "snapshot"))))
                    ((equal? operation "stage-expect")
                     (unless (equal? (car arguments) "g1") (error "stage-failure"))
                     (if (eq? (cadr arguments) 'layout)
                         (error "stale-epoch: lease fenced")
                         (json '(("ok" . #f) ("code" . "locked") ("message" . "held")))))
                    (else (error "wrong operation")))))
          (lambda args `((generation . "g1") (status . error) (value . ,(object->string args))))))))

(define child #f)
(force-output)
(set! child (primitive-fork))
(when (zero? child)
  (catch #t
    (lambda () (serve-workspace socket #:evaluator host-evaluate) (primitive-exit 0))
    (lambda args (write args (current-error-port)) (primitive-exit 1))))
(let loop ((remaining 250))
  (unless (and (file-exists? socket)
               (catch #t (lambda () (remote-evaluate socket "#t") #t) (lambda _ #f)))
    (when (zero? remaining) (error "Host did not start"))
    (usleep 20000) (loop (- remaining 1))))

(dynamic-wind
  (lambda () #t)
  (lambda ()
    (let ((call (owner-stage-call socket token-file)))
      (let ((result (call "snapshot" '() "conn-1")))
        (test-equal "owner channel returns the domain dispatch result" "snapshot"
          (assoc-ref (assoc-ref result "value") "echo")))
      (test-equal "thrown domain error code survives the channel" "stale-epoch"
        (catch 'stage-failure (lambda () (call "stage-expect" '("g1" "layout" 0 ()) "conn-1")) (lambda (key code message) code)))
      (test-equal "an atomic generation check can refuse at the host boundary" "locked"
        (assoc-ref (call "stage-expect" '("g1" "input" "g1" "a" 1 "p" 1) "conn-1") "code")))
    (let ((bad (string-append directory "/bad-token")))
      (call-with-output-file bad (lambda (port) (display (make-string 64 #\b) port) (newline port)))
      (chmod bad #o600)
      (test-equal "a caller without the owner token is denied" "domain-error"
        (catch 'stage-failure
          (lambda () ((owner-stage-call socket bad) "snapshot" '() "conn-2"))
          (lambda (key code message) code))))

    ;; Remote viewer: fixed-argv ssh stand-in running the bridge on "the host".
    (let* ((ssh (string-append directory "/ssh"))
           (argv (string-append directory "/argv"))
           (script (string-append directory "/host-bridge.scm")))
      (call-with-output-file script
        (lambda (port)
          (write `(begin
                    (use-modules (weft console) (weft daemon))
                    (serve-stage-bridge
                      #:call (owner-stage-call ,socket ,token-file)))
                 port)))
      (call-with-output-file ssh
        (lambda (port)
          (format port "#!/bin/sh\nprintf '%s\\n' \"$@\" > ~a\nexec guile --no-auto-compile -L ~a/modules ~a\n"
                  argv root script)))
      (chmod ssh #o700)
      (let ((viewer (transport-open (list "stage-ssh" "owner@redfish" ssh))))
        (transport-write viewer '(("id" . 1) ("method" . "hello")))
        (let ((hello (transport-read viewer)))
          (test-equal "remote hello over ssh" "weft-stage/1"
            (assoc-ref (assoc-ref hello "result") "protocol")))
        (transport-write viewer '(("id" . 2) ("method" . "snapshot") ("params" . (("since" . 1)))))
        (let ((snapshot (transport-read viewer)))
          (test-assert "remote snapshot reaches the host owner channel"
            (equal? "snapshot" (assoc-ref (assoc-ref snapshot "result") "echo"))))
        (transport-write viewer '(("id" . 3) ("method" . "layout")
                                  ("params" . (("generation" . "g1") ("epoch" . 0) ("layout" . #())))))
        (test-equal "host domain failure returns to the viewer" "stale-epoch"
          (code (transport-read viewer)))
        (transport-close viewer)
        (let ((args (call-with-input-file argv (lambda (port) (let loop ((l (read-line port)) (a '()))
                                                                (if (eof-object? l) (reverse a) (loop (read-line port) (cons l a))))))))
          (test-equal "fixed ssh argv ends with host and stage-bridge command"
            '("--" "owner@redfish")
            (list-head (list-tail args (- (length args) 3)) 2))
          (test-assert "remote command is the stage bridge"
            (string-contains (last args) "weft\" stage-bridge"))))))
  (lambda ()
    (kill child SIGTERM) (waitpid child)
    (ftw directory (lambda (name stat flag) (unless (eq? flag 'directory) (false-if-exception (delete-file name))) #t))
    (false-if-exception (rmdir directory))))

(use-modules (ice-9 threads))

;; A fake host with the core's connection-scoped owner lease, so the bridge's
;; epoch bookkeeping is checked against the contract without a sandbox.
(define (make-lease-host)
  (let ((generation "g1") (revision 1) (epoch 0) (driver #f) (holder #f) (locked #f)
        (mutex (make-mutex)) (log '()))
    (define (ok value) `(("ok" . #t) ("value" . ,value) ("revision" . ,revision) ("epoch" . ,epoch)))
    (define (refuse code) `(("ok" . #f) ("code" . ,code) ("message" . ,code)))
    (define (owner-lease! connection)
      (set! driver "owner") (set! holder connection) (set! epoch (+ epoch 1)))
    (define (drive connection observed)
      (cond ((not (equal? observed epoch)) (refuse "stale-epoch"))
            ((and (equal? driver "owner") (not (equal? holder connection))) (refuse "driver-held"))
            (else (unless (and (equal? driver "owner") (equal? holder connection)) (owner-lease! connection))
                  (set! revision (+ revision 1))
                  (ok #t))))
    (define (run op args connection)
      (set! log (cons (list op args connection) log))
      (cond
        ((equal? op "snapshot")
         `(("ok" . #t) ("revision" . ,revision)
           ("value" . (("generation" . ,generation) ("revision" . ,revision) ("workspace" . "w1")
                       ("control" . (("locked" . ,locked) ("driver" . ,(or driver 'null))
                                     ("epoch" . ,epoch) ("connection" . ,(or holder 'null))))))))
        ((equal? op "take-control") (owner-lease! connection) (ok epoch))
        ((equal? op "release")
         (cond ((not (and (equal? driver "owner") (equal? holder connection))) (refuse "not-driver"))
               ((not (equal? (car args) epoch)) (refuse "stale-epoch"))
               (else (set! driver #f) (set! holder #f) (set! epoch (+ epoch 1)) (ok #t))))
        ((member op '("layout" "connect" "disconnect")) (drive connection (car args)))
        ((equal? op "lock")
         (set! locked #t)
         (when (and driver (not (equal? driver "owner"))) (set! driver #f) (set! epoch (+ epoch 1)))
         (ok #t))
        ((equal? op "input") (set! revision (+ revision 1)) (ok #t))
        (else (ok #t))))
    (lambda (what . rest)
      (with-mutex mutex
        (case what
          ((call) (lambda (op args connection)
                    (with-mutex mutex
                      (if (equal? op "stage-expect")
                          (if (equal? (car args) generation)
                              (run (cadr args) (cddr args) connection)
                              (refuse "stale-generation"))
                          (run op args connection)))))
          ((agent!) (set! driver "agent:x") (set! holder #f) (set! epoch (+ epoch 1)))
          ((control) (list driver holder epoch))
          ((releases) (filter (lambda (e) (equal? "release" (car e))) (reverse log))))))))

(define (open-bridge host)
  "A live bridge on pipes: (send FRAME) -> reply, (close) -> EOF and join."
  (let* ((to (pipe)) (from (pipe))
         (thread (call-with-new-thread
                   (lambda ()
                     (serve-stage-bridge #:call (host 'call) #:input (car to) #:output (cdr from))
                     (close-port (cdr from))))))
    (lambda (what . rest)
      (case what
        ((send) (display (car rest) (cdr to)) (newline (cdr to)) (force-output (cdr to))
                (json-string->scm (read-line (car from))))
        ((close) (close-port (cdr to)) (join-thread thread))))))

(define (gen . params) (cons '("generation" . "g1") params))
(define (take bridge) (bridge 'send (apply frame 2 "control" (gen '("op" . "take")))))
(define (layout bridge epoch) (bridge 'send (apply frame 3 "layout" (gen `("epoch" . ,epoch) (cons "layout" #())))))
(define (bridge-snapshot bridge) (bridge 'send (frame 1 "snapshot")))
(define (result-epoch reply) (assoc-ref (assoc-ref reply "result") "epoch"))
(define (hello bridge)
  (let ((reply (bridge 'send (frame 0 "hello"))))
    (bridge 'send (frame 1 "snapshot"))
    (assoc-ref (assoc-ref reply "result") "connection")))

(let* ((host (make-lease-host)) (a (open-bridge host)) (b (open-bridge host))
       (a-id (hello a)) (b-id (hello b)))
  (test-assert "two bridges get distinct connections" (not (equal? a-id b-id)))
  (let ((ea (result-epoch (take a))))
    (test-equal "take forwards the host epoch" 1 ea)
    (test-equal "A drives" (list "owner" a-id 1) (host 'control))
    (test-equal "B's gesture cannot take A's lease implicitly" "driver-held" (code (layout b 1)))
    (bridge-snapshot b)
    (let ((eb (result-epoch (take b))))
      (test-equal "B's explicit Take preempts A" (list "owner" b-id eb) (host 'control))
      (test-equal "A's old epoch is stale" "stale-epoch" (code (layout a ea)))
      (a 'close)
      (test-equal "closing A never releases B" (list "owner" b-id eb) (host 'control))
      (test-equal "A's exit release carried A's connection and epoch" (list (list ea) a-id)
        (let ((r (car (host 'releases)))) (list (cadr r) (caddr r))))
      (b 'close)
      (test-equal "closing B releases its own lease" (list #f #f (+ eb 1)) (host 'control)))))


(let* ((host (make-lease-host)) (a1 (open-bridge host)) (a2 (open-bridge host)))
  (hello a1) (hello a2)
  (take a1)
  (let ((e2 (result-epoch (take a2))))
    (a1 'close)
    (test-equal "a stale connection's disconnect never releases the newer lease of the same device"
      (list "owner" e2) (list (car (host 'control)) (caddr (host 'control))))
    (a2 'close)))

(let* ((host (make-lease-host)) (a (open-bridge host)))
  (hello a)
  (host 'agent!)
  (let* ((observed (caddr (host 'control))) (reply (layout a observed)))
    (test-assert "a current-epoch gesture preempts an agent" (ok? reply))
    (test-equal "the implicit takeover's epoch is forwarded" (+ observed 1) (result-epoch reply))
    (test-equal "a gesture with the pre-takeover epoch is stale" "stale-epoch" (code (layout a observed)))
    (a 'close)
    (test-equal "EOF releases the implicitly taken lease using the forwarded epoch, despite the stale reply"
      (list (list (+ observed 1))) (map cadr (host 'releases)))
    (test-equal "the implicit lease is gone" #f (car (host 'control)))))

(let* ((host (make-lease-host)) (a (open-bridge host)))
  (hello a)
  (a 'send (act))
  (a 'send (frame 4 "answer" '("generation" . "g1") '("id" . "q") '("answer" . "yes")))
  (test-equal "input and answers do not drive" '(#f #f 0) (host 'control))
  (test-equal "release without an epoch is refused" "bad-args"
    (code (a 'send (frame 5 "control" '("generation" . "g1") '("op" . "release")))))
  (let ((e (result-epoch (take a))))
    (test-assert "explicit release with the held epoch succeeds"
      (ok? (a 'send (frame 6 "control" '("generation" . "g1") '("op" . "release") `("epoch" . ,e))))))
  (a 'close)
  (test-equal "nothing held, so EOF sends no second release" 1 (length (host 'releases))))

(let* ((hash (make-string 64 #\a)) (other (make-string 64 #\b)) (seen '())
       (call (lambda (op args connection)
               (set! seen (cons (cons op args) seen))
               (if (equal? op "image")
                   (let ((zone (cadr args)) (sha (caddr args)))
                     (cond ((not (equal? (car args) "g1")) `(("ok" . #f) ("code" . "stale-generation") ("message" . "restarted")))
                           ((equal? zone "missing") `(("ok" . #f) ("code" . "unknown-zone") ("message" . "no zone")))
                           ((equal? zone "text") `(("ok" . #f) ("code" . "not-image") ("message" . "not an image")))
                           ((equal? zone "liar") `(("ok" . #t) ("value" . (("zone" . "elsewhere") ("revision" . 1) ("sha256" . ,sha)
                                                                             ("mime" . "image/png") ("base64" . ,png)))))
                           ((not (equal? sha hash)) `(("ok" . #f) ("code" . "stale-image") ("message" . "image changed")))
                           (else `(("ok" . #t) ("value" . (("zone" . ,zone) ("revision" . 3) ("sha256" . ,sha)
                                                            ("mime" . "image/png") ("base64" . ,png))) ("revision" . 7) ("epoch" . 2)))))
                   `(("ok" . #t) ("revision" . 1) ("value" . (("generation" . "g1") ("revision" . 1)))))))
       (image (lambda (id . params) (apply frame id "image" params)))
       (output (open-output-string)))
  (serve-stage-bridge #:call call #:output output
    #:input (open-input-string
              (string-join
                (list (frame 1 "hello")
                      (image 2 '("generation" . "g1") '("zone" . "pic") `("sha256" . ,hash))
                      (image 3 '("generation" . "g1") '("zone" . "pic") `("sha256" . ,other))
                      (image 4 '("generation" . "g1") '("zone" . "missing") `("sha256" . ,hash))
                      (image 5 '("generation" . "g1") '("zone" . "text") `("sha256" . ,hash))
                      (image 6 '("generation" . "g1") '("zone" . "liar") `("sha256" . ,hash))
                      (image 7 '("generation" . "g0") '("zone" . "pic") `("sha256" . ,hash))
                      (image 8 '("generation" . "g1") '("zone" . "pic") `("sha256" . ,(string-upcase hash)))
                      (image 9 '("generation" . "g1") '("zone" . "pic") '("sha256" . "abc"))
                      (image 10 '("generation" . "g1") `("sha256" . ,hash))
                      (image 11 '("generation" . "g1") '("zone" . 5) `("sha256" . ,hash))
                      (image 12 '("generation" . "g1") '("zone" . "pic") `("sha256" . ,(string-append (make-string 63 #\a) "\u0663")))
                      (image 13 '("generation" . "g1") '("zone" . "pic") `("sha256" . ,(string-append (make-string 63 #\a) "\uff11"))))
                "\n" 'suffix)))
  (let* ((replies (map json-string->scm (string-split (string-trim-right (get-output-string output)) #\newline)))
         (reply (lambda (n) (list-ref replies (- n 1))))
         (images (filter (lambda (e) (equal? "image" (car e))) (reverse seen))))
    (test-assert "hello advertises image"
      (member "image" (vector->list (assoc-ref (assoc-ref (reply 1) "result") "methods"))))
    (test-equal "image result is the direct payload"
      `(("base64" . ,png) ("mime" . "image/png") ("revision" . 3) ("sha256" . ,hash) ("zone" . "pic"))
      (sort (assoc-ref (reply 2) "result") (lambda (a b) (string<? (car a) (car b)))))
    (test-equal "image needs no snapshot baseline" #t (ok? (reply 2)))
    (test-equal "a changed hash is stale-image" "stale-image" (code (reply 3)))
    (test-equal "unknown zone" "unknown-zone" (code (reply 4)))
    (test-equal "a non-image zone" "not-image" (code (reply 5)))
    (test-equal "a reply for another zone is refused" "domain-error" (code (reply 6)))
    (test-equal "an old generation is stale" "stale-generation" (code (reply 7)))
    (for-each (lambda (n) (test-equal (format #f "malformed image request ~a is bad-args" n) "bad-args" (code (reply n))))
              '(8 9 10 11 12 13))
    (test-equal "only well-formed requests reach the host, as plain image reads"
      (list (list "g1" "pic" hash) (list "g1" "pic" other) (list "g1" "missing" hash) (list "g1" "text" hash)
            (list "g1" "liar" hash) (list "g0" "pic" hash))
      (map cdr images))
    (test-assert "image never sends a lease, stage-expect or mutation"
      (every (lambda (e) (equal? "image" (car e))) (reverse seen)))))

(let* ((domain (make-domain)) (broker-log '()) (clients 0)
       (manager
        (make-conversation-client
          (lambda (request)
            (set! broker-log (cons request broker-log))
            (let ((op (assoc-ref request "op")))
              (cond
                ((equal? op "sessions")
                 '(("owner" . "broker")
                   ("sessions" . #((("ownerId" . "participant") ("sessionId" . "session")
                                    ("profile" . "fixture") ("title" . "Private conversation") ("status" . "idle"))))))
                ((equal? op "open")
                 (set! clients (+ clients 1))
                 `(("owner" . "broker") ("generation" . "generation") ("client" . ,(number->string clients))))
                ((equal? op "send") '(("accepted" . #t)))
                ((equal? op "poll")
                 '(("owner" . "broker") ("generation" . "generation") ("events" . #()) ("cursor" . 0)))
                ((equal? op "detach") '(("detached" . #t)))
                (else (error "Unexpected broker operation" op)))))))
       (output (open-output-string)))
  (serve-stage-bridge #:call (domain 'call) #:conversations manager #:output output
    #:input (open-input-string
              (string-join
                (list (frame 1 "hello")
                      (frame 2 "conversation-open" '("participant" . "participant") '("origin" . "broker"))
                      (frame 3 "conversation-open" '("participant" . "participant") '("origin" . "broker") '("owner" . "broker"))
                      (frame 4 "conversation-prompt" '("text" . "unsent"))
                      (frame 5 "conversation-poll" '("handle" . "unknown")))
                "\n" 'suffix)))
  (let* ((replies (map json-string->scm (string-split (string-trim-right (get-output-string output)) #\newline)))
         (opened (assoc-ref (cadr replies) "result")))
    (test-assert "owner bridge advertises conversation capability"
      (member "conversation-open" (vector->list (assoc-ref (assoc-ref (car replies) "result") "methods"))))
    (test-equal "conversation open needs no shared-stage baseline" "connecting" (assoc-ref opened "state"))
    (test-equal "conversation data never crosses the shared workspace channel" '() (domain 'log))
    (test-equal "conversation fields cannot forge owner authority" "forged-authority" (code (list-ref replies 2)))
    (test-equal "missing conversation handle is a protocol error" "bad-args" (code (list-ref replies 3)))
    (test-assert "unknown conversation handles are refused" (not (ok? (list-ref replies 4))))
    (test-equal "bridge EOF detaches its conversation" 1
      (count (lambda (request) (equal? "detach" (assoc-ref request "op"))) broker-log))
    (test-assert "bridge EOF never cancels a provider turn"
      (not (any (lambda (request) (equal? "session/cancel" (assoc-ref (or (assoc-ref request "message") '()) "method"))) broker-log)))))

(let* ((replies (session (list (frame 1 "hello") (frame 2 "conversation-open")) (make-domain))))
  (test-assert "bridge without a broker omits conversation capability"
    (not (member "conversation-open" (vector->list (assoc-ref (assoc-ref (car replies) "result") "methods")))))
  (test-equal "bridge without a broker refuses conversations" "unknown-method" (code (cadr replies))))

(define runner (test-runner-current))
(test-end "console")
(exit (if (zero? (test-runner-fail-count runner)) 0 1))
