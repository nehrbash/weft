(define-module (weft daemon)
  #:use-module (weft runtime)
  #:use-module (weft transport)
  #:use-module (weft acp-transport)
  #:use-module (weft attribution)
  #:use-module (weft state)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 threads)
  #:export (serve-workspace remote-evaluate remote-agent-list participant-verifier console-socket-path remote-look))

(define console-socket-path
  (make-parameter #f))

(define participant-verifier
  (make-parameter #f))

(define (caught-message key args)
  "The message of a caught exception, bounded, for a diagnosis the caller may see."
  (let ((text (catch #t
                (lambda ()
                  (if (and (eq? key 'misc-error) (>= (length args) 3) (string? (cadr args)))
                      (apply format #f (cadr args) (caddr args))
                      (symbol->string key)))
                (lambda _ "verification failed"))))
    (if (> (string-length text) 200) (substring text 0 200) text)))

(define (caller-context request code)
  "Host-verified context for the envelope credential, or #f when none was presented.
The verifier returns the broker's alist (participant, sessionId, provider, credentialId,
owner). A presented credential that fails yields ((\"verified\" . #f) (\"reason\" . WHY)
(\"error\" . TEXT)), with WHY rejected or owner-mismatch, so the evaluator can refuse privileged
work and say why rather than treat the caller as a named agent."
  (let ((credential (assoc-ref request "credential"))
        (verify (participant-verifier)))
    (and verify (string? credential) (not (string-prefix? "WEFT-OWNER " code))
         (catch #t
           (lambda ()
             (let ((context (verify credential)))
               (cond
                ((not (and (list? context) (pair? context) (string? (assoc-ref context "participant"))))
                 '(("verified" . #f) ("reason" . "rejected")
                   ("error" . "Participant credential was not accepted")))
                ((let ((expected (assoc-ref request "expectedOwner")))
                   (and expected (not (equal? expected (assoc-ref context "owner")))))
                 '(("verified" . #f) ("reason" . "owner-mismatch")
                   ("error" . "Participant credential belongs to a different broker owner than this connection expects")))
                (else (acons "verified" #t context)))))
           (lambda (key . args)
             `(("verified" . #f) ("reason" . "rejected")
               ("error" . ,(string-append "Participant credential could not be verified: "
                                          (caught-message key args)))))))))

;; JSON arrays arrive as vectors; the Scheme side builds lists.
(define (json-items value)
  (cond ((vector? value) (vector->list value))
        ((list? value) value)
        (else #f)))

(define (bounded-string? value limit)
  (and (string? value) (<= 1 (string-length value) limit)))

(define identity-keys '("verified" "participant" "session" "credential-id" "provider" "reason"))

(define (decode-identity value)
  "Bounded plain-data identity of the calling connection; unknown keys are dropped, anything else malformed refuses."
  (unless (and (list? value) (pair? value) (every pair? value) (<= (length value) 16))
    (error "Invalid trusted context"))
  (filter-map
   (lambda (entry)
     (let ((key (car entry)) (v (cdr entry)))
       (and (string? key) (member key identity-keys)
            (begin
              (unless (if (equal? key "verified")
                          (boolean? v)
                          (and (string? v) (<= (string-length v) (if (equal? key "reason") 512 256))))
                (error "Invalid trusted context"))
              (cons (string->symbol key) v)))))
   value))

(define (decode-trusted value)
  "Validated private context from the host's `trusted` request key, as symbol-keyed data.
An absent key stays #f so host maintenance calls never prune the worker's shared registry;
an explicit context without an actor is an anonymous caller. Anything malformed refuses the evaluation."
  (define (field key) (and (list? value) (assoc-ref value key)))
  (cond
    ((not value) #f)
    ((not (and (list? value) (every pair? value))) (error "Invalid trusted context"))
    (else
     (let ((actor (field "actor"))
           (identity (field "identity"))
           (retired (json-items (or (field "retired") '#())))
           (dormant (json-items (or (field "dormant-advice") '#())))
           (directory (json-items (or (field "directory") '#()))))
       (unless (and (or (not actor) (bounded-string? actor 256))
                    retired (<= (length retired) 128)
                    (every (lambda (id) (bounded-string? id 256)) retired)
                    dormant (<= (length dormant) 128)
                    (every (lambda (record)
                             (and (list? record) (every pair? record)
                                  (every (lambda (key) (bounded-string? (assoc-ref record key) 128))
                                         '("name" "target" "command"))
                                  (member (assoc-ref record "kind") '("before" "after" "around"))))
                           dormant)
                    directory (<= (length directory) 1024)
                    (every (lambda (record)
                             (and (list? record)
                                  (bounded-string? (assoc-ref record "owner") 256)
                                  (bounded-string? (assoc-ref record "name") 128)
                                  (exact-integer? (assoc-ref record "first_shared_at"))))
                           directory))
         (error "Invalid trusted context"))
       (let ((owners (map (lambda (record) (assoc-ref record "owner")) directory)))
         (unless (every (lambda (owner) (<= (count (lambda (o) (equal? o owner)) owners) 32)) owners)
           (error "Invalid trusted context")))
       `(,@(if actor `((actor . ,actor)) '())
         ,@(if identity `((identity . ,(decode-identity identity))) '())
         (retired . ,retired)
         ,@(if (null? dormant) '()
               `((dormant-advice . ,(map (lambda (record)
                                          (map (lambda (key) (cons (string->symbol key) (assoc-ref record key)))
                                               '("name" "target" "kind" "command")))
                                        dormant))))
         (directory . ,(map (lambda (record)
                              `((owner . ,(assoc-ref record "owner"))
                                (name . ,(assoc-ref record "name"))
                                (first_shared_at . ,(assoc-ref record "first_shared_at"))))
                            directory)))))))

(define (recover-workspace! workspace text)
  "Restore the host's saved definitions; the runtime quarantines entries that cannot be restored."
  (let ((saved (and (string? text) (call-with-input-string text read))))
    (unless (and (list? saved) (every (lambda (entry) (and (pair? entry) (symbol? (car entry)))) saved))
      (error "Invalid recovery data"))
    ((module-ref (resolve-module '(weft runtime)) 'workspace-recover!) workspace saved)))

(define (format-result result)
  ;; A list of alists would encode as one JSON object, so these lists travel as arrays.
  (let ((status (assq-ref result 'status)))
    `((result . ,(acons 'status (symbol->string status)
                            (map (lambda (entry)
                                   (if (and (memq (car entry) '(definitions withdrawn quarantined advice-removed))
                                            (list? (cdr entry)))
                                       (cons (car entry) (list->vector (cdr entry)))
                                       entry))
                                 (alist-delete 'status result eq?)))))))

(define (evaluate-request workspace request source-limit trusted-actor?)
  (catch #t
    (lambda ()
      (parameterize ((current-caller (caller-label (assoc-ref request "caller"))))
        (let* ((code (assoc-ref request "code"))
               (seconds (if (assoc "seconds" request)
                            (assoc-ref request "seconds") 30))
               (context (caller-context request code))
               (trusted (and trusted-actor? (decode-trusted (assoc-ref request "trusted"))))
               (recovered (and trusted-actor? (not (procedure? workspace)) (assoc "recover" request)
                               (recover-workspace! workspace (assoc-ref request "recover"))))
               (result (cond ((and (procedure? workspace) trusted) (workspace code seconds context trusted))
                             ((and (procedure? workspace) context) (workspace code seconds context))
                             ((procedure? workspace) (workspace code seconds))
                             (trusted (workspace-evaluate workspace code #:seconds seconds
                                                          #:source-limit source-limit #:trusted trusted))
                             (else (workspace-evaluate workspace code #:seconds seconds #:source-limit source-limit))))
               (result (cond ((and context (assoc-ref context "verified"))
                              (acons 'participant (assoc-ref context "participant") result))
                             (context (acons 'credential-error (assoc-ref context "error") result))
                             (else result))))
          (unless (procedure? workspace) (workspace-tick! workspace))
          (format-result result))))
    (lambda args '((error . "Invalid evaluation request")))))

(define (console-reply evaluate request)
  (catch #t
    (lambda ()
      (let ((request (assoc-ref request "request")))
        (format-result (evaluate (assoc-ref request "code")
                                 (or (assoc-ref request "seconds") 30)))))
    (lambda args '((error . "Invalid console request")))))

(define (serve-console transport evaluate stopping?)
  "Answer owner requests on their own listener so an agent evaluation never delays them."
  (let loop ()
    (unless (stopping?)
      (when (transport-ready? transport 0.05)
        (let ((request (transport-read transport)))
          (when (eof-object? request) (error "Console transport stopped"))
          (transport-write transport
            `((id . ,(assoc-ref request "id"))
              (response . ,(console-reply evaluate request))))))
      (loop))))

(define* (serve-workspace path #:key (initialize (lambda (module) #t)) state-file isolated?
                          external-persistence? evaluator agents console-path console-evaluator look
                          trusted-actor? (finalize (lambda () #t)) (source-limit 131072))
  "Serve a live Guile workspace through the Rust transport."
  (let ((transport #f) (workspace #f) (stop-agents #f) (console #f) (console-thread #f)
        (agents (or agents
                    (and (not (or isolated? evaluator))
                         (let ((socket (agent-socket-path path)))
                           (lambda () (agent-request '(("op" . "sessions")) socket))))))
        (stopping? #f) (failure #f) (handlers '()))
    (define (dispatch request)
      (cond
        ((equal? "look" (assoc-ref request "operation"))
         (catch #t
           (lambda ()
             (unless look (error "Stage look unavailable"))
             (let ((zone (assoc-ref request "zone")))
               (unless (or (not zone) (and (string? zone) (<= (string-length zone) 128)))
                 (error "Invalid zone"))
               `((result . ,(look zone)))))
           (lambda (key . args)
             `((error . ,(format #f "Stage look failed: ~s ~s" key args))))))
        (else (dispatch-evaluation request))))
    (define (dispatch-evaluation request)
      (if (equal? "agents" (assoc-ref request "operation"))
          (catch #t
            (lambda ()
              (unless (and agents (= 1 (length request)))
                (error "Agent discovery unavailable or unexpected arguments"))
              `((result . ,(agents))))
            (lambda (key . args)
              `((error . ,(format #f "Agent discovery failed: ~s ~s" key args)))))
          (evaluate-request workspace request source-limit trusted-actor?)))
    (dynamic-wind
      (lambda () #t)
      (lambda ()
        (set! transport (transport-listen path))
        (set! workspace (or evaluator
                           (make-workspace #:initialize initialize #:state-file state-file
                                           #:isolated? isolated?
                                           #:external-persistence? external-persistence?
                                           #:recovery-marker
                                           (and isolated? external-persistence?
                                                (string-append (dirname path) "/replaying")))))
        (when (and (or console-path (console-socket-path)) console-evaluator)
          (set! console (transport-listen (or console-path (console-socket-path))))
          (set! console-thread
                (call-with-new-thread
                  (lambda ()
                    (catch #t
                      (lambda () (serve-console console console-evaluator (lambda () stopping?)))
                      (lambda (key . args)
                        (set! failure (list 'console key))
                        (set! stopping? #t)))))))
        (unless (or isolated? evaluator)
          (set! stop-agents
                (start-agent-service (agent-socket-path path)
                                     (and state-file (string-append state-file ".agents"))
                                     #:legacy-claims
                                     (or (and state-file
                                              (assq-ref (assq-ref (read-state state-file) 'orchestration) 'claims)) '())
                                     #:on-failure (lambda (detail)
                                                    (set! failure detail)
                                                    (set! stopping? #t)))))
        (for-each
          (lambda (signal)
            (set! handlers
                  (acons signal (sigaction signal (lambda (_) (set! stopping? #t))) handlers)))
          (list SIGTERM SIGINT))
        (let loop ()
          (unless stopping?
            (when (transport-ready? transport 0.1)
              (let ((request (transport-read transport)))
                (when (eof-object? request) (error "Workspace transport stopped"))
                (transport-write transport
                  `((id . ,(assoc-ref request "id"))
                    (response . ,(dispatch (assoc-ref request "request")))))))
            (unless (procedure? workspace) (workspace-tick! workspace))
            (loop)))
        (when failure (error "Agent transport stopped" failure)))
      (lambda ()
        (for-each (lambda (entry)
                    (sigaction (car entry) (car (cdr entry)) (cdr (cdr entry)))) handlers)
        (set! stopping? #t)
        (when console-thread (false-if-exception (join-thread console-thread (+ (current-time) 3))))
        (when console (transport-close console))
        (when transport (transport-close transport))
        (when stop-agents (stop-agents))
        (when (and workspace (not (procedure? workspace))) (workspace-close workspace))
        (finalize)))))

(define* (remote-look path #:optional zone)
  "Read-only stage render report from the workspace host; carries no owner authority."
  (let ((reply (transport-request path `((operation . "look") ,@(if zone `((zone . ,zone)) '())) #:seconds 20)))
    (or (assoc-ref reply "result")
        (error (assoc-ref reply "error")))))

(define (remote-agent-list path)
  "List hosted agents through the connected workspace's broker."
  (let ((reply (transport-request path '((operation . "agents")) #:seconds 20)))
    (or (assoc-ref reply "result")
        (error (assoc-ref reply "error")))))

(define* (remote-evaluate path code #:key (seconds 30) credential expected-owner trusted recover caller)
  "Evaluate in a shared workspace; disconnecting retains its state and jobs.
CREDENTIAL, when a string, travels in the envelope for the host to verify.
TRUSTED is the host's private context for an isolated worker; a public socket ignores it.
CALLER labels the session this connection serves, as current-caller sees it."
  (let* ((reply (transport-request path
                  `((code . ,code) (seconds . ,seconds)
                    ,@(if (caller-label caller) `((caller . ,caller)) '())
                    ,@(if (string? credential) `((credential . ,credential)) '())
                    ,@(if (and (string? credential) (string? expected-owner)) `((expectedOwner . ,expected-owner)) '())
                    ,@(if trusted `((trusted . ,trusted)) '())
                    ,@(if recover `((recover . ,recover)) '()))
                  #:seconds 65))
         (result (assoc-ref reply "result")))
    (unless result (error (assoc-ref reply "error")))
    (map (lambda (key)
           (let ((value (assoc-ref result (symbol->string key))))
             (cons key (if (eq? key 'status) (string->symbol value) value))))
         (filter (lambda (key) (assoc (symbol->string key) result))
                 '(generation status value output truncated saved zones advice effects stage-ops proposals participant credential-error
                   definitions withdrawn quarantined advice-removed)))))
