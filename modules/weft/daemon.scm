(define-module (weft daemon)
  #:use-module (weft runtime)
  #:use-module (weft transport)
  #:use-module (weft acp-transport)
  #:use-module (weft state)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 threads)
  #:export (serve-workspace remote-evaluate remote-agent-list participant-verifier console-socket-path remote-look))

(define console-socket-path
  (make-parameter #f))

(define participant-verifier
  (make-parameter #f))

(define (caller-context request code)
  "Host-verified context for the envelope credential, or #f when none was presented.
The verifier returns the broker's alist (participant, sessionId, provider, credentialId,
owner). A presented credential that fails yields ((\"verified\" . #f) (\"error\" . TEXT)) so
the evaluator can refuse privileged work rather than treat the caller as a named agent."
  (let ((credential (assoc-ref request "credential"))
        (verify (participant-verifier)))
    (and verify (string? credential) (not (string-prefix? "WEFT-OWNER " code))
         (catch #t
           (lambda ()
             (let ((context (verify credential)))
               (if (and (list? context) (pair? context) (string? (assoc-ref context "participant"))
                        (let ((expected (assoc-ref request "expectedOwner")))
                          (or (not expected) (equal? expected (assoc-ref context "owner")))))
                   (acons "verified" #t context)
                   '(("verified" . #f)
                     ("error" . "Participant credential was not accepted")))))
           (lambda (key . args)
             '(("verified" . #f)
               ("error" . "Participant credential could not be verified")))))))

(define (format-result result)
  (let ((status (assq-ref result 'status)))
    `((result . ,(acons 'status (symbol->string status)
                            (alist-delete 'status result eq?))))))

(define (evaluate-request workspace request source-limit)
  (catch #t
    (lambda ()
      (let* ((code (assoc-ref request "code"))
             (seconds (if (assoc "seconds" request)
                          (assoc-ref request "seconds") 30))
             (context (caller-context request code))
             (result (cond ((and (procedure? workspace) context) (workspace code seconds context))
                           ((procedure? workspace) (workspace code seconds))
                           (else (workspace-evaluate workspace code #:seconds seconds #:source-limit source-limit))))
             (result (cond ((and context (assoc-ref context "verified"))
                            (acons 'participant (assoc-ref context "participant") result))
                           (context (acons 'credential-error (assoc-ref context "error") result))
                           (else result))))
        (unless (procedure? workspace) (workspace-tick! workspace))
        (format-result result)))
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
                          (finalize (lambda () #t)) (source-limit 131072))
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
          (evaluate-request workspace request source-limit)))
    (dynamic-wind
      (lambda () #t)
      (lambda ()
        (set! transport (transport-listen path))
        (set! workspace (or evaluator
                           (make-workspace #:initialize initialize #:state-file state-file
                                           #:isolated? isolated?
                                           #:external-persistence? external-persistence?)))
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

(define* (remote-evaluate path code #:key (seconds 30) credential expected-owner)
  "Evaluate in a shared workspace; disconnecting retains its state and jobs.
CREDENTIAL, when a string, travels in the envelope for the host to verify."
  (let* ((reply (transport-request path
                  `((code . ,code) (seconds . ,seconds)
                    ,@(if (string? credential) `((credential . ,credential)) '())
                    ,@(if (and (string? credential) (string? expected-owner)) `((expectedOwner . ,expected-owner)) '()))
                  #:seconds 65))
         (result (assoc-ref reply "result")))
    (unless result (error (assoc-ref reply "error")))
    (map (lambda (key)
           (let ((value (assoc-ref result (symbol->string key))))
             (cons key (if (eq? key 'status) (string->symbol value) value))))
         (filter (lambda (key) (assoc (symbol->string key) result))
                 '(generation status value output truncated saved zones advice effects stage-ops proposals participant credential-error)))))
