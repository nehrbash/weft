(define-module (weft daemon)
  #:use-module (weft runtime)
  #:use-module (weft transport)
  #:use-module (weft acp-transport)
  #:use-module (weft state)
  #:use-module (srfi srfi-1)
  #:export (serve-workspace remote-evaluate))

(define (evaluate-request workspace request)
  (catch #t
    (lambda ()
      (let* ((code (assoc-ref request "code"))
             (seconds (if (assoc "seconds" request)
                          (assoc-ref request "seconds") 30))
             (result (if (procedure? workspace) (workspace code seconds)
                         (workspace-evaluate workspace code #:seconds seconds)))
             (status (assq-ref result 'status)))
        (unless (procedure? workspace) (workspace-tick! workspace))
        `((result . ,(acons 'status (symbol->string status)
                                (alist-delete 'status result eq?))))))
    (lambda args '((error . "Invalid evaluation request")))))

(define* (serve-workspace path #:key (initialize (lambda (module) #t)) state-file isolated?
                          external-persistence? evaluator (finalize (lambda () #t)))
  "Serve a live Guile workspace through the Rust transport."
  (let ((transport #f) (workspace #f) (stop-agents #f)
        (stopping? #f) (failure #f) (handlers '()))
    (dynamic-wind
      (lambda () #t)
      (lambda ()
        (set! transport (transport-listen path))
        (set! workspace (or evaluator
                           (make-workspace #:initialize initialize #:state-file state-file
                                           #:isolated? isolated?
                                           #:external-persistence? external-persistence?)))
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
                    (response . ,(evaluate-request workspace (assoc-ref request "request")))))))
            (unless (procedure? workspace) (workspace-tick! workspace))
            (loop)))
        (when failure (error "Agent transport stopped" failure)))
      (lambda ()
        (for-each (lambda (entry)
                    (sigaction (car entry) (car (cdr entry)) (cdr (cdr entry)))) handlers)
        (when transport (transport-close transport))
        (when stop-agents (stop-agents))
        (when (and workspace (not (procedure? workspace))) (workspace-close workspace))
        (finalize)))))

(define* (remote-evaluate path code #:key (seconds 30))
  "Evaluate in a shared workspace; disconnecting retains its state and jobs."
  (let* ((reply (transport-request path `((code . ,code) (seconds . ,seconds)) #:seconds 65))
         (result (assoc-ref reply "result")))
    (unless result (error (assoc-ref reply "error")))
    (map (lambda (key)
           (let ((value (assoc-ref result (symbol->string key))))
             (cons key (if (eq? key 'status) (string->symbol value) value))))
         (filter (lambda (key) (assoc (symbol->string key) result))
                 '(generation status value output truncated saved zones advice effects proposals)))))
