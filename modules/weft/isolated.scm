(define-module (weft isolated)
  #:use-module (weft daemon)
  #:use-module (weft transport)
  #:use-module (weft jobs)
  #:use-module (weft state)
  #:use-module (weft stage)
  #:use-module (weft connectors)
  #:use-module (ice-9 match)
  #:use-module (ice-9 threads)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 sandbox)
  #:use-module (json)
  #:use-module (rnrs bytevectors)
  #:use-module (srfi srfi-1)
  #:export (serve-isolated owner-request))

(define (store-paths paths)
  (delete-duplicates
    (filter-map (lambda (path)
                  (and (file-exists? path)
                       (let ((real (canonicalize-path path)))
                         (and (string-prefix? "/gnu/store/" real) real)))) paths)))

(define (worker-argv directory)
  (let* ((source (dirname (dirname (search-path %load-path "weft/runtime.scm"))))
         (guile (readlink "/proc/self/exe")))
    (append (list (or (getenv "WEFT_BWRAP") "bwrap")
                  "--unshare-all" "--die-with-parent" "--new-session"
                  "--ro-bind" "/gnu/store" "/gnu/store"
                  "--ro-bind" source "/weft"
                  "--ro-bind" (canonicalize-path (transport-program)) "/weft-transport"
                  "--bind" directory "/run/weft"
                  "--proc" "/proc" "--dev" "/dev" "--tmpfs" "/tmp"
                  "--chdir" "/tmp" "--clearenv"
                  "--setenv" "GUILE_LOAD_PATH"
                  (string-join (cons "/weft" (store-paths %load-path)) ":")
                  "--setenv" "WEFT_TRANSPORT" "/weft-transport"
                  "--setenv" "GUILE_EXTENSIONS_PATH"
                  (string-join (store-paths
                                (string-split (or (getenv "GUILE_EXTENSIONS_PATH") "") #\:)) ":")
                  "--setenv" "GUILE_LOAD_COMPILED_PATH"
                  (string-join (store-paths %load-compiled-path) ":")
                  guile "--no-auto-compile" "-c"
                  "(use-modules (weft daemon)) (setrlimit 'as 1073741824 1073741824) (setrlimit 'core 0 0) (serve-workspace \"/run/weft/worker.sock\" #:isolated? #t #:external-persistence? #t)"))))

(define (valid-payload? type payload)
  (define (strings? value)
    (and (list? value) (pair? value)
         (every (lambda (item) (and (string? item) (not (string-index item #\nul)))) value)))
  (and (data? payload)
       (case type
         ((notify) (and (string? payload) (<= 1 (string-length payload) 16384)))
         ((write-file) (match payload
                         ((path text) (and (string? path) (string-prefix? "/" path)
                                           (not (string-index path #\nul)) (string? text)))
                         (_ #f)))
         ((run) (match payload
                  ((cwd argv) (and (string? cwd) (string-prefix? "/" cwd)
                                    (not (string-index cwd #\nul)) (strings? argv)))
                  (_ #f)))
         ((session-send) (match payload
                           ((session prompt) (and (string? session) (string? prompt)
                                                  (positive? (string-length prompt))))
                           (_ #f)))
         (else #f))))

(define (owner-request socket token operation . arguments)
  "Submit an authenticated owner operation over the local workspace transport."
  (remote-evaluate socket
    (string-append "WEFT-OWNER "
      (scm->json-string `((token . ,token) (operation . ,(symbol->string operation))
                         (arguments . ,(encode-data arguments)))))))

(define* (serve-isolated socket state-file token-file #:key
                          agents (execute execute-effect))
  "Serve isolated Scheme with host-owned, single-use effect approvals."
  (let* ((snapshot (or (read-state state-file)
                       '((version . 1) (next . 1) (saved) (zones) (advice) (effects))))
         (token (call-with-input-file token-file read-line))
         (directory (mkdtemp "/tmp/weft-worker-XXXXXX"))
         (worker-socket (string-append directory "/worker.sock"))
         (manager (make-job-manager))
         (worker #f)
         (generation (format #f "workspace-~a-~a" (getpid) (gettimeofday)))
         (stage (make-stage-store state-file)))
    (unless (and (equal? 1 (assq-ref snapshot 'version))
                 (string? token) (>= (string-length token) 64)
                 (= (getuid) (stat:uid (stat token-file)))
                 (zero? (logand #o077 (stat:perms (stat token-file)))))
      (error "Invalid workspace snapshot or private owner token"))
    (define state-lock (make-recursive-mutex))
    (define write-lock (make-mutex))
    ;; Effects live outside the stage store, so the snapshot revision adds this counter.
    (define effects-revision 0)
    (define (bump-effects!) (set! effects-revision (+ 1 effects-revision)))
    (define (set-field! key value)
      (with-mutex state-lock
        (set! snapshot (acons key value (alist-delete key snapshot)))))
    ;; Lock order is write-lock then state-lock; never call save! while holding state-lock.
    (define stopping? #f)
    (define closed? #f)
    (define (save!)
      (with-mutex write-lock
        (unless closed?
          (write-state! state-file (with-mutex state-lock (copy-data snapshot))))))
    (define (result value)
      `((generation . ,generation) (status . ok) (value . ,(object->string value))
        (output . "") (truncated . #f)))
    (define (start!)
      (set! worker (assq-ref (job-start manager (worker-argv directory)) 'id))
      (let loop ((remaining 250))
        (unless (and (file-exists? worker-socket)
                     (catch #t (lambda () (remote-evaluate worker-socket "#t") #t)
                            (lambda _ #f)))
          (let ((status (job-status manager worker)))
            (when (or (assq-ref status 'exit-code) (assq-ref status 'signal))
              (error "Isolated worker failed" (assq-ref status 'stderr))))
          (when (zero? remaining) (error "Isolated worker did not become ready"))
          (usleep 20000)
          (loop (- remaining 1))))
      (for-each
        (lambda (entry)
          (let ((reply (remote-evaluate worker-socket
                         (object->string `(saved-define! ',(car entry) ',(cdr entry))))))
            (unless (eq? 'ok (assq-ref reply 'status))
              (error "Saved definition failed in isolated worker" (car entry)))))
        (assq-ref snapshot 'saved))
      (for-each
        (match-lambda
          ((name type data)
           (remote-evaluate worker-socket (object->string `(zone-set! ',name ',type ',data)))))
        (reverse (assq-ref snapshot 'zones)))
      (for-each
        (match-lambda
          ((name target kind command)
           (remote-evaluate worker-socket
             (object->string `(advice-add! ',name ',target ',kind ',command)))))
        (reverse (or (assq-ref snapshot 'advice) '())))
      (false-if-exception (sync-stage!)))
    (define (sync-stage!)
      "Push the current stage to the worker; any failure refuses the evaluation."
      (let ((text (object->string `(%stage-mirror! ',(stage-store-snapshot stage)))))
        (unless (< (string-length text) 1048576)
          (error "Stage state exceeds the 1 MiB worker mirror; refusing evaluation until the owner removes zones"))
        (let ((reply (catch #t
                       (lambda () (remote-evaluate worker-socket text))
                       (lambda (key . args)
                         (error "Stage mirror could not be delivered to the worker; refusing evaluation" key)))))
          (unless (eq? 'ok (assq-ref reply 'status))
            (error "Worker refused the stage mirror; refusing evaluation" (assq-ref reply 'value))))))
    (define (ensure-worker!)
      (when (or (not worker)
                (memq (assq-ref (job-status manager worker) 'state) '(exited signaled)))
        (when worker (job-forget manager worker))
        (start!)))
    (define effect-payload-budget 196608)
    (define (live-effect? proposal) (memq (assq-ref proposal 'state) '(pending executing)))
    (define (payload-bytes payload)
      "UTF-8 size of the payload as the snapshot JSON string inside the transport result (two JSON escapings)."
      (bytevector-length (string->utf8 (scm->json-string (scm->json-string (object->string payload))))))
    (define (effects-json)
      ;; Undecided effects carry their exact payload; history is summarized so it
      ;; cannot push the snapshot past the transport frame.
      (list->vector
       (with-mutex state-lock
        (map (lambda (entry)
               (let ((proposal (cdr entry)))
                 (if (live-effect? proposal)
                     `(("id" . ,(car entry)) ("state" . ,(symbol->string (assq-ref proposal 'state)))
                       ("type" . ,(symbol->string (assq-ref proposal 'type)))
                       ("payload" . ,(object->string (assq-ref proposal 'payload)))
                       ("receipt" . null))
                     `(("id" . ,(car entry)) ("state" . ,(symbol->string (assq-ref proposal 'state)))
                       ("type" . ,(symbol->string (assq-ref proposal 'type)))
                       ("summarized" . #t)))))
             (reverse (assq-ref snapshot 'effects))))))
    (define (look-data zone)
      (or (stage-store-look-data stage zone) (error "Unknown zone" zone)))
    (define (json-result value)
      `((generation . ,generation) (status . ok) (value . ,(scm->json-string value))
        (output . "") (truncated . #f)))
    (define background '())
    (define (run-effect! proposal)
      (let ((outcome (catch #t
                       (lambda ()
                         (cons 'completed (copy-data (execute (assq-ref proposal 'type)
                                                              (copy-data (assq-ref proposal 'payload))))))
                       (lambda args (cons 'failed (object->string args))))))
        (with-mutex state-lock
          (set-cdr! (assq 'receipt proposal) (cdr outcome))
          (set-cdr! (assq 'state proposal) (car outcome))
          (bump-effects!))
        (save!)))
    (define* (approve! id expected decision #:optional async?)
      ;; Executing is persisted before the connector runs; an unfinished run becomes interrupted on restart, never replayed.
      (let ((proposal
              (with-mutex state-lock
                (let ((proposal (assv-ref (assq-ref snapshot 'effects) id)))
                  (when stopping? (error "The workspace is stopping; no new effect can start"))
                  (unless (and proposal (eq? 'pending (assq-ref proposal 'state))
                               (equal? expected (list (assq-ref proposal 'type) (assq-ref proposal 'payload)))
                               (memq decision '(approve reject)))
                    (error "Proposal changed, already decided, or invalid decision"))
                  (set-cdr! (assq 'state proposal) (if (eq? decision 'approve) 'executing 'rejected))
                  (bump-effects!)
                  proposal))))
        (save!)
        (when (eq? decision 'approve)
          (if async?
              (let ((thread (call-with-new-thread (lambda () (run-effect! proposal)))))
                (with-mutex state-lock (set! background (cons thread background))))
              (run-effect! proposal)))
        (with-mutex state-lock (copy-data proposal))))
    (define (worker-evaluate code seconds)
      (unless (and (real? seconds) (< 0 seconds) (<= seconds 50))
        (error "Expected timeout in (0, 50]"))
      (ensure-worker!)
      (catch #t
        (lambda ()
          (call-with-time-limit (+ seconds 2)
            (lambda () (remote-evaluate worker-socket code #:seconds seconds))
            (lambda () (error "Isolated worker exceeded its deadline"))))
        (lambda args
          (job-cancel manager worker)
          (job-wait manager worker 2)
          (job-forget manager worker)
          (set! worker #f)
          (apply throw args))))
    (define* (control text #:key (allowed #f) (async? #f))
      (let* ((request (call-with-time-and-allocation-limits 1 16777216
                        (lambda () (json-string->scm text))))
             (provided (assoc-ref request "token")))
        (unless (and (string? provided) (equal? provided token)) (error "Owner authentication failed"))
        (let ((operation (string->symbol (assoc-ref request "operation")))
              (arguments (decode-data (assoc-ref request "arguments"))))
         (when (and allowed (not (memq operation allowed)))
           (error "Operation is not served on the console socket"))
         (case operation
           ((inspect) (result (with-mutex state-lock (copy-data snapshot))))
           ((stage)
            (match arguments
              (((? symbol? op) . rest)
               (json-result (apply stage-store-dispatch! stage (owner-actor) op rest)))
              (_ (error "Expected a stage operation"))))
           ((stage-expect)
            (match arguments
              (((? string? expected) (? symbol? op) . rest)
               (json-result (apply stage-store-dispatch-expect! stage expected (owner-actor) op rest)))
              (_ (error "Expected a stage generation and operation"))))
           ((stage-look)
            (match arguments
              (() (json-result `(("ok" . #t) ("value" . ,(assoc-ref (stage-store-snapshot stage) "zones")))))
              (((? string? zone))
               (let ((found (stage-store-look stage zone)))
                 (json-result (if found
                                  `(("ok" . #t) ("value" . ,found))
                                  (stage-error-reply 'unknown-zone (string-append "no zone named " zone))))))
              (_ (error "Expected an optional zone id"))))
           ((stage-snapshot)
            (let* ((base (stage-store-snapshot stage))
                   (observed (with-mutex state-lock (cons effects-revision (effects-json)))))
              (json-result (append (alist-delete "revision" base)
                                   `(("revision" . ,(+ (assoc-ref base "revision") (car observed)))
                                     ("workspace" . ,generation) ("effects" . ,(cdr observed)))))))
           ((decide) (result (apply approve! (append arguments (list async?)))))
           ((decide-generation)
            (match arguments
              ((expected-generation id expected decision)
               (unless (and (string? expected-generation)
                            (<= 1 (string-length expected-generation) 1024)
                            (equal? expected-generation generation))
                 (error "Owner decision generation changed; refresh the proposal"))
               (result (approve! id expected decision async?)))
              (_ (error "Expected generation, proposal ID, exact content, and decision"))))
           ((archive)
            (let ((id (car arguments)))
              (with-mutex state-lock
                (unless (memq (assq-ref (assv-ref (assq-ref snapshot 'effects) id) 'state)
                              '(completed failed rejected interrupted))
                  (error "Only decided effects can be archived"))
                (set-field! 'effects (alist-delete id (assq-ref snapshot 'effects)))
                (bump-effects!))
              (save!) (result id)))
           (else (error "Unknown owner operation"))))))
    (define (apply-stage-ops! participant ops)
      (unless (and (list? ops) (<= (length ops) 64)
                   (every (lambda (op) (and (pair? op) (symbol? (car op)))) ops))
        (error "Invalid isolated stage operations"))
      ;; Legacy zone mirroring is best effort and silent; explicit stage writes report.
      (filter-map
        (lambda (op)
          (let ((legacy? (memq (car op) '(legacy-publish legacy-remove))))
            (cond
              ((not participant)
               (and (not legacy?)
                    (format #f "stage ~a unverified: no verified participant credential. Anonymous callers may read the stage but not write it; reconnect so the broker can issue this session a credential."
                            (car op))))
              (else
               (let ((reply (apply stage-store-dispatch! stage (agent-actor participant)
                                   (case (car op)
                                     ((legacy-publish) 'publish)
                                     ((legacy-remove) 'remove)
                                     (else (car op)))
                                   (cdr op))))
                 (and (not legacy?) (not (assoc-ref reply "ok"))
                      (format #f "stage ~a ~a: ~a" (car op) (assoc-ref reply "code") (assoc-ref reply "message"))))))))
        ops))
    (define (participant-of context)
      "Resolve the evaluating participant from broker-verified CONTEXT; #f means refused."
      (cond ((not (list? context)) #f)
            ((and (assoc-ref context "verified")
                  (string? (assoc-ref context "participant"))
                  (string? (assoc-ref context "sessionId"))
                  (string? (assoc-ref context "credentialId")))
             (let* ((id (assoc-ref context "participant"))
                    (credential (format #f "~a#~a" (assoc-ref context "sessionId") (assoc-ref context "credentialId")))
                    (known (find (lambda (p) (equal? id (assoc-ref p "id")))
                                 (vector->list (assoc-ref (stage-store-snapshot stage) "participants")))))
               (unless (and known (assoc-ref known "verified") (equal? credential (stage-session stage id)))
                 (stage-store-dispatch! stage (owner-actor) 'join id credential
                                        (format #f "~a" (or (assoc-ref context "owner") "broker"))))
               id))
            (else #f)))
    (define (stage-session stage id)
      (stage-store-session stage id))
    (define (console-evaluate code seconds)
      (catch #t
        (lambda ()
          (unless (string-prefix? "WEFT-OWNER " code) (error "The console socket serves owner stage operations only"))
          (control (substring code 11) #:async? #t
                   #:allowed '(stage stage-expect stage-look stage-snapshot inspect decide decide-generation)))
        (lambda args
          `((generation . ,generation) (status . error) (value . ,(object->string args))
            (output . "") (truncated . #f)))))
    (define* (evaluate code seconds #:optional context)
      (define participant (participant-of context))
      (catch #t
        (lambda ()
          (if (string-prefix? "WEFT-OWNER " code)
              (control (substring code 11))
              (let* ((reply (begin (ensure-worker!) (sync-stage!) (worker-evaluate code seconds)))
                     (saved (decode-data (assq-ref reply 'saved)))
                     (zones (decode-data (assq-ref reply 'zones)))
                     (advice (decode-data (assq-ref reply 'advice)))
                     (effects (decode-data (assq-ref reply 'effects)))
                     (stage-ops (if (assq-ref reply 'stage-ops) (decode-data (assq-ref reply 'stage-ops)) '()))
                     (stage-errors '())
                     (ids '()))
                (unless (and (list? saved) (<= (length saved) 128)
                             (every (lambda (entry) (and (pair? entry) (symbol? (car entry)))) saved)
                             (list? zones) (<= (length zones) 64)
                             (list? advice) (<= (length advice) 128)
                             (list? effects) (<= (length effects) 32)
                             (every (match-lambda ((type payload) (valid-payload? type payload)) (_ #f)) effects))
                  (error "Invalid isolated worker state"))
                (with-mutex state-lock
                (let ((live (fold (lambda (entry total) (if (live-effect? (cdr entry))
                                                            (+ total (payload-bytes (assq-ref (cdr entry) 'payload)))
                                                            total))
                                  0 (assq-ref snapshot 'effects)))
                      (incoming (fold (lambda (effect total) (+ total (payload-bytes (cadr effect)))) 0 effects)))
                  (when (> (+ live incoming) effect-payload-budget)
                    (error "Effect payload budget of 192 KiB exceeded; the owner must decide or reject pending effects before more can be proposed")))
                (when (> (+ (length effects) (length (assq-ref snapshot 'effects))) 256)
                  (error "Effect history full; archive decided proposals from the owner console"))
                (set-field! 'saved saved)
                (set-field! 'zones zones)
                (set-field! 'advice advice)
                (for-each
                  (match-lambda
                    ((type payload)
                     (let ((id (assq-ref snapshot 'next)))
                       (set-field! 'next (+ id 1))
                       (set-field! 'effects
                         (acons id (copy-data `((state . pending) (type . ,type) (payload . ,payload) (receipt . #f)))
                                (assq-ref snapshot 'effects)))
                       (bump-effects!)
                       (set! ids (cons id ids))))) effects))
                (save!)
                (set! stage-errors (apply-stage-ops! participant stage-ops))
                (let ((filtered (filter (lambda (entry) (not (memq (car entry) '(saved zones advice effects stage-ops)))) reply)))
                  (append (if (null? stage-errors)
                              filtered
                              (map (lambda (entry)
                                     (case (car entry)
                                       ((status) (cons 'status 'error))
                                       ((output)
                                        (cons 'output (string-append (cdr entry) (string-join stage-errors "\n") "\n")))
                                       (else entry)))
                                   filtered))
                          `((proposals . ,(object->string (reverse ids)))))))))
        (lambda args
          `((generation . ,generation) (status . error) (value . ,(object->string args))
            (output . "") (truncated . #f)))))
    (for-each (lambda (entry)
                (when (eq? 'executing (assq-ref (cdr entry) 'state))
                  (set-cdr! (assq 'state (cdr entry)) 'interrupted)))
              (assq-ref snapshot 'effects))
    (dynamic-wind
      (lambda () #t)
      (lambda ()
        (start!)
        (save!)
        (apply serve-workspace socket #:evaluator evaluate #:agents agents
               (if (module-variable (resolve-module '(weft daemon)) 'console-socket-path)
                   (list #:console-evaluator console-evaluate
                         #:look look-data
                         #:console-path (or ((module-ref (resolve-module '(weft daemon)) 'console-socket-path))
                                            (string-append socket ".console")))
                   '())))
      (lambda ()
        (jobs-close manager)
        (with-mutex state-lock (set! stopping? #t))
        (let ((deadline (+ (current-time) 2)))
          (for-each (lambda (thread) (false-if-exception (join-thread thread deadline)))
                    (with-mutex state-lock background)))
        (with-mutex write-lock (set! closed? #t))
        (stage-store-close! stage)
        ((@ (weft database) database-close!) state-file)
        (for-each (lambda (name)
                    (let ((file (string-append directory "/" name)))
                      (when (file-exists? file) (delete-file file))))
                  '("worker.sock" "worker.sock.lock"))
        (rmdir directory)))))
