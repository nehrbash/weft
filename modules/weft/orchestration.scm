(define-module (weft orchestration)
  #:use-module (weft jobs)
  #:use-module (weft agents)
  #:use-module (weft acp-transport)
  #:use-module ((weft ownership) #:select (canonical-path))
  #:use-module (weft deadline)
  #:use-module (ice-9 copy-tree)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:export (make-orchestration install-orchestration-bindings!
            orchestration-tick! orchestration-close!
            orchestration-snapshot orchestration-restore!
            delivery-argv delivery-interval ownership-request ownership-seconds))

(define ownership-seconds (make-parameter 15))
(define ownership-request
  (make-parameter (lambda (request) (agent-request request (agent-socket-path) #:seconds (ownership-seconds)))))

;; Consecutive failures after which a hook is removed instead of costing up to a second on every event.
(define hook-failure-limit 3)

(define-record-type <orchestration>
  (%make-orchestration manager module next agents turns events seen hooks hook-failures messages
                       notifications notifier commands watches notices deliveries pushed claims ownership-cursor checkpoint closed?)
  orchestration?
  (manager manager)
  (module workspace-module)
  (next next-id set-next-id!)
  (agents agents set-agents!)
  (turns turns set-turns!)
  (events events set-events!)
  (seen seen set-seen!)
  (hooks hooks set-hooks!)
  (hook-failures hook-failures set-hook-failures!)
  (messages messages set-messages!)
  (notifications notifications set-notifications!)
  (notifier notifier set-notifier!)
  (commands commands set-commands!)
  (watches watches set-watches!)
  (notices notices set-notices!)
  (deliveries deliveries set-deliveries!)
  (pushed pushed set-pushed!)
  (claims claims set-claims!)
  (ownership-cursor ownership-cursor set-ownership-cursor!)
  (checkpoint delivery-checkpoint)
  (closed? closed? set-closed!))

(define* (make-orchestration manager module #:key (checkpoint (lambda () #t)))
  (%make-orchestration manager module 1 '() '() '() '() '() '() '() '() #f '() '() '() '() '() '() 0 checkpoint #f))

(define (fresh-id! state)
  (let ((id (next-id state))) (set-next-id! state (+ id 1)) id))

(define (ensure-open state)
  (when (closed? state) (error "Orchestration is closed")))

(define (bounded text limit)
  (if (> (string-length text) limit) (substring text 0 limit) text))

(define (set-field! record key value)
  (set-cdr! (assq key record) value))

(define (find-turn state id)
  (or (assv-ref (turns state) id) (error "Unknown turn" id)))

(define (active? turn)
  (memq (assq-ref turn 'state) '(queued running cancelling)))

(define current-event-depth (make-parameter -1))

(define (agent state name)
  (or (assq-ref (agents state) name) (error "Unknown agent" name)))

(define* (agent-register! state name provider #:key (cwd (getcwd)))
  (ensure-open state)
  (unless (and (symbol? name) (memq provider '(codex claude))
               (string? cwd) (file-is-directory? cwd))
    (error "Expected agent symbol, codex/claude provider and existing cwd"))
  (when (any (lambda (entry)
               (and (eq? name (assq-ref (cdr entry) 'agent)) (active? (cdr entry))))
             (turns state))
    (error "Cannot replace an agent with pending turns" name))
  (when (and (not (assq name (agents state))) (>= (length (agents state)) 64))
    (error "Agent limit reached"))
  (set-agents! state
    (acons name (copy-tree `((provider . ,provider) (cwd . ,(canonicalize-path cwd)) (session . #f)))
           (alist-delete name (agents state))))
  name)

(define* (agent-send! state name prompt #:key cause)
  (ensure-open state)
  (agent state name)
  (unless (and (string? prompt) (<= 1 (string-length prompt) 65536))
    (error "Prompt must contain 1..65536 characters"))
  (when (>= (count (lambda (entry)
                     (and (eq? name (assq-ref (cdr entry) 'agent)) (active? (cdr entry))))
                   (turns state)) 16)
    (error "Agent queue is full" name))
  (when (>= (length (turns state)) 128)
    (let ((old (find (lambda (entry) (not (active? (cdr entry)))) (reverse (turns state)))))
      (unless old (error "Turn queue is full"))
      (set-turns! state (alist-delete (car old) (turns state) eqv?))))
  (let* ((id (fresh-id! state))
         (turn (copy-tree `((id . ,id) (agent . ,name) (state . queued) (cause . ,cause)
                 (prompt . ,(string-copy prompt)) (job . #f) (spec . #f)
                 (text . #f) (error . #f) (exit-code . #f) (stderr . "")))))
    (set-turns! state (acons id turn (turns state)))
    id))

(define (turn-status state id)
  (copy-tree (filter (lambda (entry) (not (memq (car entry) '(prompt spec))))
                     (find-turn state id))))

(define* (owner-post! state text #:key (from 'owner) turn session)
  (ensure-open state)
  (unless (and (string? text) (<= (string-length text) 65536) (symbol? from)
               (or (not session) (string? session)))
    (error "Expected message text up to 65536 characters, sender symbol and optional session ID"))
  (let* ((id (fresh-id! state))
         (message `((id . ,id) (from . ,from) (text . ,(bounded text 16384)) (turn . ,turn)
                    (session . ,session))))
    (set-messages! state (take (cons message (messages state))
                              (min 256 (+ 1 (length (messages state))))))
    (when (notifier state)
      (set-notifications! state
        (take (cons message (notifications state))
              (min 256 (+ 1 (length (notifications state)))))))
    id))

(define (valid-target? target)
  (and (list? target) (= 2 (length target))
       (case (car target)
         ((session) (string? (cadr target)))
         ((provider agent topic) (symbol? (cadr target)))
         (else #f))))

(define delivery-interval (make-parameter 60))

(define delivery-argv
  (make-parameter
    (lambda (target prompt)
      (list "weft" "session-send" target prompt))))

(define* (watch! state subscriber target #:key deliver)
  (ensure-open state)
  (unless (and (symbol? subscriber) (valid-target? target))
    (error "Expected subscriber symbol and target (session \"ID\"), (provider SYM), (agent SYM) or (topic SYM)"))
  (unless (or (not deliver) (and (string? deliver) (<= 1 (string-length deliver) 256)))
    (error "Delivery target must be codex:THREAD-ID or an ACP buffer name"))
  (let* ((same? (lambda (watch) (and (eq? subscriber (car watch)) (equal? target (cadr watch)))))
         (watch `(,subscriber ,(copy-tree target) ,@(if deliver `((deliver . ,deliver)) '()))))
    (unless (or (any same? (watches state)) (< (length (watches state)) 128))
      (error "Watch limit reached"))
    (set-watches! state (cons watch (remove same? (watches state))))
    watch))

(define* (unwatch! state subscriber #:optional target)
  (set-watches! state
    (remove (lambda (watch)
              (and (eq? subscriber (car watch)) (or (not target) (equal? target (cadr watch)))))
            (watches state)))
  #t)

(define (queue-delivery! state target subscriber cursor)
  (cond
   ((find (lambda (entry) (and (equal? target (assq-ref entry 'target))
                               (not (assq-ref entry 'job))))
          (deliveries state)))
   ((>= (length (deliveries state)) 32)
    (owner-post! state (format #f "Delivery to ~a dropped: queue is full" target) #:from 'weft))
   (else
    (set-deliveries! state
      (append (deliveries state)
              (list (copy-tree `((target . ,target) (subscriber . ,subscriber)
                                 (cursor . ,cursor) (job . #f)))))))))

(define* (notify-watchers! state targets kind source text #:key (deliver? #t))
  (let ((matched (filter (lambda (watch) (member (cadr watch) targets)) (reverse (watches state)))))
    (for-each
      (lambda (subscriber)
        (let* ((id (fresh-id! state))
               (notice `((id . ,id) (subscriber . ,subscriber) (kind . ,kind)
                         (source . ,source) (text . ,(bounded text 4096)))))
          (set-notices! state (take (cons notice (notices state))
                                    (min 128 (+ 1 (length (notices state))))))
          (when deliver?
            (for-each
              (lambda (watch)
                (let ((target (assq-ref (cddr watch) 'deliver)))
                  (when (and target (eq? subscriber (car watch)) (not (equal? target source)))
                    (queue-delivery! state target subscriber (- id 1)))))
              matched))))
      (delete-duplicates (map car matched)))))

(define (delivery-prompt entry)
  (format #f "[weft] A peer you watch has news. On the trusted weft endpoint, read (notice-inbox '~a ~a) and act on it."
          (assq-ref entry 'subscriber) (assq-ref entry 'cursor)))

(define (deliveries-tick! state)
  (set-deliveries! state
    (filter
      (lambda (entry)
        (let ((job (assq-ref entry 'job)))
          (cond
            ((not job) #t)
            ;; A start interrupted after the placeholder was recorded leaves no job to poll;
            ;; polling it would throw on every tick and stall all orchestration.
            ((not (exact-integer? job))
             (owner-post! state
               (format #f "Delivery to ~a was interrupted while starting; its outcome is unknown and it was not replayed."
                       (assq-ref entry 'target))
               #:from 'weft)
             #f)
            (else
              (let ((status (job-status (manager state) job)))
                (if (or (assq-ref status 'exit-code) (assq-ref status 'signal))
                    (begin
                      (unless (equal? 0 (assq-ref status 'exit-code))
                        (owner-post! state
                          (bounded (format #f "Delivery to ~a failed: ~a" (assq-ref entry 'target)
                                           (assq-ref status 'stderr)) 4096)
                          #:from 'weft))
                      (job-forget (manager state) job)
                      #f)
                    #t))))))
      (deliveries state)))
  (for-each
    (lambda (entry)
      (let* ((target (assq-ref entry 'target))
             (last (assoc-ref (pushed state) target)))
        (when (and (not (assq-ref entry 'job))
                   (< (count (lambda (other) (assq-ref other 'job)) (deliveries state)) 2)
                   (or (not last) (>= (- (current-time) (car last)) (delivery-interval))))
          (catch #t
            (lambda ()
              (set-cdr! (assq 'job entry) 'dispatching)
              ((delivery-checkpoint state))
              (set-field! entry 'job
                (assq-ref (job-start (manager state) ((delivery-argv) target (delivery-prompt entry))
                                     #:output-limit 65536) 'id))
              (set-pushed! state (acons target (list (current-time) #t)
                                        (alist-delete target (pushed state)))))
            (lambda (key . args)
              ;; The checkpoint may have replaced the list with copies, so match by identity fields.
              (set-deliveries! state
                (remove (lambda (other)
                          (or (eq? other entry)
                              (and (equal? (assq-ref other 'target) target)
                                   (eq? (assq-ref other 'subscriber) (assq-ref entry 'subscriber))
                                   (equal? (assq-ref other 'cursor) (assq-ref entry 'cursor)))))
                        (deliveries state)))
              (owner-post! state
                (bounded (format #f "Delivery to ~a failed to start: ~s ~s" target key args) 4096)
                #:from 'weft))))))
    (deliveries state)))

(define* (notice-inbox state subscriber #:optional (after 0))
  (unless (and (symbol? subscriber) (exact-integer? after) (>= after 0))
    (error "Expected subscriber symbol and nonnegative notice cursor"))
  (copy-tree (reverse (filter (lambda (notice)
                                (and (eq? subscriber (assq-ref notice 'subscriber))
                                     (> (assq-ref notice 'id) after)))
                              (notices state)))))

(define (covers? outer inner)
  (or (string=? outer "/") (string=? outer inner) (string-prefix? (string-append outer "/") inner)))

(define (valid-holder? holder)
  (and (string? holder) (<= 3 (string-length holder) 256) (string-index holder #\:)))

(define (claim-conflict state holder path)
  (find (lambda (claim)
          (let ((other (assq-ref claim 'path)))
            (and (not (equal? holder (assq-ref claim 'holder)))
                 (not (equal? holder (assq-ref claim 'session)))
                 (or (covers? other path) (covers? path other)))))
        (current-claims state)))

(define (claim-request state request)
  (when (pair? (claims state))
    ((ownership-request)
      `(("op" . "claims-import")
        ("claims" . ,(list->vector
                       (map (lambda (claim)
                              (map (lambda (entry) (cons (symbol->string (car entry)) (cdr entry))) claim))
                            (claims state))))))
    (set-claims! state '()))
  ((ownership-request) request))

(define (current-claims state)
  (map (lambda (claim)
         (map (lambda (entry) (cons (string->symbol (car entry)) (cdr entry))) claim))
       (vector->list (assoc-ref (claim-request state '(("op" . "claims"))) "claims"))))

(define (claim-check state holder path)
  (let ((conflict (claim-conflict state holder (canonical-path path))))
    (and conflict (assq-ref conflict 'holder))))

(define* (claim! state holder paths #:key sticky?)
  (ensure-open state)
  (unless (and (valid-holder? holder) (list? paths) (<= 1 (length paths) 64))
    (error "Expected a session ID holder (provider:id) and 1..64 absolute paths"))
  (let ((wanted (delete-duplicates (map canonical-path paths))))
    (claim-request state `(("op" . "claim") ("holder" . ,holder)
                           ("paths" . ,(list->vector wanted)) ("sticky" . ,(and sticky? #t))))
    wanted))

(define* (claim-release! state holder #:optional paths #:key (only-transient? #f))
  (unless only-transient?
    (vector->list
      (assoc-ref (claim-request state
                   `(("op" . "claim-release") ("holder" . ,holder)
                     ,@(if paths `(("paths" . ,(list->vector (map canonical-path paths)))) '())))
                 "paths"))))

(define (turn-finished! state provider session text)
  (ensure-open state)
  (unless (and (symbol? provider) (or (not session) (string? session)) (string? text))
    (error "Expected provider symbol, session ID string or #f, and text"))
  (let* ((id (owner-post! state text #:from provider #:session session))
         (mark (and session (assoc-ref (pushed state) session)))
         ;; A session's first finish after a push answers it; pushing that onward
         ;; lets two sessions that watch each other ping-pong.
         (reply? (and mark (cadr mark))))
    (when reply?
      (set-pushed! state (acons session (list (car mark) #f) (alist-delete session (pushed state)))))
    (notify-watchers! state (cons `(provider ,provider) (if session `((session ,session)) '()))
                      'turn-finished (or session provider) text #:deliver? (not reply?))
    id))

(define (finish! state turn status text error)
  (set-field! turn 'state status)
  (set-field! turn 'text (and text (bounded text 16384)))
  (set-field! turn 'error (and error (bounded error 4096)))
  (set-field! turn 'prompt #f)
  (set-field! turn 'spec #f)
  (let ((summary (or (assq-ref turn 'error) (assq-ref turn 'text) (symbol->string status))))
    (owner-post! state summary #:from (assq-ref turn 'agent) #:turn (assq-ref turn 'id))
    (notify-watchers! state `((agent ,(assq-ref turn 'agent))) 'turn-finished
                      (assq-ref turn 'agent) summary)))

(define (turn-cancel! state id)
  (let ((turn (find-turn state id)))
    (case (assq-ref turn 'state)
      ((queued) (finish! state turn 'cancelled #f "Turn cancelled"))
      ((running cancelling)
       (set-field! turn 'state 'cancelling)
       (catch #t
         (lambda () (job-cancel (manager state) (assq-ref turn 'job)))
         (lambda (key . args)
           (finish! state turn 'failed #f
                    (bounded (format #f "Job cancellation failed: ~s ~s" key args) 4096))))))
    (turn-status state id)))

(define* (event-emit! state topic payload #:key (source 'local) key)
  (ensure-open state)
  (when (>= (current-event-depth) 8) (error "Event cascade exceeded eight hops"))
  (unless (and (symbol? topic) (symbol? source)
               (<= (string-length (object->string payload)) 65536)
               (or (not key) (and (string? key) (<= (string-length key) 256))))
    (error "Invalid topic/source, payload exceeds 64 KiB, or key exceeds 256 characters"))
  (let* ((dedup-key (and key (list source key)))
         (existing (and key (assoc-ref (seen state) dedup-key))))
    (or existing
        (begin
          ;; Reserve space for the current batch's unfinished subscribers.
          (when (>= (length (events state)) (if (< (current-event-depth) 0) 128 124))
            (error "Event queue is full"))
          (let ((id (fresh-id! state)))
            (set-events! state
              (append (events state)
                      (list `((id . ,id) (topic . ,topic) (payload . ,(copy-tree payload))
                              (source . ,source) (depth . ,(+ 1 (current-event-depth)))))))
            (notify-watchers! state `((topic ,topic)) 'event topic
                              (bounded (object->string payload) 4096))
            (when key
              (set-seen! state
                (take (acons dedup-key id (seen state))
                      (min 256 (+ 1 (length (seen state)))))))
            id)))))

(define (event-on! state name topic command)
  (unless (and (symbol? name) (symbol? topic) (symbol? command))
    (error "Hook name, topic and command must be symbols"))
  (when (and (not (assq name (hooks state))) (>= (length (hooks state)) 128))
    (error "Hook limit reached"))
  (set-hooks! state (acons name (cons topic command) (alist-delete name (hooks state))))
  name)

(define (invoke state command argument)
  (call-with-deadline
    1
    (lambda ()
      (let ((procedure (module-ref (workspace-module state) command)))
        (unless (procedure? procedure) (error "Command is not a procedure" command))
        (let ((dispatch (module-ref (workspace-module state) 'command-invoke #f)))
          (if dispatch (dispatch command argument) (procedure argument)))))
    (lambda () (error "Command exceeded one second" command))))

(define (hook-failed! state name key args)
  (let ((count (+ 1 (or (assq-ref (hook-failures state) name) 0))))
    (if (< count hook-failure-limit)
        (begin
          (set-hook-failures! state (acons name count (alist-delete name (hook-failures state))))
          (owner-post! state (bounded (format #f "Hook ~a failed: ~s ~s" name key args) 4096) #:from 'weft))
        (begin
          (set-hook-failures! state (alist-delete name (hook-failures state)))
          (set-hooks! state (alist-delete name (hooks state)))
          (owner-post! state
            (bounded (format #f "Hook ~a removed after ~a consecutive failures; last: ~s ~s"
                             name count key args) 4096)
            #:from 'weft)))))

(define (dispatch-event! state event)
  (let ((pending (if (assq 'pending event)
                     (assq-ref event 'pending)
                     (map car (filter (lambda (hook) (eq? (assq-ref event 'topic) (cadr hook)))
                                      (reverse (hooks state)))))))
    (when (pair? pending)
      (let ((hook (assq (car pending) (hooks state))))
        (when (and hook (eq? (cadr hook) (assq-ref event 'topic)))
          (catch #t
            (lambda ()
              (parameterize ((current-event-depth (assq-ref event 'depth)))
                (invoke state (cddr hook) (copy-tree event)))
              (set-hook-failures! state (alist-delete (car hook) (hook-failures state))))
            (lambda (key . args)
              (hook-failed! state (car hook) key args)))))
      (when (pair? (cdr pending))
        (set-events! state
          (append (events state)
                  (list (acons 'pending (cdr pending) (alist-delete 'pending event)))))))))

(define (collect-known-turn! state turn)
  (let* ((id (assq-ref turn 'job))
         (status (job-status (manager state) id)))
    (when (or (assq-ref status 'exit-code) (assq-ref status 'signal))
      (set-field! turn 'exit-code (assq-ref status 'exit-code))
      (set-field! turn 'stderr (bounded (assq-ref status 'stderr) 4096))
      (if (eq? (assq-ref turn 'state) 'cancelling)
          (finish! state turn 'cancelled #f "Turn cancelled")
          (catch #t
            (lambda ()
              (let* ((result (provider-result (assq-ref turn 'spec) status))
                     (error (assq-ref result 'error))
                     (session (assq-ref result 'session)))
                (when (and session (not error))
                  (set-field! (agent state (assq-ref turn 'agent)) 'session session))
                (finish! state turn (if error 'failed 'completed)
                         (assq-ref result 'text) error)))
            (lambda (key . args)
              (finish! state turn 'failed #f
                       (bounded (format #f "Provider result failed: ~s ~s" key args) 4096)))))
      (job-forget (manager state) id))))

(define (collect-turn! state turn)
  (catch #t
    (lambda () (collect-known-turn! state turn))
    (lambda (key . args)
      (finish! state turn 'failed #f
               (bounded (format #f "Job collection failed: ~s ~s" key args) 4096)))))

(define (start-turn! state turn)
  (catch #t
    (lambda ()
      (let* ((config (agent state (assq-ref turn 'agent)))
             (spec (provider-start-spec (assq-ref config 'provider)
                      (assq-ref turn 'prompt) (assq-ref config 'cwd)
                      (assq-ref config 'session)))
             (job (job-start (manager state) (assq-ref spec 'argv)
                    #:cwd (assq-ref spec 'cwd) #:stdin (assq-ref spec 'stdin)
                    #:output-limit (assq-ref spec 'capture-limit))))
        (set-field! turn 'spec spec)
        (set-field! turn 'job (assq-ref job 'id))
        (set-field! turn 'state 'running)))
    (lambda (key . args)
      (finish! state turn 'failed #f
               (bounded (format #f "Provider start failed: ~s ~s" key args) 4096)))))

(define (ownership-tick! state)
  (when (any (lambda (watch) (equal? (cadr watch) '(topic resource-released))) (watches state))
    (catch #t
      (lambda ()
        (let ((events (assoc-ref (parameterize ((ownership-seconds 2))
                                   (claim-request state `(("op" . "ownership-events")
                                                          ("after" . ,(ownership-cursor state)))))
                                 "events")))
          (for-each
            (lambda (event)
              (event-emit! state 'resource-released
                           `((kind . path) (holder . ,(vector-ref event 1)) (paths . (,(vector-ref event 2))))
                           #:source 'weft)
              (set-ownership-cursor! state (vector-ref event 0)))
            (vector->list events))))
      (lambda _ #f))))

(define (orchestration-tick! state)
  "Dispatch a bounded batch on the serialized workspace executor."
  (unless (closed? state)
    (ownership-tick! state)
    (for-each (lambda (entry)
                (when (memq (assq-ref (cdr entry) 'state) '(running cancelling))
                  (collect-turn! state (cdr entry))))
              (reverse (turns state)))
    (deliveries-tick! state)
    (let ((batch (take (events state) (min 4 (length (events state))))))
      (set-events! state (drop (events state) (length batch)))
      (for-each (lambda (event) (dispatch-event! state event)) batch))
    (for-each
      (lambda (entry)
        (let ((turn (cdr entry)))
          (when (and (eq? (assq-ref turn 'state) 'queued)
                     (< (count (lambda (pair)
                                 (memq (assq-ref (cdr pair) 'state) '(running cancelling)))
                               (turns state)) 4)
                     (not (any (lambda (pair)
                                 (and (memq (assq-ref (cdr pair) 'state) '(running cancelling))
                                      (eq? (assq-ref turn 'agent) (assq-ref (cdr pair) 'agent))))
                               (turns state))))
            (start-turn! state turn))))
      (reverse (turns state)))
    (let ((pending (take-right (notifications state) (min 1 (length (notifications state))))))
      (set-notifications! state (drop-right (notifications state) (length pending)))
      (for-each
        (lambda (message)
          (when (notifier state)
            (catch #t
              (lambda () (invoke state (notifier state) (copy-tree message)))
              (lambda (key . args)
                (let ((command (notifier state)))
                  (set-notifier! state #f)
                  (owner-post! state
                    (bounded (format #f "Notification ~a disabled: ~s ~s" command key args) 4096)
                    #:from 'weft))))))
        (reverse pending))))
  #t)

(define (orchestration-close! state)
  (unless (closed? state)
    (for-each (lambda (entry)
                (when (active? (cdr entry)) (turn-cancel! state (car entry))))
              (turns state))
    (set-events! state '())
    (set-notifications! state '())
    (set-closed! state #t))
  #t)

(define (orchestration-snapshot state)
  (copy-tree `((next . ,(next-id state)) (agents . ,(agents state))
               (turns . ,(turns state)) (seen . ,(seen state))
               (messages . ,(messages state)) (hooks . ,(hooks state))
               (commands . ,(commands state)) (watches . ,(watches state))
               (notices . ,(notices state)) (claims . ,(claims state))
               (ownership-cursor . ,(ownership-cursor state))
               (deliveries . ,(deliveries state)) (pushed . ,(pushed state)))))

(define (orchestration-restore! state snapshot)
  (set-next-id! state (assq-ref snapshot 'next))
  (set-agents! state (assq-ref snapshot 'agents))
  (set-turns! state (assq-ref snapshot 'turns))
  (set-seen! state (assq-ref snapshot 'seen))
  (set-messages! state (assq-ref snapshot 'messages))
  (set-hooks! state (or (assq-ref snapshot 'hooks) '()))
  (set-commands! state (or (assq-ref snapshot 'commands) '()))
  (set-watches! state (or (assq-ref snapshot 'watches) '()))
  (set-notices! state (or (assq-ref snapshot 'notices) '()))
  (set-claims! state (or (assq-ref snapshot 'claims) '()))
  (set-ownership-cursor! state (or (assq-ref snapshot 'ownership-cursor) 0))
  (set-pushed! state (or (assq-ref snapshot 'pushed) '()))
  (set-deliveries! state
    (filter (lambda (entry)
              (if (assq-ref entry 'job)
                  (begin
                    (owner-post! state
                      (format #f "Delivery to ~a was interrupted; its outcome is unknown and it was not replayed."
                              (assq-ref entry 'target)) #:from 'weft)
                    #f)
                  #t))
            (or (assq-ref snapshot 'deliveries) '())))
  (for-each
    (lambda (entry)
      (when (active? (cdr entry))
        (finish! state (cdr entry) 'interrupted #f
                 "Workspace restarted; turn was not replayed")))
    (turns state)))

(define (install-orchestration-bindings! state)
  (define (bind name procedure) (module-define! (workspace-module state) name procedure))
  (bind 'agent-register! (lambda* (name provider #:key (cwd (getcwd)))
                          (agent-register! state name provider #:cwd cwd)))
  (bind 'agent-list (lambda () (copy-tree (agents state))))
  (bind 'agent-send! (lambda* (name prompt #:key cause)
                      (agent-send! state name prompt #:cause cause)))
  (bind 'turn-status (lambda (id) (turn-status state id)))
  (bind 'turn-list (lambda () (map (lambda (entry) (turn-status state (car entry)))
                                 (reverse (turns state)))))
  (bind 'turn-cancel! (lambda (id) (turn-cancel! state id)))
  (bind 'event-emit! (lambda* (topic payload #:key (source 'local) key)
                      (event-emit! state topic payload #:source source #:key key)))
  (bind 'event-on! (lambda (name topic command) (event-on! state name topic command)))
  (bind 'event-off! (lambda (name)
                     (set-hooks! state (alist-delete name (hooks state))) #t))
  (bind 'event-hooks (lambda () (copy-tree (hooks state))))
  (bind 'watch! (lambda* (subscriber target #:key deliver)
                  (watch! state subscriber target #:deliver deliver)))
  (bind 'delivery-list (lambda () (copy-tree (deliveries state))))
  (bind 'claim! (lambda* (holder paths #:key sticky) (claim! state holder paths #:sticky? sticky)))
  (bind 'claim-release! (lambda* (holder #:optional paths) (claim-release! state holder paths)))
  (bind 'claim-check (lambda (holder path) (claim-check state holder path)))
  (bind 'claim-list (lambda () (current-claims state)))
  (bind 'unwatch! (lambda* (subscriber #:optional target) (unwatch! state subscriber target)))
  (bind 'watch-list (lambda () (copy-tree (reverse (watches state)))))
  (bind 'notice-inbox (lambda* (subscriber #:optional (after 0))
                       (notice-inbox state subscriber after)))
  (bind 'turn-finished! (lambda (provider session text)
                         (turn-finished! state provider session text)))
  (bind 'owner-post! (lambda* (text #:key (from 'owner))
                      (owner-post! state text #:from from)))
  (bind 'owner-messages (lambda* (#:optional (after 0))
                         (copy-tree (reverse (filter (lambda (message) (> (assq-ref message 'id) after))
                                                     (messages state))))))
  (bind 'owner-notify! (lambda (command)
                        (unless (or (not command) (symbol? command))
                          (error "Expected command symbol or #f"))
                        (set-notifier! state command) command))
  (bind 'command-register! (lambda (name procedure)
                            (unless (and (symbol? name) (procedure? procedure))
                              (error "Expected symbol and procedure"))
                            (bind name procedure)
                            (set-commands! state (cons name (delq name (commands state)))) name))
  (bind 'command-list (lambda () (list-copy (commands state))))
  (bind 'command-remove! (lambda (name)
                          (when (memq name (commands state))
                            (module-remove! (workspace-module state) name)
                            (set-commands! state (delq name (commands state)))) #t))
  (bind 'orchestration-state
    (lambda () `((agents . ,(length (agents state))) (turns . ,(length (turns state)))
                 (queued-events . ,(length (events state))) (messages . ,(length (messages state)))
                 (watches . ,(length (watches state)))
                 (persistence . ,(let ((inspect (module-ref (workspace-module state) 'workspace-state #f)))
                                   (if inspect (assq-ref (inspect) 'persistence) 'process)))
                 (dedup-window . 256) (concurrency . 4)))))
