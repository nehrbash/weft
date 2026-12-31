(define-module (weft guide)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-13)
  #:use-module (ice-9 match)
  #:export (make-guide guide-seal! guide-rebound! guide-scope! guide-functions guide-describe))

;; (NAME SIGNATURE DOCUMENTATION) per public binding; listing is filtered by what is
;; actually bound. tests/guide.scm fails when a bound public name has no row.
(define function-docs
  '((advice-add! "(advice-add! NAME TARGET KIND COMMAND)"
     "Register advice NAME on TARGET (workspace-evaluate, workspace-tick or a command symbol) as before, after or around the command symbol COMMAND. Replaces advice of the same name; at most 128.")
    (advice-list "(advice-list)" "List advice entries as (name target kind command).")
    (advice-remove! "(advice-remove! NAME)" "Remove advice NAME; returns #t.")
    (agent-list "(agent-list)" "List registered agents.")
    (agent-register! "(agent-register! NAME PROVIDER #:key cwd)"
     "Register agent NAME for provider codex or claude, optionally with a working directory.")
    (agent-send! "(agent-send! NAME PROMPT #:key cause)"
     "Start or queue a FUTURE turn for agent NAME; not an in-turn message. Use message-post! for routine peer communication.")
    (claim! "(claim! HOLDER PATHS #:key sticky)"
     "Claim absolute PATHS so others' edits are refused. Claims end with the owning turn unless sticky.")
    (claim-check "(claim-check HOLDER PATH)" "Return the other holder of PATH, or #f.")
    (claim-list "(claim-list)" "List current claims.")
    (claim-release! "(claim-release! HOLDER [PATHS])" "Release HOLDER's claims, or only PATHS.")
    (command-invoke "(command-invoke NAME . ARGUMENTS)" "Call the live command NAME through any registered advice.")
    (command-list "(command-list)" "List registered commands.")
    (command-register! "(command-register! NAME PROCEDURE)"
     "Register PROCEDURE as command NAME. Save its definition explicitly for restart recovery.")
    (commit-owner "(commit-owner REPO REV)"
     "Return the Claude or Codex session that made commit REV in REPO, its status, name and cwd. `weft git-hook post-commit` records the session in refs/notes/agents.")
    (advice-dormant "(advice-dormant)"
     "List stored advice whose handler no longer resolves, each with the reason; remove one with advice-remove!.")
    (abort-to-prompt "(abort-to-prompt TAG . VALUES)"
     "Abort to the prompt TAG. Inside shared-call the values are copied and must be plain data.")
    (abort-to-prompt* "(abort-to-prompt* TAG VALUES)"
     "Abort to the prompt TAG with the list VALUES. Inside shared-call the values are copied and must be plain data.")
    (command-remove! "(command-remove! NAME)" "Remove command NAME.")
    (delivery-list "(delivery-list)" "List queued watch deliveries.")
    (effect-list "(effect-list #:key before)"
     "Page your own effect proposals, newest first, 32 at a time; pass #:before ID for older ones.")
    (effect-propose! "(effect-propose! TYPE PAYLOAD)"
     "Propose notify, write-file, run or session-send for owner review. A proposal is not permission and never runs by itself; it needs a verified participant credential, and (whoami) says whether yours is verified and why not.")
    (effect-status "(effect-status ID)"
     "Return your retained proposal ID: state, times and a receipt preview of up to 1024 characters.")
    (elisp-string "(elisp-string TEXT)" "Return TEXT as an Elisp string literal.")
    (emacs-eval "(emacs-eval FORM #:key timeout purpose)" "Evaluate Elisp FORM in the user's Emacs through the serialized queue.")
    (emacs-status "(emacs-status)" "Report Emacs reachability, calls, the last error and unsaved file buffers.")
    (event-emit! "(event-emit! TOPIC PAYLOAD #:key source key)" "Queue PAYLOAD on TOPIC for registered hooks.")
    (event-hooks "(event-hooks)" "List event hooks.")
    (event-off! "(event-off! NAME)" "Remove event hook NAME.")
    (event-on! "(event-on! NAME TOPIC COMMAND)" "Register hook NAME that invokes command symbol COMMAND for TOPIC.")
    (forget! "(forget! NAME)"
     "Unbind NAME in your own namespace for new lookups only; code that already resolved it keeps working. Withdraws NAME if you shared it.")
    (job-cancel "(job-cancel ID)" "Stop job ID.")
    (job-forget "(job-forget ID)" "Remove a completed job.")
    (job-list "(job-list)" "List jobs.")
    (job-start "(job-start ARGV #:key cwd stdin output-limit)" "Start a process from the ARGV list.")
    (job-status "(job-status ID)" "Inspect job ID.")
    (job-wait "(job-wait ID [SECONDS])" "Wait for job ID, for 1 second by default.")
    (background "(background EXPR ...)"
     "Run EXPR on its own thread with no time limit and return a task ID at once. See (workspace-help 'tasks).")
    (definition-source "(definition-source NAME)"
     "The text of the last top-level definition of NAME evaluated since Weft started, with the comments above it, or #f.")
    (on-evaluator "(on-evaluator THUNK)"
     "From a task, call THUNK between evaluations, so a read and a write of shared state cannot interleave with another session.")
    (task-cancel "(task-cancel ID)" "Stop task ID. A subprocess it is waiting for ends first.")
    (task-forget "(task-forget ID)" "Remove finished task ID.")
    (task-list "(task-list)" "Every retained task's ID, state, age and label, newest first.")
    (task-start "(task-start THUNK-OR-SOURCE #:key label)"
     "Run a procedure, or Scheme source text whose definitions persist, on its own thread and return a task ID.")
    (task-status "(task-status ID)" "Task ID's state, value and printed output so far.")
    (message-inbox "(message-inbox RECIPIENT [AFTER])"
     "Return (id sender text) entries for RECIPIENT after cursor AFTER. Read once and return; wait outside evaluate.")
    (message-post! "(message-post! FROM TO TEXT)"
     "Post TEXT (1..4096 characters) from symbol FROM to symbol TO. Adds a peer message without starting a turn.")
    (notice-inbox "(notice-inbox SUBSCRIBER [AFTER])" "Return watch notices for SUBSCRIBER after cursor AFTER.")
    (orchestration-state "(orchestration-state)" "Summarize agents, turns, queued events, messages and watches.")
    (owner-messages "(owner-messages [AFTER])" "Read the owner inbox after cursor AFTER.")
    (owner-notify! "(owner-notify! COMMAND)" "Configure the owner delivery callback command.")
    (owner-post! "(owner-post! TEXT #:key from)" "Add an attributed message to the owner inbox.")
    (saved-cas! "(saved-cas! NAME EXPECTED REPLACEMENT)"
     "Atomically replace an existing saved value only if it is equal? to EXPECTED; returns #t or #f. Re-read on conflict.")
    (saved-define! "(saved-define! NAME EXPRESSION)"
     "Evaluate the quoted EXPRESSION, bind NAME to it and re-evaluate it on recovery. Keep it free of external effects. A docstring in a lambda survives restart.")
    (saved-list "(saved-list)" "List saved definitions.")
    (saved-ref "(saved-ref NAME [FALLBACK])" "Read saved value NAME, returning FALLBACK (default #f) when absent.")
    (saved-remove! "(saved-remove! NAME)" "Stop restoring saved definition NAME.")
    (saved-set! "(saved-set! NAME VALUE)" "Persist data VALUE under NAME.")
    (session-changes "(session-changes [CURSOR] #:key provider status fields)"
     "Return changed, removed, cursor and warnings since CURSOR; omit an expired cursor for a fresh baseline.")
    (session-list "(session-list #:key provider status fields)" "List native Claude and Codex sessions and warnings.")
    (session-ref "(session-ref ID #:key fields)" "Read one session with bounded excerpts.")
    (share! "(share! NAME)"
     "Publish your procedure NAME, which needs a docstring, for other participants as OWNER/NAME. At most 32 per participant. Others call it with shared-call; it cannot call Weft write APIs and returns plain data. Mutable Scheme state is not isolated.")
    (shared-call "(shared-call OWNER/NAME . ARGUMENTS)"
     "Call a shared function with copied plain-data arguments. Weft write APIs for effects, stage, saved values, zones, messages and advice refuse during the call; the result must be one plain data value. Closures and mutable legacy values may still change in memory. Bare-binding mutations are ephemeral; saved expressions restore on restart.")
    (sleep "(sleep SECONDS)" "Refused: the shared evaluator is serialized. Wait outside evaluate so peers can write.")
    (stage-acquire! "(stage-acquire!)" "Request the driving lease when the stage is unlocked; read the epoch from (stage-control) next call.")
    (stage-ask! "(stage-ask! ID QUESTION [OPTIONS])" "Open an owner decision; read it with (stage-decision ID).")
    (stage-cancel! "(stage-cancel! ID)" "Cancel your pending decision ID.")
    (stage-connect! "(stage-connect! EPOCH ROUTE FROM-ZONE FROM-PORT TO-ZONE TO-PORT)"
     "Wire an output port to an input port; needs the driving lease at EPOCH.")
    (stage-control "(stage-control)" "Return lock, driver and lease epoch.")
    (stage-decision "(stage-decision ID)" "Return decision ID with its state and answer.")
    (stage-disconnect! "(stage-disconnect! EPOCH ROUTE)" "Remove ROUTE; needs the driving lease at EPOCH.")
    (stage-emit! "(stage-emit! ZONE PORT VALUE [EXPECTED-REVISION])"
     "Emit VALUE on a zone output port as its writer, without the driving lease. Delivery is one hop and atomic; a stale EXPECTED-REVISION is refused.")
    (stage-kinds "(stage-kinds)" "List zone kinds with schema, ports and support status.")
    (stage-layout! "(stage-layout! EPOCH ENTRIES)" "Arrange zones as ((id x y width height) ...); needs the driving lease at EPOCH.")
    (stage-look "(stage-look ID)" "Return zone ID with the owner's actual render report and errors.")
    (stage-credential "(stage-credential)"
     "Return #t when this connection is a verified participant that may write the stage, else #f. Cheap guard before stage writes; (whoami) says why not.")
    (stage-follow! "(stage-follow! ID KIND SAVED-NAME #:key access)"
     "Keep zone ID published from saved value SAVED-NAME; every later saved-set! of it, by anyone, republishes it under your authority. Needs a verified participant and an existing saved name; the isolated workspace only.")
    (stage-follows "(stage-follows)" "List the zones kept published from saved values: zone, kind, saved name and binder.")
    (stage-patch-rows! "(stage-patch-rows! ID #:key upserts deletes)"
     "Upsert full rows and delete rows by key value in table zone ID; the selection stays on its key. The table needs a unique key column.")
    (stage-publish! "(stage-publish! ID KIND DATA #:key access)"
     "Publish a typed zone; ACCESS 'shared lets others replace it. See (stage-kinds) for kinds and data shapes.")
    (stage-release! "(stage-release!)" "Release the driving lease.")
    (stage-remove! "(stage-remove! ID)" "Remove zone ID.")
    (stage-snapshot "(stage-snapshot)" "Read the whole stage: zones, routes, layout, control and decisions.")
    (stage-unfollow! "(stage-unfollow! ID)" "Stop republishing zone ID from its saved value; only its binder or the owner may.")
    (tool-call "(tool-call NAME ARGUMENTS)" "Invoke tool NAME as MCP would.")
    (view-press! "(view-press! ID KEY)"
     "Press the node at KEY of view zone ID as the owner's click would, to try it out. Returns the string the action is or returns, else #f. Keys are in (stage-look ID).")
    (view-show! "(view-show! ID '(DEFINITION ...) 'EXPRESSION #:key access)"
     "Show an interactive panel in view zone ID, drawn by EXPRESSION with the components in DEFINITIONS, and keep its state when shown again. See (workspace-help 'views).")
    (view-update! "(view-update! ID 'EXPRESSION)" "Draw view zone ID again from EXPRESSION, such as new data, with the components it has.")
    (tool-define! "(tool-define! NAME DESCRIPTION PROCEDURE #:key properties required)"
     "Expose PROCEDURE as a typed MCP tool beside evaluate.")
    (tool-list "(tool-list)" "List defined tools.")
    (tool-remove! "(tool-remove! NAME)" "Remove tool NAME.")
    (turn-cancel! "(turn-cancel! ID)" "Cancel turn ID.")
    (turn-finished! "(turn-finished! PROVIDER SESSION TEXT)" "Record that a provider session finished a turn.")
    (turn-list "(turn-list)" "List turns with their status.")
    (turn-status "(turn-status ID)" "Inspect turn ID.")
    (unshare! "(unshare! NAME)" "Withdraw your shared function NAME.")
    (unwatch! "(unwatch! SUBSCRIBER [TARGET])" "Stop SUBSCRIBER's watch on TARGET, or all of its watches.")
    (usleep "(usleep MICROSECONDS)" "Refused: the shared evaluator is serialized. Wait outside evaluate so peers can write.")
    (watch! "(watch! SUBSCRIBER TARGET #:key deliver)"
     "Subscribe to a peer: TARGET is (session ID), (provider NAME), (agent NAME) or (topic SYM).")
    (watch-list "(watch-list)" "List watches.")
    (whoami "(whoami)"
     "Report whether this connection is a verified participant: verified, participant, session, credential-id, provider and a reason when not. Check it before writing; use the weft-workspace server, not the plugin_mcp copy, in hosted sessions.")
    (workspace-describe "(workspace-describe NAME)"
     "Describe one bound name, given as a symbol or string: origin, kind, signature, arity and documentation, never its value. Origin built-in, weft, user-defined or redefined says what the binding is now, not who defined it.")
    (workspace-functions "(workspace-functions #:key prefix after limit)"
     "List Weft, user-defined and redefined bindings, sorted by name, without values. PREFIX (at most 64 characters) filters; LIMIT is 1..128 (default 64). When remaining is positive, pass the returned next as AFTER for the following page.")
    (workspace-help "(workspace-help [TOPIC])" "Return all help topics, or one topic's text.")
    (workspace-state "(workspace-state)" "Return workspace generation, persistence and authority.")
    (zone-list "(zone-list)" "List legacy zones.")
    (zone-ref "(zone-ref NAME [FALLBACK])" "Read legacy zone NAME data, returning FALLBACK when absent.")
    (zone-remove! "(zone-remove! NAME)" "Remove legacy zone NAME.")
    (zone-set! "(zone-set! NAME TYPE DATA)"
     "Publish a legacy zone of TYPE text, table, metric or wiring. Text, table and metric also appear on the stage; wiring stays legacy-only.")))

(define-record-type <guide>
  (%make-guide module baseline scope shared quarantined)
  guide?
  (module guide-module)
  (baseline guide-baseline set-guide-baseline!)
  (scope guide-scope-thunk set-guide-scope-thunk!)
  (shared guide-shared-thunk set-guide-shared-thunk!)
  (quarantined guide-quarantined-thunk set-guide-quarantined-thunk!))

(define max-name 128)
(define max-prefix 64)
(define default-limit 64)
(define max-limit 128)
(define max-documentation 2048)
(define max-summary 120)
;; Below the evaluator's 16000-character result cap, leaving room for the page header.
(define page-budget 12000)

(define (make-guide module) (%make-guide module #f #f #f #f))

;; SCOPE returns (caller-module legacy-module); SHARED returns (symbol procedure doc owner name first-shared-at) entries.
(define (guide-scope! guide scope shared quarantined)
  (set-guide-scope-thunk! guide scope)
  (set-guide-shared-thunk! guide shared)
  (set-guide-quarantined-thunk! guide quarantined))

(define (scopes guide) (if (guide-scope-thunk guide) ((guide-scope-thunk guide)) '()))
(define (shared-entries guide) (if (guide-shared-thunk guide) ((guide-shared-thunk guide)) '()))
(define (quarantined-entries guide) (if (guide-quarantined-thunk guide) ((guide-quarantined-thunk guide)) '()))

(define (own-variables module)
  (hash-fold (lambda (name variable result) (acons name variable result)) '() (module-obarray module)))

(define (public-name? name)
  (and (symbol? name) (not (string-prefix? "%" (symbol->string name)))))

(define (bound? variable) (and variable (variable-bound? variable)))

(define (value-of variable) (and (bound? variable) (variable-ref variable)))

;; Documentation attaches here so the stock procedure-documentation works in the sandbox.
(define (attach-documentation! module only)
  (for-each
    (match-lambda
      ((name signature documentation)
       (let ((variable (module-local-variable module name)))
         (when (and (or (not only) (memq name only)) (bound? variable) (procedure? (variable-ref variable))
                    (not (procedure-documentation (variable-ref variable))))
           (catch #t
             (lambda () (set-procedure-property! (variable-ref variable) 'documentation
                                                 (string-append signature "\n" documentation)))
             (lambda _ #f))))))
    function-docs))

;; The baseline decides what counts as redefined later, so seal once everything is installed.
(define (guide-seal! guide)
  (let ((module (guide-module guide)) (baseline (make-hash-table)))
    (attach-documentation! module #f)
    (for-each (lambda (entry)
                (when (bound? (cdr entry))
                  (hashq-set! baseline (car entry) (variable-ref (cdr entry)))))
              (own-variables module))
    (set-guide-baseline! guide baseline)))

;; Refresh only host-rebound names so user redefinitions retain their origin.
(define (guide-rebound! guide names)
  (let ((module (guide-module guide)))
    (attach-documentation! module names)
    (for-each (lambda (name)
                (let ((variable (module-local-variable module name)))
                  (when (bound? variable)
                    (hashq-set! (guide-baseline guide) name (variable-ref variable)))))
              names)))

(define (inherited-variable module name)
  (find (lambda (use) (module-variable use name)) (module-uses module)))

(define (lookup module name)
  "Return the variable for NAME in MODULE or its uses, plus whether it is MODULE's own."
  (let ((own (module-local-variable module name)))
    (if own
        (values own #t)
        (let ((used (inherited-variable module name)))
          (values (and used (module-variable used name)) #f)))))

(define (documented-row name)
  (assq name function-docs))

(define (origin guide name own?)
  "One of built-in, weft, user-defined or redefined, from the binding's value now."
  (let* ((module (guide-module guide))
         (baseline (guide-baseline guide))
         (variable (module-local-variable module name))
         (row (documented-row name))
         (original (hashq-ref baseline name 'none)))
    (cond ((not own?) 'built-in)
          ((eq? original 'none)
           (if (inherited-variable module name) 'redefined 'user-defined))
          ((eq? original (value-of variable)) (if row 'weft 'built-in))
          (else 'redefined))))

(define (kind-of value)
  (cond ((procedure? value) 'procedure) ((macro? value) 'syntax) (else 'variable)))

(define (first-line text)
  (let* ((line (car (string-split text #\newline))))
    (if (> (string-length line) max-summary) (string-take line max-summary) line)))

(define (documentation-of value)
  (and (procedure? value)
       (let ((text (procedure-documentation value))) (and (string? text) text))))

(define (summary-of name origin-kind value)
  (let ((row (documented-row name)))
    (cond ((and row (eq? origin-kind 'weft)) (first-line (caddr row)))
          ((documentation-of value) => first-line)
          (else #f))))

(define (base-listed-names guide)
  (let ((module (guide-module guide)))
    (filter-map
      (lambda (entry)
        (let ((name (car entry)))
          (and (public-name? name) (bound? (cdr entry))
               (let ((kind (origin guide name #t)))
                 (and (not (eq? kind 'built-in)) (cons name kind))))))
      (own-variables module))))

(define (local-bound module name)
  (let ((variable (module-local-variable module name)))
    (and (bound? variable) variable)))

;; Resolution order is the caller's module, then the legacy namespace, then shared functions, then the base.
(define (resolve guide name)
  (let ((scope (scopes guide)))
    (cond ((and (pair? scope) (local-bound (car scope) name))
           => (lambda (variable) (values variable 'caller)))
          ((and (pair? scope) (local-bound (cadr scope) name))
           => (lambda (variable) (values variable 'legacy)))
          ((assq name (shared-entries guide))
           => (lambda (entry) (values (make-variable (cadr entry)) 'shared)))
          (else (call-with-values (lambda () (lookup (guide-module guide) name))
                  (lambda (variable own?) (values variable (if own? 'base 'inherited))))))))

(define (origin* guide name level)
  (let ((scope (scopes guide)))
    (case level
      ((caller) (if (or (local-bound (cadr scope) name)
                                    (let ((variable (module-variable (guide-module guide) name))) (bound? variable)))
                                'redefined 'user-defined))
      ((legacy) 'saved)
      ((shared) 'shared)
      ((base) (origin guide name #t))
      (else 'built-in))))

(define (variable-of guide name)
  (call-with-values (lambda () (resolve guide name)) (lambda (variable level) variable)))

(define (listed-names guide)
  (let ((table (make-hash-table)) (scope (scopes guide)))
    (for-each (lambda (pair) (hashq-set! table (car pair) (cdr pair))) (base-listed-names guide))
    (when (pair? scope)
      (for-each (lambda (entry)
                  (when (and (public-name? (car entry)) (bound? (cdr entry)))
                    (hashq-set! table (car entry) 'saved)))
                (own-variables (cadr scope)))
      (unless (eq? (car scope) (guide-module guide))
        (for-each (lambda (entry)
                    (when (and (public-name? (car entry)) (bound? (cdr entry)))
                      (hashq-set! table (car entry) (origin* guide (car entry) 'caller))))
                  (own-variables (car scope)))))
    (for-each (lambda (entry) (hashq-set! table (car entry) 'shared)) (shared-entries guide))
    (hash-map->list cons table)))

(define (as-name x who)
  (let ((text (cond ((symbol? x) (symbol->string x)) ((string? x) x) (else #f))))
    (unless (and text (<= 1 (string-length text) max-name))
      (error (string-append who ": expected a name of 1.." (number->string max-name) " characters")))
    (string->symbol text)))

(define (printed-size datum) (string-length (call-with-output-string (lambda (port) (write datum port)))))

(define* (guide-functions guide #:key prefix after limit)
  (let* ((prefix (cond ((not prefix) "")
                       ((symbol? prefix) (symbol->string prefix))
                       ((string? prefix) prefix)
                       (else (error "workspace-functions: prefix must be a string or symbol"))))
         (limit (cond ((not limit) default-limit)
                      ((and (exact-integer? limit) (>= limit 1)) (min limit max-limit))
                      (else (error "workspace-functions: limit must be a positive integer"))))
         (after (and after (symbol->string (as-name after "workspace-functions"))))
         (module (guide-module guide)))
    (when (> (string-length prefix) max-prefix)
      (error "workspace-functions: prefix is longer than 64 characters"))
    (let* ((candidates (filter (lambda (pair) (string-prefix? prefix (symbol->string (car pair))))
                               (listed-names guide)))
           (oversized (filter (lambda (pair) (> (string-length (symbol->string (car pair))) max-name)) candidates))
           (matching (sort (lset-difference eq? candidates oversized)
                           (lambda (a b) (string<? (symbol->string (car a)) (symbol->string (car b))))))
           (rest (if after
                     (filter (lambda (pair) (string<? after (symbol->string (car pair)))) matching)
                     matching))
           (describe-entry
             (lambda (pair)
               (let* ((name (car pair)) (value (value-of (variable-of guide name))))
                 `((name . ,name) (origin . ,(cdr pair)) (kind . ,(kind-of value))
                   (summary . ,(summary-of name (cdr pair) value))))))
           (page (let loop ((pending rest) (taken '()) (size 0))
                   (if (or (null? pending) (= (length taken) limit))
                       (reverse taken)
                       (let* ((entry (describe-entry (car pending))) (size (+ size (printed-size entry))))
                         (if (and (pair? taken) (> size page-budget))
                             (reverse taken)
                             (loop (cdr pending) (cons entry taken) size))))))
           (remaining (- (length rest) (length page))))
      `((total . ,(length matching))
        (returned . ,(length page))
        (remaining . ,remaining)
        (limit . ,limit)
        (next . ,(and (> remaining 0) (assq-ref (last page) 'name)))
        (truncated . ,(> remaining 0))
        (omitted . ,(length oversized))
        (omitted-reason . ,(and (pair? oversized) "names longer than 128 characters are neither listed nor describable"))
        (quarantined . ,(quarantined-entries guide))
        (entries . ,page)))))

(define (arity-of value)
  (and (procedure? value)
       (match (procedure-minimum-arity value)
         ((required optional rest?) `((required . ,required) (optional . ,optional) (rest . ,rest?)))
         (_ #f))))

(define (guide-describe guide requested)
  (let ((name (as-name requested "workspace-describe")))
    (when (string-prefix? "%" (symbol->string name))
      (error "workspace-describe: no function or variable named" name))
    (call-with-values (lambda () (resolve guide name))
      (lambda (variable level)
        (unless (bound? variable)
          (error "workspace-describe: no function or variable named; see (workspace-functions)" name))
        (let* ((value (variable-ref variable))
               (kind (origin* guide name level))
               (row (documented-row name))
               (weft? (and row (eq? kind 'weft)))
               (text (if weft? (caddr row) (documentation-of value)))
               (cut? (and text (> (string-length text) max-documentation)))
               (shared (and (eq? level 'shared) (assq name (shared-entries guide)))))
          `((name . ,name) (origin . ,kind) (kind . ,(kind-of value))
            (signature . ,(and weft? (cadr row)))
            (arity . ,(arity-of value))
            (documentation . ,(and text (if cut? (string-take text max-documentation) text)))
            (documentation-truncated . ,(and cut? #t))
            ,@(if shared
                  `((owner . ,(cadddr shared))
                    ,@(if (exact-integer? (list-ref shared 5)) `((first_shared_at . ,(list-ref shared 5))) '()))
                  '())))))))
