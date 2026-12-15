(use-modules (weft cli) (weft daemon) (weft state) (weft database) (weft acp-transport) (ice-9 popen) (ice-9 rdelim)
             (ice-9 ftw) (json) (srfi srfi-64))

(test-begin "cli")
(define runner (test-runner-current))
(define root (dirname (dirname (canonicalize-path (current-filename)))))
(define directory (mkdtemp "/tmp/weft-cli-XXXXXX"))
(define runtime (getenv "XDG_RUNTIME_DIR"))
(define state (getenv "XDG_STATE_HOME"))
(define socket-path (string-append directory "/weft/isolated.sock"))
(define child #f)

(define* (start! command #:optional (path socket-path))
  (force-output)
  (set! child (primitive-fork))
  (when (zero? child)
    (catch #t
      (lambda () (primitive-exit (main (list command))))
      (lambda args
        (write args (current-error-port))
        (primitive-exit 1))))
  (let loop ((remaining 250))
    (unless (and (file-exists? path)
                 (catch #t (lambda () (remote-evaluate path "#t") #t)
                        (lambda _ #f)))
      (when (zero? remaining) (error "Workspace CLI did not start"))
      (usleep 20000)
      (loop (- remaining 1)))))

(define (stop!)
  (when child
    (kill child SIGTERM)
    (waitpid child)
    (set! child #f)))

(define (evaluate command code)
  (let* ((output (open-output-string))
         (status (parameterize ((current-output-port output))
                   (main (list command code))))
         (reply (call-with-input-string (get-output-string output) read)))
    (unless (zero? status) (error "CLI evaluation failed" reply))
    (call-with-input-string (assq-ref reply 'value) read)))

(define* (run args #:optional (input ""))
  (let* ((output (open-output-string))
         (status (parameterize ((current-output-port output)
                                (current-input-port (open-input-string input)))
                   (main args))))
    (cons status (let ((text (get-output-string output)))
                   (and (not (string-null? text))
                        (false-if-exception (json-string->scm text)))))))

(define (entry-texts reply)
  (map (lambda (entry) (assoc-ref entry "text")) (vector->list (assoc-ref (cdr reply) "entries"))))

(define (help-output args)
  (let* ((output (open-output-string))
         (status (parameterize ((current-output-port output)) (main args))))
    (cons status (get-output-string output))))

(for-each
  (lambda (args)
    (let ((result (help-output args)))
      (test-equal (string-append (string-join args " ") " exits 0") 0 (car result))
      (test-assert (string-append (string-join args " ") " prints usage")
        (string-prefix? "Usage: weft " (cdr result)))))
  '(("wait" "--help") ("wait" "-h") ("daemon" "--help") ("eval" "-h") ("claim" "--help")
    ("release" "-h") ("inbox" "--help") ("owner" "--help") ("owner" "approve" "-h")
    ("agent" "profile" "--help") ("acp" "--help") ("session-send" "--help")))

(define (bridge command)
  (let ((port (open-pipe* OPEN_BOTH "guile" "--no-auto-compile"
                        "-L" (string-append root "/modules")
                        "-s" (string-append root "/bin/weft") command)))
    (define (request id method params)
      (scm->json `((jsonrpc . "2.0") (id . ,id) (method . ,method)
                  (params . ,params)) port)
      (newline port)
      (force-output port)
      (assoc-ref (json-string->scm (read-line port)) "result"))
    (dynamic-wind
      (lambda () #t)
      (lambda ()
        (test-equal "bridge identifies the workspace endpoint" "weft-workspace"
          (assoc-ref (assoc-ref (request 1 "initialize" '()) "serverInfo") "name"))
        (test-assert "bridge advertises a shared workspace"
          (string-contains
            (assoc-ref (vector-ref (assoc-ref (request 2 "tools/list" '()) "tools") 0)
                       "description")
            "Shared workspace"))
        (test-assert "isolated bridge explains how to be woken"
          (string-contains
            (assoc-ref (vector-ref (assoc-ref (request 2 "tools/list" '()) "tools") 0)
                       "description")
            "weft wait --workspace"))
        (let* ((reply (request 3 "tools/call"
                       '((name . "evaluate")
                         (arguments (code . "(saved-ref 'cli-value)") (format . "record")))))
               (record (call-with-input-string
                         (assoc-ref (vector-ref (assoc-ref reply "content") 0) "text") read)))
          (test-equal "bridge reaches the same saved workspace" "42"
            (assq-ref record 'value))))
      (lambda () (close-pipe port)))))

(dynamic-wind
  (lambda ()
    (setenv "XDG_RUNTIME_DIR" directory)
    (setenv "XDG_STATE_HOME" directory))
  (lambda ()
    (mkdir (string-append directory "/weft") #o700)
    (let* ((previous (string-append directory "/weft/room.scm"))
           (pending (string-append directory "/weft/workspace.scm.migrating"))
           (snapshot '((version . 1) (next . 3) (saved (migrated . (quote 37)))
                       (zones) (advice)
                       (effects
                         (1 (state . pending) (type . notify) (payload . "CLI decision test") (receipt . #f))
                         (2 (state . pending) (type . notify) (payload . "Legacy rejection") (receipt . #f))))))
      (write-state! previous snapshot)
      (test-assert "migration fixture has committed WAL data"
        (positive? (stat:size (stat (string-append previous "-wal")))))
      (write-state! pending '((incomplete . #t)))
      (let ((lock (open-file (string-append directory "/weft/room.sock.lock") "w")))
        (flock lock LOCK_EX)
        (test-assert "migration refuses an active legacy daemon"
          (catch #t (lambda () (main '("workspace-daemon")) #f) (lambda _ #t)))
        (test-assert "busy legacy daemon leaves canonical state absent"
          (not (file-exists? (string-append directory "/weft/workspace.scm"))))
        (close-port lock))
      (database-close! pending)
      ((@@ (weft cli) prepare-workspace!))
      ((@@ (weft cli) migrate-workspace-state!))
      (test-equal "migration preserves WAL snapshot and retries pending copy" snapshot
        (read-state (string-append directory "/weft/workspace.scm")))
      (database-close! (string-append directory "/weft/workspace.scm"))
      (test-assert "migration retains original database" (file-exists? previous)))
    (start! "workspace-daemon")
    (test-equal "migrated snapshot is available through workspace CLI" 37
      (evaluate "workspace-eval" "(saved-ref 'migrated)"))
    (evaluate "workspace-eval" "(saved-set! 'cli-value 42)")
    (test-equal "workspace evaluation shares daemon state" 42
      (evaluate "workspace-eval" "(saved-ref 'cli-value)"))
    (test-assert "collaboration help names the configured endpoint"
      (string-contains (evaluate "workspace-eval" "(workspace-help 'collaboration)")
                       "weft-workspace"))
    (let* ((view (cdr (run '("owner" "view"))))
           (generation (assoc-ref view "generation")))
      (test-assert "owner view reports broker generation" (and (string? generation) (string-prefix? "workspace-" generation)))
      (test-equal "anonymous CLI cannot submit an unattributed effect" 1
        (car (run '("workspace-eval" "(effect-propose! 'notify \"Anonymous proposal\")"))))
      (test-equal "guarded CLI rejects stale generation" 1
        (car (run '("owner" "reject" "--generation" "stale" "1" "(notify \"CLI decision test\")"))))
      (test-equal "guarded CLI rejects altered payload" 1
        (car (run (list "owner" "reject" "--generation" generation "1" "(notify \"wrong\")"))))
      (test-equal "guarded CLI rejects exact pending proposal" 0
        (car (run (list "owner" "reject" "--generation" generation "1" "(notify \"CLI decision test\")"))))
      (test-equal "guarded CLI decision is single use" 1
        (car (run (list "owner" "reject" "--generation" generation "1" "(notify \"CLI decision test\")"))))
      (test-equal "legacy manual reject remains compatible" 0
        (car (run '("owner" "reject" "2" "(notify \"Legacy rejection\")")))))
    (bridge "connect-workspace")
    (stop!)
    (start! "workspace-daemon")
    (test-equal "restart preserves canonical state instead of reimporting legacy backup" 42
      (evaluate "workspace-eval" "(saved-ref 'cli-value)"))
    (evaluate "workspace-eval" "(message-post! 'codex 'claude \"review ready\")")
    (let ((reply (run '("wait" "--workspace" "claude" "0" "5"))))
      (test-equal "workspace wait returns peer messages" '(0 "review ready")
        (cons (car reply) (entry-texts reply)))
      (test-equal "workspace wait reports a timeout past the cursor" 3
        (car (run (list "wait" "--workspace" "claude"
                        (number->string (assoc-ref (cdr reply) "cursor")) "1")))))
    (stop!)
    (let ((trusted (string-append directory "/weft/workspace.sock")))
      (start! "daemon" trusted)
      (evaluate "eval" "(watch! 'claude '(session \"codex:t1\"))")
      (run '("notify-hook" "codex") "{\"session_id\":\"t2\",\"last_assistant_message\":\"other\"}")
      (run '("notify-hook" "codex") "{\"session_id\":\"t1\",\"last_assistant_message\":\"renamed\"}")
      (let ((reply (run '("wait" "claude" "0" "5"))))
        (test-equal "notify-hook wakes only the session's watchers" '(0 "renamed")
          (cons (car reply) (entry-texts reply))))
      (test-equal "notify-hook keeps the owner post" 2
        (length (evaluate "eval" "(owner-messages)")))
      (force-output)
      (let ((waiter (primitive-fork)))
        (when (zero? waiter)
          (primitive-exit (car (run '("wait" "survivor" "0" "20")))))
        (usleep 300000)
        (stop!)
        (start! "daemon" trusted)
        (evaluate "eval" "(watch! 'survivor '(session \"codex:t1\"))")
        (run '("notify-hook" "codex") "{\"session_id\":\"t1\",\"last_assistant_message\":\"after restart\"}")
        (test-equal "wait survives a daemon restart" 0
          (status:exit-val (cdr (waitpid waiter)))))
      (let* ((held (string-append directory "/held.org"))
             (edit (lambda (session path)
                     (scm->json-string `((session_id . ,session) (tool_name . "Edit")
                                         (tool_input . ((file_path . ,path)))))))
             (patch (lambda (session file)
                      (scm->json-string
                        `((session_id . ,session) (cwd . ,directory) (tool_name . "apply_patch")
                          (tool_input . ((command . ,(string-append "*** Begin Patch\n*** Update File: "
                                                                     file "\n@@\n-a\n+b\n*** End Patch\n")))))))))
        (test-assert "unknown holder cannot acquire from CLI" (not (zero? (car (run (list "claim" "codex:t1" held))))))
        (agent-request `(("op" . "claims-import")
                         ("claims" . #((("path" . ,held) ("holder" . "codex:t1") ("sticky" . #t))))))
        (test-equal "Claude edit of a claimed file is denied" 2
          (car (run '("claim-hook" "claude") (edit "owner" held))))
        (test-equal "holder's own edit passes" 0
          (car (run '("claim-hook" "codex") (edit "t1" held))))
        (test-equal "Codex patch to a claimed relative path is denied" 2
          (car (run '("claim-hook" "codex") (patch "other" "held.org"))))
        (test-equal "malformed hook input does not block" 0
          (car (run '("claim-hook" "claude") "not json")))
        (test-equal "unclaimed paths pass" 0
          (car (run '("claim-hook" "claude") (edit "owner" (string-append directory "/free.org")))))
        (let ((repo (string-append directory "/repo"))
              (home (getcwd))
              (saved (map (lambda (name) (cons name (getenv name)))
                          '("CLAUDE_CODE_SESSION_ID" "CODEX_THREAD_ID"))))
          (define (put name) (call-with-output-file (string-append repo "/" name) (lambda (port) (display name port))))
          (mkdir repo)
          (system* "git" "-C" repo "init" "-q")
          (put "held.org")
          (put "free.org")
          (agent-request `(("op" . "claims-import")
                           ("claims" . #((("path" . ,(string-append repo "/held.org"))
                                          ("holder" . "codex:t1") ("sticky" . #t))))))
          (dynamic-wind
            (lambda ()
              (chdir repo)
              (unsetenv "CODEX_THREAD_ID")
              (setenv "CLAUDE_CODE_SESSION_ID" "owner"))
            (lambda ()
              (system* "git" "add" "free.org")
              (test-equal "a commit of unclaimed paths passes" 0 (car (run '("git-hook" "pre-commit"))))
              (system* "git" "add" "held.org")
              (test-equal "a commit of another session's claimed path is refused" 2
                (car (run '("git-hook" "pre-commit"))))
              (test-equal "claim-check --self names the running session" 2
                (car (run '("claim-check" "--self" "held.org"))))
              (setenv "CODEX_THREAD_ID" "t1")
              (unsetenv "CLAUDE_CODE_SESSION_ID")
              (test-equal "the holder's own commit passes" 0 (car (run '("git-hook" "pre-commit"))))
              (unsetenv "CODEX_THREAD_ID")
              (test-equal "a commit by hand is never refused" 0 (car (run '("git-hook" "pre-commit")))))
            (lambda ()
              (chdir home)
              (for-each (lambda (entry)
                          (if (cdr entry) (setenv (car entry) (cdr entry)) (unsetenv (car entry))))
                        saved))))
        (run (list "release" "codex:t1"))
        (test-equal "release frees the path" 0
          (car (run '("claim-hook" "claude") (edit "owner" held))))
        (run (list "claim" "codex:t1" held))
        (stop!)
        (test-equal "hook fails open when Weft is down" 0
          (car (run '("claim-hook" "claude") (edit "owner" held)))))))
  (lambda ()
    (stop!)
    (if runtime (setenv "XDG_RUNTIME_DIR" runtime) (unsetenv "XDG_RUNTIME_DIR"))
    (if state (setenv "XDG_STATE_HOME" state) (unsetenv "XDG_STATE_HOME"))
    (file-system-fold (const #t)
      (lambda (path stat result) (delete-file path))
      (const #t)
      (lambda (path stat result) (rmdir path))
      (const #t)
      (lambda (path stat errno result) (error "Cannot clean CLI fixture" path errno))
      #t directory)))
(test-end "cli")
(exit (if (zero? (test-runner-fail-count runner)) 0 1))
