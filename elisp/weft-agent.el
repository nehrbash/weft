;;; weft-agent.el --- Hosted ACP sessions -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'json)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'weft)

(defgroup weft-agent nil "Hosted ACP sessions." :group 'weft)

(defcustom weft-agent-state-file
  (expand-file-name "weft/emacs-agents.json"
                    (or (getenv "XDG_STATE_HOME") "~/.local/state"))
  "Host-local references to open agent tabs."
  :type 'file)

(defcustom weft-agent-targets nil
  "Profile names offered when connecting, optionally prefixed by a peer alias."
  :type '(repeat string))

(defcustom weft-agent-peer-hosts nil
  "Map Weft peer aliases to SSH hosts for TRAMP file navigation.
An unmapped peer alias is also used as its SSH host."
  :type '(alist :key-type string :value-type string))

(defcustom weft-agent-auto-host '(claude-code codex)
  "Local agent identifiers hosted on normal creation while `weft-agent-mode' is enabled.
Existing direct sessions, explicit native resumes, TRAMP directories and
`agent-shell-command-prefix' launches keep their original transport."
  :type '(repeat symbol))

(defvar weft-agent--records nil)
(defvar weft-agent--loaded nil)
(defvar weft-agent--timer nil)
(defvar weft-agent--stopping nil)
(defvar weft-agent-mode nil)
(defvar-local weft-agent--target nil)
(defvar-local weft-agent--session nil)
(defvar-local weft-agent--directory nil)
(defvar-local weft-agent--agent nil)
(defvar-local weft-agent--tracked nil)
(defvar-local weft-agent--replacement nil)

(defun weft-agent--environment (overrides)
  (let (seen result)
    (dolist (entry (append overrides process-environment))
      (let* ((separator (string-search "=" entry))
             (name (if separator (substring entry 0 separator) entry)))
        (unless (member name seen)
          (push name seen)
          (when separator (push entry result)))))
    (vconcat (sort result #'string<))))

(defun weft-agent--request (request)
  "Send REQUEST to the local broker without putting its data in argv."
  (let ((default-directory (expand-file-name "~/"))
        (program weft-program)
        (stderr (make-temp-file "weft-agent-error-")))
    (unwind-protect
        (with-temp-buffer
          (insert (json-serialize request) "\n")
          (unless (zerop (call-process-region (point-min) (point-max) program
                                              t (list t stderr) nil "agent" "request"))
            (erase-buffer)
            (insert-file-contents stderr)
            (error "Weft: %s" (string-trim (buffer-string))))
          (goto-char (point-min))
          (json-parse-buffer :object-type 'alist :array-type 'list :false-object :false))
      (delete-file stderr))))

(defun weft-agent--bridge-client (target buffer)
  (let* ((default-directory (expand-file-name "~/" "/"))
         (agent-shell-command-prefix nil)
         (client (agent-shell--make-acp-client
				  :command weft-program :command-params (list "acp" "--observe" target)
				  :context-buffer buffer)))
    ;; ACP starts lazily after this factory's directory binding has ended.
    (cons (cons :weft-local-directory default-directory) client)))

(defun weft-agent--local-client (client buffer)
  (with-current-buffer buffer
    (unless weft-agent--target
      (let* ((command (map-elt client :command))
             (program (or (executable-find command) (error "Cannot find agent: %s" command)))
             (definition
			  `((argv . ,(vconcat (cons program (map-elt client :command-params))))
                (provider . ,(if (equal weft-agent--agent "codex") "codex" "claude"))
                (cwd . ,(directory-file-name (file-truename default-directory)))
                (mcpServers . ,(or (agent-shell--mcp-servers) []))
                (environment . ,(weft-agent--environment (map-elt client :environment-variables)))
                (inheritEnvironment . :false)))
             (target (concat "emacs-" (secure-hash 'sha256 (json-serialize definition)))))
        (let ((registered (weft-agent--request
                           `((op . "profile-put") (name . ,target) ,@definition))))
          (unless (and (eq (alist-get 'inheritEnvironment registered) :false)
                       (equal (alist-get 'environment registered)
                              (append (alist-get 'environment definition) nil)))
            (error "Weft broker must support profile environments; upgrade and restart it")))
        (setq-local weft-agent--target target)))
    (weft-agent--bridge-client weft-agent--target buffer)))

(defun weft-agent--track (buffer)
  (with-current-buffer buffer
    (unless weft-agent--tracked
      (setq-local weft-agent--tracked t)
      (add-hook 'kill-buffer-hook #'weft-agent--on-kill nil t)
      (dolist (event '(init-finished session-title-changed session-restored))
        (agent-shell-subscribe-to
		 :shell-buffer buffer :event event
		 :on-event (lambda (_event) (weft-agent--save-safely))))))
  (weft-agent--save-safely))

(defun weft-agent--start (original &rest arguments)
  (let ((config (plist-get arguments :config)))
    (when (and (not (map-elt config :weft-target))
               (or (plist-get arguments :session-id)
                   (plist-get arguments :fork-session-id)))
      (setq config (copy-tree config))
      (setf (map-elt config :weft-direct) t)
      (setq arguments (plist-put arguments :config config)))
    (apply original arguments)))

(defun weft-agent--initialize-client (&rest _)
  (let* ((config (map-elt agent-shell--state :agent-config))
         (client (map-elt agent-shell--state :client)))
    (when (and client weft-agent-mode
               (memq (map-elt config :identifier) weft-agent-auto-host)
               (not (map-elt config :weft-direct))
               (not (map-elt client :weft-local-directory))
               (not (file-remote-p default-directory))
               (not agent-shell-command-prefix)
               (or (map-elt config :weft-target)
                   (not (map-nested-elt agent-shell--state '(:session :id)))))
      (weft-agent--read)
      (setq-local weft-agent--target (map-elt config :weft-target)
                  weft-agent--directory default-directory
                  weft-agent--agent (symbol-name (map-elt config :identifier)))
      (setf (map-elt agent-shell--state :client)
            (weft-agent--local-client client (current-buffer)))
      (setq config (copy-tree config))
      (setf (map-elt config :weft-target) weft-agent--target
            (map-elt agent-shell--state :agent-config) config)
      (weft-agent--track (current-buffer)))))

(defun weft-agent--start-local-client (original &rest arguments)
  (if-let* ((directory (map-elt (plist-get arguments :client)
                                :weft-local-directory)))
      (let ((default-directory directory))
        (apply original arguments))
    (apply original arguments)))

(with-eval-after-load 'acp
  (advice-add 'acp--start-client :around #'weft-agent--start-local-client)
  (advice-add 'acp-send-request :around #'weft-agent--send-request))

(defun weft-agent--send-request (send &rest arguments)
  "Add a reconnect action to authoritative hosted-connection failures."
  (let ((client (plist-get arguments :client))
        (failure (plist-get arguments :on-failure)))
    (when (and failure (map-elt client :weft-local-directory))
      (setq arguments
            (plist-put
             (copy-sequence arguments) :on-failure
             (lambda (error raw)
               (when (member (map-nested-elt error '(data weft reason))
                             '("not-initialized" "session-not-loaded" "provider-disconnected"))
                 (setq error (copy-tree error))
                 (setf (map-elt error 'message)
                       (concat (map-elt error 'message)
                               (if (or weft-agent--session
                                       (and (boundp 'agent-shell--state)
                                            (map-nested-elt agent-shell--state '(:session :id))))
                                   " Use M-x weft-agent-reconnect to restore this session without resubmitting work."
                                 " Start a new hosted tab."))))
               (funcall failure error raw)))))
    (apply send arguments)))

(cl-defun weft-agent--observer-ready (&key state acp-request)
  (when (and weft-agent--target
             (seq-some (lambda (request)
                         (and (equal (map-elt request :method) "session/push")
                              (equal (map-elt request :id) (map-elt acp-request 'id))))
                       (map-elt state :active-requests)))
    ;; The bridge must not stream a foreign turn after Emacs rejected its push.
    (acp-send-notification
     :client (map-elt state :client)
     :notification `((:method . "_weft/observe_ready")
                     (:params . ((requestId . ,(map-elt acp-request 'id))))))))

(with-eval-after-load 'agent-shell-experimental
  (advice-add 'agent-shell-experimental--on-session-push-request :after
              #'weft-agent--observer-ready))

(defun weft-agent--strict-resume (original &rest arguments)
  (let ((buffer (plist-get arguments :shell-buffer))
        (session (plist-get arguments :session-id)))
    (when (and (buffer-live-p buffer)
               (buffer-local-value 'weft-agent--target buffer))
      ;; A failed restore must not replace a saved tab with a fresh conversation.
      (setq arguments
            (plist-put arguments :on-failure
                       (lambda ()
                         (with-current-buffer buffer
                           (funcall
                            (agent-shell--make-error-handler
                             :state agent-shell--state :shell-buffer buffer)
                            `((code . -32000)
                              (message . ,(format "Cannot restore Weft session %s. Its reference is retained; use weft-agent-reconnect to retry." session)))
                            nil))))))
    (apply original arguments)))

(with-eval-after-load 'agent-shell
  (advice-add 'agent-shell--start :around #'weft-agent--start)
  (advice-add 'agent-shell--initialize-client :after #'weft-agent--initialize-client)
  (advice-add 'agent-shell--initiate-session-resume-by-id :around
              #'weft-agent--strict-resume))

(defun weft-agent--valid-record-p (record)
  (and (listp record)
       (seq-every-p (lambda (key)
                      (let ((value (alist-get key record)))
                        (and (stringp value) (not (string-empty-p value)))))
                    '(target session directory name))
       (file-name-absolute-p (alist-get 'directory record))))

(defun weft-agent--read ()
  (unless weft-agent--loaded
    (let ((records
           (when (file-exists-p weft-agent-state-file)
             (with-temp-buffer
               (when (> (file-attribute-size (file-attributes weft-agent-state-file))
                        (* 1024 1024))
                 (error "Weft tab state exceeds 1 MiB"))
               (insert-file-contents weft-agent-state-file)
               (json-parse-buffer :object-type 'alist :array-type 'list)))))
      (unless (and (listp records) (<= (length records) 256)
                   (seq-every-p #'weft-agent--valid-record-p records))
        (error "Invalid Weft tab state: %s" weft-agent-state-file))
      (setq weft-agent--records records
            weft-agent--loaded t))))

(defun weft-agent--key (record)
  (cons (alist-get 'target record) (alist-get 'session record)))

(defun weft-agent--buffers ()
  (sort (seq-filter (lambda (buffer)
                      (buffer-local-value 'weft-agent--target buffer))
                    (buffer-list))
        (lambda (left right)
          (if (boundp 'term-panel--index)
              (< (or (buffer-local-value 'term-panel--index left) 0)
                 (or (buffer-local-value 'term-panel--index right) 0))
            nil))))

(defun weft-agent--record (buffer)
  (with-current-buffer buffer
    (when-let* ((session (or (and (boundp 'agent-shell--state)
                                 (map-nested-elt agent-shell--state '(:session :id)))
                            weft-agent--session)))
      (setq weft-agent--session session)
      `((target . ,weft-agent--target) (session . ,session)
        (directory . ,weft-agent--directory) (name . ,(buffer-name))
        ,@(when weft-agent--agent `((agent . ,weft-agent--agent)))
        ,@(when (and (boundp 'term-panel-group) term-panel-group)
            `((group . ,term-panel-group)))))))

(defun weft-agent-save ()
  "Save open hosted tabs, preserving references that could not reconnect."
  (interactive)
  (weft-agent--read)
  (let* ((live (delq nil (mapcar #'weft-agent--record (weft-agent--buffers))))
         (keys (mapcar #'weft-agent--key live))
         (records (append live
                          (seq-remove (lambda (record)
                                        (member (weft-agent--key record) keys))
                                      weft-agent--records))))
    (unless (and (equal records weft-agent--records)
                 (file-exists-p weft-agent-state-file))
      (weft-agent--write-records records)
      (setq weft-agent--records records))))

(defun weft-agent--save-safely ()
  (when (and weft-agent-mode (zerop (minibuffer-depth)))
    (condition-case error
        (weft-agent-save)
      (error (message "Weft tabs: %s" (error-message-string error))))))

(defun weft-agent--on-kill ()
  (when (and weft-agent-mode (not weft-agent--stopping))
    (let ((key (cons weft-agent--target weft-agent--session)))
      (setq weft-agent--records
            (seq-remove (lambda (record) (equal (weft-agent--key record) key))
                        weft-agent--records)))
    (setq weft-agent--target nil)
    (weft-agent--write-records weft-agent--records)))

(defun weft-agent--write-records (records)
  (let* ((directory (file-name-directory weft-agent-state-file))
         (text (json-serialize (vconcat records))))
    (make-directory directory t)
    (let ((temporary (make-temp-file (expand-file-name ".agents-" directory))))
      (unwind-protect
          (progn
            (set-file-modes temporary #o600)
            (let ((coding-system-for-write 'utf-8-unix))
              (with-temp-file temporary
                (insert (decode-coding-string text 'utf-8-unix) "\n")))
            (rename-file temporary weft-agent-state-file t))
        (when (file-exists-p temporary) (delete-file temporary))))))

(defun weft-agent--config (target &optional agent)
  (require 'agent-shell)
  (let ((config
         (if agent
             (copy-tree (agent-shell--resolve-config-designator (intern agent)))
  (agent-shell-make-agent-config
   :identifier 'weft :mode-line-name "Weft" :buffer-name target
   :shell-prompt "Weft> " :shell-prompt-regexp "Weft> "
			:needs-authentication nil :mcp-servers nil))))
    (setf (map-elt config :weft-target) target
          (map-elt config :client-maker)
          (lambda (buffer) (weft-agent--bridge-client target buffer)))
    config))

(defun weft-agent-start (target &optional session directory agent)
  "Open TARGET through local Weft, loading SESSION when supplied.
DIRECTORY controls Emacs file navigation; the owner profile controls execution."
  (interactive
   (list (completing-read "Weft profile (peer/profile for remote): "
                          weft-agent-targets nil nil)))
  (require 'agent-shell)
  (weft-agent--read)
  (let* ((default-directory (file-name-as-directory
                             (expand-file-name (or directory default-directory))))
         (navigation-directory default-directory)
         (agent-shell-session-strategy 'new)
         (buffer (agent-shell-start :config (weft-agent--config target agent)
                                    :session-id session)))
    (with-current-buffer buffer
      (setq-local weft-agent--target target
                  weft-agent--session session
                  weft-agent--directory navigation-directory
                  weft-agent--agent agent))
    (weft-agent--track buffer)
    buffer))

;;;###autoload
(defun weft-agent-connect (target)
  "Choose a hosted conversation on TARGET, or explicitly create a new one."
  (interactive
   (list (completing-read "Weft profile (peer/profile for remote): "
                          weft-agent-targets nil nil)))
  (let* ((parts (split-string target "/"))
         (peer (when (= (length parts) 2) (car parts)))
         (profile (car (last parts)))
         (default-directory (expand-file-name "~/"))
         (profiles (alist-get 'profiles
                              (json-parse-string
                               (apply #'weft--call "agent" "profiles" (when peer (list peer)))
                               :object-type 'alist :array-type 'list)))
         (config (seq-find (lambda (entry) (equal (alist-get 'name entry) profile)) profiles)))
    (unless config (user-error "Unknown Weft profile: %s" target))
    (let* ((sessions (alist-get 'sessions
                                (json-parse-string
                                 (apply #'weft--call "agent" "list" (when peer (list peer)))
                                 :object-type 'alist :array-type 'list)))
           (choices (mapcar
                     (lambda (entry)
                       (cons (format "%s [%s]" (or (alist-get 'title entry) profile)
                                     (alist-get 'sessionId entry))
                             (alist-get 'sessionId entry)))
                     (seq-filter (lambda (entry) (equal (alist-get 'profile entry) profile)) sessions)))
           (selected (completing-read "Conversation: "
                                      (cons "Create a new conversation" (mapcar #'car choices)) nil t))
           (cwd (alist-get 'cwd config))
           (directory (if peer
                          (concat "/ssh:" (or (cdr (assoc peer weft-agent-peer-hosts)) peer)
                                  ":" cwd)
                        cwd)))
      (weft-agent-start target (cdr (assoc selected choices)) directory))))

(defun weft-agent-restore ()
  "Reopen saved hosted tabs without submitting prompts.
Unavailable sessions remain in the saved list for a later retry."
  (interactive)
  (weft-agent--read)
  (let ((records (copy-tree weft-agent--records)))
    (save-window-excursion
      (dolist (record records)
        (unless (seq-some
                 (lambda (buffer)
                   (equal (weft-agent--key record)
                          (cons (buffer-local-value 'weft-agent--target buffer)
                                (buffer-local-value 'weft-agent--session buffer))))
                 (weft-agent--buffers))
          (condition-case error
              (let ((buffer (weft-agent-start
                             (alist-get 'target record) (alist-get 'session record)
                             (alist-get 'directory record) (alist-get 'agent record))))
                (with-current-buffer buffer
                  (rename-buffer (alist-get 'name record) t)
                  (when-let* ((group (alist-get 'group record)))
                    (setq-local term-panel-group group))))
            (error (message "Weft restore %s: %s" (alist-get 'target record)
                            (error-message-string error)))))))))

(defun weft-agent-reconnect ()
  "Restore this hosted tab without submitting work or discarding a failed tab."
  (interactive)
  (unless (and weft-agent--target weft-agent--session)
    (user-error "This buffer has no saved Weft session"))
  (when (shell-maker-busy)
    (user-error "Wait for the current request to finish before reconnecting"))
  (if (buffer-live-p weft-agent--replacement)
      (pop-to-buffer weft-agent--replacement)
    (let* ((old-buffer (current-buffer))
           (name (buffer-name))
           (weft-agent--stopping t)
           (buffer (weft-agent-start weft-agent--target weft-agent--session
                                     weft-agent--directory weft-agent--agent))
           subscription)
      (setq weft-agent--replacement buffer)
      (when-let* ((client (map-elt agent-shell--state :client)))
        (acp-shutdown :client client))
      (setq subscription
            (agent-shell-subscribe-to
             :shell-buffer buffer :event 'init-finished
             :on-event
             (lambda (_event)
               (when (agent-shell-initialized-p)
                 (agent-shell-unsubscribe :subscription subscription)
                 (when (buffer-live-p old-buffer)
                   (let ((draft (with-current-buffer old-buffer
                                  (agent-shell--prompt-input)))
                         (history (buffer-local-value 'comint-input-ring old-buffer))
                         (group (and (boundp 'term-panel-group)
                                     (buffer-local-value 'term-panel-group old-buffer))))
                     (setq-local comint-input-ring history)
                     (when group (setq-local term-panel-group group))
                     (when draft
                       (agent-shell-insert :shell-buffer buffer :text draft :no-focus t))
                     (let ((weft-agent--stopping t)
                           (kill-buffer-query-functions nil))
                       (kill-buffer old-buffer))
                     (rename-buffer name t)
                     (weft-agent--save-safely)))))))
      (pop-to-buffer buffer))))

(defun weft-agent--hosted-session (native)
  "Return the local broker row whose provider session is NATIVE."
  (seq-find (lambda (row) (equal (alist-get 'providerSessionId row) native))
            (alist-get 'sessions
                       (json-parse-string (weft--call "agent" "list")
                                          :object-type 'alist :array-type 'list))))

;;;###autoload
(defun weft-agent-focus-session (session)
  "Show the tab hosting SESSION, opening one when it is hosted but not shown.
SESSION is a broker session ID or a PROVIDER:ID native ID from a turn hook.
Native sessions the broker does not host are left alone: another process may
still be writing them."
  (weft-agent--read)
  (let* ((native (if (string-match "\\`\\(claude\\|codex\\):\\(.+\\)\\'" session)
                     (match-string 2 session)
                   session))
         (row (unless (seq-some (lambda (buffer)
                                  (equal (buffer-local-value 'weft-agent--session buffer) session))
                                (weft-agent--buffers))
                (weft-agent--hosted-session native)))
         (id (if row (alist-get 'sessionId row) session))
         (buffer (or (seq-find (lambda (buffer)
                                 (equal (buffer-local-value 'weft-agent--session buffer) id))
                               (weft-agent--buffers))
                     (when row
                       (weft-agent-start (alist-get 'profile row) id (alist-get 'cwd row)
                                         (alist-get 'agent
                                                    (seq-find (lambda (record)
                                                                (equal (alist-get 'session record) id))
                                                              weft-agent--records)))))))
    (unless buffer (user-error "No Weft-hosted tab for %s" session))
    (agent-shell--display-buffer buffer)
    (select-frame-set-input-focus (window-frame (get-buffer-window buffer t)))
    buffer))

(defun weft-agent--shutdown ()
  (weft-agent--save-safely)
  (setq weft-agent--stopping t))

(define-minor-mode weft-agent-mode
  "Host new local agents and persist and restore Weft tabs."
  :global t :group 'weft-agent
  (when (timerp weft-agent--timer) (cancel-timer weft-agent--timer))
  (setq weft-agent--timer nil)
  (if weft-agent-mode
      (progn
        (setq weft-agent--stopping nil)
        (weft-agent--read)
        (add-hook 'kill-emacs-hook #'weft-agent--shutdown)
        (weft-agent-restore)
        (setq weft-agent--timer (run-with-idle-timer 5 t #'weft-agent--save-safely)))
    (remove-hook 'kill-emacs-hook #'weft-agent--shutdown)))

(provide 'weft-agent)
;;; weft-agent.el ends here
