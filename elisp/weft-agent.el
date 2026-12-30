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
(defvar-local weft-agent--used nil)
(defvar-local weft-agent--dismissed nil)
(defvar-local weft-agent--replacement nil)
(defvar-local weft-agent--origin nil)
(defvar-local weft-agent--resume nil)
(defvar-local weft-agent--restore-error nil)
(defvar-local weft-agent--retry-timer nil)
(defvar-local weft-agent--retry-count 0)

(defcustom weft-agent-auto-reconnect t
  "Retry disconnected hosted tabs without resubmitting prompts."
  :type 'boolean)

(defun weft-agent--schedule-reconnect ()
  (when (and weft-agent-auto-reconnect weft-agent-mode
             (not weft-agent--stopping) weft-agent--session
             (not (buffer-live-p weft-agent--replacement))
             (not (timerp weft-agent--retry-timer))
             (< weft-agent--retry-count 12))
    (setq weft-agent--retry-timer
          (run-at-time
           (min 30 (expt 2 weft-agent--retry-count)) nil
           (lambda (buffer)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (setq weft-agent--retry-timer nil)
                 (when (and weft-agent-mode weft-agent-auto-reconnect
                            (not weft-agent--stopping))
                   (if (shell-maker-busy)
                       (weft-agent--schedule-reconnect)
                     (cl-incf weft-agent--retry-count)
                     (when (buffer-live-p weft-agent--origin)
                       (with-current-buffer weft-agent--origin (cl-incf weft-agent--retry-count)))
                     (condition-case err
                         (save-window-excursion (weft-agent-reconnect))
                       (error
                        (message "Weft reconnect: %s" (error-message-string err))
                        (weft-agent--schedule-reconnect))))))))
           (current-buffer)))))

(defun weft-agent--client-ended (original &rest arguments)
  (let* ((client (plist-get arguments :client))
         (buffer (map-elt client :context-buffer))
         ;; Sampled first: a failed handshake's handler clears the shell's client.
         (current (and (map-elt client :weft-local-directory) (buffer-live-p buffer)
                       (map-elt client :process)
                       (eq client (map-elt (buffer-local-value 'agent-shell--state buffer)
                                           :client)))))
    (prog1 (apply original arguments)
      (when (and current (buffer-live-p buffer))
        (with-current-buffer buffer (weft-agent--schedule-reconnect))))))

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
      (dolist (event '(init-finished session-title-changed))
        (agent-shell-subscribe-to
		 :shell-buffer buffer :event event
		 :on-event (lambda (_event) (weft-agent--save-safely))))
      (agent-shell-subscribe-to
       :shell-buffer buffer :event 'input-submitted
       :on-event (lambda (_event)
                   (with-current-buffer buffer
                     (weft-agent--sync-session)
                     (setq weft-agent--dismissed nil)
                     (weft-agent--mark-used))))
      (agent-shell-subscribe-to
       :shell-buffer buffer :event 'session-restored
       :on-event (lambda (_event)
                   (with-current-buffer buffer
                     (weft-agent--sync-session)
                     (weft-agent--mark-used)
                     (weft-agent--save-safely))))))
  (weft-agent--save-safely))

(defun weft-agent--mark-used ()
  "Record that this tab holds a conversation to reopen, unless dismissed."
  (unless weft-agent--dismissed
    (setq weft-agent--used (truncate (float-time)))))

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
  (advice-add 'acp-send-request :around #'weft-agent--send-request)
  (advice-add 'acp--fail-pending-requests :around #'weft-agent--client-ended))

(defun weft-agent--send-request (send &rest arguments)
  "Add a reconnect action to authoritative hosted-connection failures."
  (let ((client (plist-get arguments :client))
        (failure (plist-get arguments :on-failure)))
    (when (and (map-elt client :weft-local-directory)
               (equal (map-nested-elt (plist-get arguments :request) '(:method)) "session/load"))
      (let ((request (copy-tree (plist-get arguments :request)))
            (success (plist-get arguments :on-success)))
        (setf (alist-get 'allowHistoryGap
                         (alist-get 'weft (alist-get '_meta (alist-get :params request)))) t)
        (setq arguments (plist-put arguments :request request))
        (when success
          (setq arguments
                (plist-put arguments :on-success
                           (lambda (response)
                             (when (eq t (map-nested-elt response '(_meta weft activeTurn)))
                               ;; Attaching a viewer must not reconfigure the running turn.
                               (dolist (key '(:set-model :set-session-mode :set-config-options))
                                 (setf (map-elt agent-shell--state key) t)))
                             (funcall success response)
                             (when (eq t (map-nested-elt response '(_meta weft historyGap)))
                               (agent-shell--update-bootstrapping-fragment
                                :state agent-shell--state :block-id "weft-history-gap"
                                :body (agent-shell--make-boxed-message
                                       :text "Earlier history is unavailable in this view. Attached to the running turn; new output follows.")))))))))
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
               (when (equal (map-nested-elt (plist-get arguments :request) '(:method)) "session/load")
                 (setq weft-agent--restore-error error))
               (funcall failure error raw)
               (when (member (map-nested-elt error '(data weft reason))
                             '("not-initialized" "session-not-loaded" "provider-disconnected"))
                 (weft-agent--schedule-reconnect))))))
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
      (with-current-buffer buffer
        (let ((resume-arguments (copy-sequence arguments)))
          (setq weft-agent--resume
                (lambda () (apply #'weft-agent--strict-resume original resume-arguments))
                weft-agent--restore-error nil)))
      ;; A failed restore must not replace a saved tab with a fresh conversation.
      (setq arguments
            (plist-put (copy-sequence arguments) :on-failure
                       (lambda ()
                         (with-current-buffer buffer
                           (funcall
                            (agent-shell--make-error-handler
                             :state agent-shell--state :shell-buffer buffer)
                            `((code . -32000)
                              (message . ,(format "Cannot restore Weft session %s: %s. Its reference is retained; use weft-agent-reconnect to retry."
                                                  session
                                                  (or (map-elt weft-agent--restore-error 'message)
                                                      "session load failed"))))
                            nil)
                           (weft-agent--schedule-reconnect))))))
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

(defun weft-agent--saved-record (target session)
  (seq-find (lambda (record) (equal (weft-agent--key record) (cons target session)))
            weft-agent--records))

(defun weft-agent--reopenable (records)
  "Return the RECORDS that hold a conversation, in their saved order.
A tab that was never prompted or loaded has nothing to reopen."
  (seq-filter (lambda (record) (alist-get 'used record)) records))

(defun weft-agent--buffers ()
  (sort (seq-filter (lambda (buffer)
                      (buffer-local-value 'weft-agent--target buffer))
                    (buffer-list))
        (lambda (left right)
          (if (boundp 'term-panel--index)
              (< (or (buffer-local-value 'term-panel--index left) 0)
                 (or (buffer-local-value 'term-panel--index right) 0))
            nil))))

(defun weft-agent--forget (target session)
  (setq weft-agent--records
        (seq-remove (lambda (record)
                      (equal (weft-agent--key record) (cons target session)))
                    weft-agent--records)))

(defun weft-agent--sync-session ()
  "Return this tab's current session, forgetting one that `/clear' replaced."
  (when-let* ((session (and (boundp 'agent-shell--state)
                            (map-nested-elt agent-shell--state '(:session :id))))
              ((not (equal session weft-agent--session))))
    (when weft-agent--session
      (weft-agent--forget weft-agent--target weft-agent--session)
      (setq weft-agent--used nil))
    (setq weft-agent--session session))
  weft-agent--session)

(defun weft-agent-dismiss (buffer)
  "Keep BUFFER's tab running, but do not reopen it at startup.
Prompting it again makes it eligible."
  (with-current-buffer buffer
    (when weft-agent--target
      (weft-agent--forget weft-agent--target (weft-agent--sync-session))
      (setq weft-agent--used nil
            weft-agent--dismissed t)
      (weft-agent--save-safely))))

(defun weft-agent--record (buffer)
  (with-current-buffer buffer
    (when-let* ((session (weft-agent--sync-session)))
      `((target . ,weft-agent--target) (session . ,session)
        (directory . ,weft-agent--directory) (name . ,(buffer-name))
        ,@(when-let* ((used (or weft-agent--used
                                (alist-get 'used (weft-agent--saved-record
                                                  weft-agent--target session)))))
            `((used . ,used)))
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

(defun weft-agent--prune-failed-tabs (healthy)
  "Remove empty failed duplicates of HEALTHY, preserving its recovery origin."
  (when (buffer-live-p healthy)
    (with-current-buffer healthy
      (when (and weft-agent--target weft-agent--session
                 (agent-shell-initialized-p)
                 (process-live-p (map-nested-elt agent-shell--state '(:client :process))))
        (let ((target weft-agent--target)
              (session weft-agent--session)
              (origin weft-agent--origin)
              removed)
          (dolist (buffer (weft-agent--buffers))
            (unless (or (eq buffer healthy) (eq buffer origin))
              (with-current-buffer buffer
                (when (and (equal target weft-agent--target)
                           (equal session weft-agent--session)
                           (not (agent-shell-initialized-p))
                           (not (process-live-p (map-nested-elt agent-shell--state '(:client :process))))
                           (not (shell-maker-busy))
                           (seq-every-p
                            (lambda (request)
                              (member (map-elt request :method) '("initialize" "session/load")))
                            (map-elt agent-shell--state :active-requests))
                           (not (map-elt agent-shell--state :pending-prompts))
                           (not (bound-and-true-p agent-shell--pending-directory-cleanup))
                           (string-empty-p (or (agent-shell--prompt-input) "")))
                  (let ((name (buffer-name))
                        (weft-agent--stopping t))
                    (when (kill-buffer buffer) (push name removed)))))))
          (nreverse removed))))))

(defun weft-agent--save-safely ()
  (when (and weft-agent-mode (zerop (minibuffer-depth)))
    (condition-case error
        (progn
          (dolist (buffer (weft-agent--buffers))
            (weft-agent--prune-failed-tabs buffer))
          (weft-agent-save))
      (error (message "Weft tabs: %s" (error-message-string error))))))

(defun weft-agent--on-kill ()
  (when (timerp weft-agent--retry-timer) (cancel-timer weft-agent--retry-timer))
  (when (and weft-agent-mode (not weft-agent--stopping))
    (when (buffer-live-p weft-agent--replacement)
      (let ((kill-buffer-query-functions nil))
        (kill-buffer weft-agent--replacement)))
    (weft-agent--forget weft-agent--target (weft-agent--sync-session))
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

(defun weft-agent-start (target &optional session directory agent no-focus)
  "Open TARGET through local Weft, loading SESSION when supplied.
DIRECTORY controls Emacs file navigation; the owner profile controls execution.
NO-FOCUS starts the tab without displaying it."
  (interactive
   (list (completing-read "Weft profile (peer/profile for remote): "
                          weft-agent-targets nil nil)))
  (require 'agent-shell)
  (weft-agent--read)
  (let* ((default-directory (file-name-as-directory
                             (expand-file-name (or directory default-directory))))
         (navigation-directory default-directory)
         (agent-shell-session-strategy 'new)
         (config (weft-agent--config target agent))
         (buffer (if no-focus
                     (agent-shell--start :config config :session-id session
                                         :new-session t :no-focus t)
                   (agent-shell-start :config config :session-id session))))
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
  "Reopen every hosted tab that was open, without submitting prompts.
Closed, cleared and dismissed tabs are not in the saved list.  An unavailable
session stays there for a later retry."
  (interactive)
  (weft-agent--read)
  (let ((open (weft-agent--reopenable weft-agent--records)))
    (unless (equal open weft-agent--records)
      (weft-agent--write-records open)
      (setq weft-agent--records open)))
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
  (when (called-interactively-p 'interactive) (setq weft-agent--retry-count 0))
  (when (timerp weft-agent--retry-timer)
    (cancel-timer weft-agent--retry-timer)
    (setq weft-agent--retry-timer nil))
  (cond
   ((buffer-live-p weft-agent--origin)
    (let ((reset (called-interactively-p 'interactive)))
      (with-current-buffer weft-agent--origin
        (when reset (setq weft-agent--retry-count 0))
        (weft-agent-reconnect))))
   ((buffer-live-p weft-agent--replacement)
    (let* ((replacement weft-agent--replacement)
           (reset (called-interactively-p 'interactive))
           (retryable
            (with-current-buffer replacement
              (when reset (setq weft-agent--retry-count 0))
              (and weft-agent--resume weft-agent--restore-error
                   (process-live-p (map-nested-elt agent-shell--state '(:client :process)))
                   (not (member (map-nested-elt weft-agent--restore-error '(data weft reason))
                                '("not-initialized" "session-not-loaded" "provider-disconnected")))))))
      (cond
       (retryable (with-current-buffer replacement (funcall weft-agent--resume)))
       ((with-current-buffer replacement (shell-maker-busy))
        (message "Weft reconnect is still initializing"))
       (t
        (with-current-buffer replacement
          (when (timerp weft-agent--retry-timer) (cancel-timer weft-agent--retry-timer))
          (setq weft-agent--retry-timer nil)
          (let ((weft-agent--stopping t)
                (kill-buffer-query-functions nil))
            (when-let* ((client (map-elt agent-shell--state :client)))
              (acp-shutdown :client client))
            (kill-buffer replacement)))
        (setq weft-agent--replacement nil)
        (weft-agent-reconnect)))))
   ((and weft-agent--resume weft-agent--restore-error
         (process-live-p (map-nested-elt agent-shell--state '(:client :process)))
         (not (member (map-nested-elt weft-agent--restore-error '(data weft reason))
                      '("not-initialized" "session-not-loaded" "provider-disconnected"))))
    (funcall weft-agent--resume))
   (t
    (let* ((old-buffer (current-buffer))
           (name (buffer-name))
           (weft-agent--stopping t)
           (buffer (weft-agent-start weft-agent--target weft-agent--session
                                     weft-agent--directory weft-agent--agent t))
           subscription)
      (with-current-buffer buffer
        ;; Stays out of the panel until it takes over the original tab.
        (setq-local term-panel-group nil)
        (setq weft-agent--origin old-buffer)
        (setq weft-agent--dismissed
              (buffer-local-value 'weft-agent--dismissed old-buffer))
        (setq weft-agent--retry-count
              (buffer-local-value 'weft-agent--retry-count old-buffer)))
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
                 (setq weft-agent--retry-count 0 weft-agent--resume nil
                       weft-agent--restore-error nil)
                 (when (buffer-live-p old-buffer)
                   (let ((draft (with-current-buffer old-buffer
                                  (agent-shell--prompt-input)))
                         (history (buffer-local-value 'comint-input-ring old-buffer))
                         (pending (map-elt (buffer-local-value 'agent-shell--state old-buffer)
                                           :pending-prompts))
                         (group (and (local-variable-p 'term-panel-group old-buffer)
                                     (buffer-local-value 'term-panel-group old-buffer))))
                     (setq-local comint-input-ring history)
                     (when pending
                       (setf (map-elt agent-shell--state :pending-prompts)
                             (append pending (map-elt agent-shell--state :pending-prompts))))
                     (when group (setq-local term-panel-group group))
                     (when draft
                       (agent-shell-insert :shell-buffer buffer :text draft :no-focus t))
                     (dolist (window (get-buffer-window-list old-buffer nil t))
                       (let ((dedicated (window-dedicated-p window)))
                         (unwind-protect
                             (progn
                               (set-window-dedicated-p window nil)
                               (set-window-buffer window buffer))
                           (set-window-dedicated-p window dedicated))))
                     (let ((weft-agent--stopping t)
                           (kill-buffer-query-functions nil))
                       (kill-buffer old-buffer))
                     (setq weft-agent--origin nil)
                     (rename-buffer name t)
                     (when pending (agent-shell--prompt-queue-display))
                     (weft-agent--save-safely)))))))
      buffer))))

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
