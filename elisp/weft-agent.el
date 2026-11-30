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

(defvar weft-agent--records nil)
(defvar weft-agent--loaded nil)
(defvar weft-agent--timer nil)
(defvar weft-agent--stopping nil)
(defvar weft-agent-mode nil)
(defvar-local weft-agent--target nil)
(defvar-local weft-agent--session nil)
(defvar-local weft-agent--directory nil)

(defun weft-agent--start-local-client (original &rest arguments)
  (if-let* ((directory (map-elt (plist-get arguments :client)
                                :weft-local-directory)))
      (let ((default-directory directory))
        (apply original arguments))
    (apply original arguments)))

(with-eval-after-load 'acp
  (advice-add 'acp--start-client :around #'weft-agent--start-local-client))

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
  (when weft-agent-mode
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
            (with-temp-file temporary (insert text "\n"))
            (rename-file temporary weft-agent-state-file t))
        (when (file-exists-p temporary) (delete-file temporary))))))

(defun weft-agent--config (target)
  (require 'agent-shell)
  (agent-shell-make-agent-config
   :identifier 'weft :mode-line-name "Weft" :buffer-name target
   :shell-prompt "Weft> " :shell-prompt-regexp "Weft> "
   :needs-authentication nil :mcp-servers nil
   :client-maker
   (lambda (buffer)
     (let* ((default-directory (expand-file-name "~/" "/"))
            (agent-shell-command-prefix nil)
            (client (agent-shell--make-acp-client
                     :command weft-program :command-params (list "acp" "--observe" target)
                     :context-buffer buffer)))
       ;; ACP starts lazily after this factory's directory binding has ended.
       (cons (cons :weft-local-directory default-directory) client)))))

(defun weft-agent-start (target &optional session directory)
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
         (buffer (agent-shell-start :config (weft-agent--config target)
                                    :session-id session)))
    (with-current-buffer buffer
      (setq-local weft-agent--target target
                  weft-agent--session session
                  weft-agent--directory navigation-directory)
      (add-hook 'kill-buffer-hook #'weft-agent--on-kill nil t)
      (dolist (event '(init-finished session-title-changed session-restored))
        (agent-shell-subscribe-to
         :shell-buffer buffer :event event
         :on-event (lambda (_event) (weft-agent--save-safely)))))
    (weft-agent--save-safely)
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
                             (alist-get 'directory record))))
                (with-current-buffer buffer
                  (rename-buffer (alist-get 'name record) t)
                  (when-let* ((group (alist-get 'group record)))
                    (setq-local term-panel-group group))))
            (error (message "Weft restore %s: %s" (alist-get 'target record)
                            (error-message-string error)))))))))

(defun weft-agent-reconnect ()
  "Reconnect this hosted tab by its saved ID, without resubmitting work."
  (interactive)
  (unless (and weft-agent--target weft-agent--session)
    (user-error "This buffer has no saved Weft session"))
  (let ((target weft-agent--target) (session weft-agent--session)
        (directory weft-agent--directory) (name (buffer-name))
        (weft-agent--stopping t) (kill-buffer-query-functions nil))
    (kill-buffer (current-buffer))
    (let ((buffer (weft-agent-start target session directory)))
      (with-current-buffer buffer (rename-buffer name t))
      (pop-to-buffer buffer))))

(defun weft-agent--shutdown ()
  (weft-agent--save-safely)
  (setq weft-agent--stopping t))

(define-minor-mode weft-agent-mode
  "Persist and restore Weft-hosted agent tabs."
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
