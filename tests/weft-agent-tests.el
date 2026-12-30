;;; weft-agent-tests.el --- Hosted tab recovery tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'weft-agent)

(ert-deftest weft-agent-errors-finish-without-replaying ()
  (dolist (kind '(broker provider uncertain direct))
    (with-temp-buffer
      (let* ((client (list (cons :weft-local-directory (unless (eq kind 'direct) "/tmp/"))
                           (cons :notification-handlers (list #'ignore))))
             (handlers (map-elt client :notification-handlers))
             (error (list '(code . -32000)
                          '(message . "Initialize the client before using sessions")
                          (cons 'data
                                (if (eq kind 'provider)
                                    '((providerError . ((weft . ((reason . "not-initialized"))))))
                                  `((weft . ((reason . ,(if (eq kind 'uncertain)
                                                            "provider-disconnected" "not-initialized"))
                                            (disposition . ,(if (eq kind 'uncertain)
                                                                "uncertain" "not-dispatched")))))))))
             (original (copy-tree error))
             (calls 0) pending received)
        (setq-local weft-agent--session "saved")
        (cl-labels ((send (&rest args) (cl-incf calls) (setq pending args)))
          (weft-agent--send-request
           #'send :client client :request '((:method . "session/prompt"))
           :on-failure (lambda (value raw) (setq received (list value raw))))
          (should (= calls 1))
          (funcall (plist-get pending :on-failure) error :raw))
        (should (= calls 1))
        (should (equal error original))
        (should (eq handlers (map-elt client :notification-handlers)))
        (should (eq (cadr received) :raw))
        (if (memq kind '(provider direct))
            (should (equal (car received) original))
          (should (string-match-p "weft-agent-reconnect" (map-elt (car received) 'message)))
          (should (equal (map-elt (car received) 'data) (map-elt original 'data))))))))

(ert-deftest weft-agent-reconnect-preserves-draft-history-and-queued-prompts ()
  (let ((old (generate-new-buffer " *weft-reconnect-old*"))
        (new (generate-new-buffer " *weft-reconnect-new*"))
        (history (make-ring 5))
        opened inserted callback displayed)
    (unwind-protect
        (progn
          (ring-insert history "rejected prompt")
          (with-current-buffer new
            (setq-local agent-shell--state
                        (list (cons :pending-prompts '("replacement follow-up")))))
          (with-current-buffer old
            (setq-local weft-agent--target "codex"
                        weft-agent--session "owner/saved"
                        weft-agent--directory "/tmp/"
                        weft-agent--agent "codex"
                        term-panel-group "work"
                        comint-input-ring history
                        agent-shell--state '((:pending-prompts . ("queued follow-up" "another follow-up"))))
            (cl-letf (((symbol-function 'shell-maker-busy) (lambda () nil))
                      ((symbol-function 'agent-shell--prompt-input) (lambda () "unsent draft"))
                      ((symbol-function 'weft-agent-start)
                       (lambda (&rest args)
                         (should (buffer-live-p old))
                         (setq opened args)
                         new))
                      ((symbol-function 'agent-shell-subscribe-to)
                       (lambda (&rest args)
                         (should (eq (plist-get args :event) 'init-finished))
                         (setq callback (plist-get args :on-event))
                         :subscription))
                      ((symbol-function 'agent-shell-unsubscribe) (lambda (&rest _) nil))
                      ((symbol-function 'agent-shell-insert)
                       (lambda (&rest args) (setq inserted args) nil))
                      ((symbol-function 'weft-agent--save-safely) #'ignore)
                      ((symbol-function 'pop-to-buffer) #'ignore))
              (weft-agent-reconnect)))
          (should (equal opened '("codex" "owner/saved" "/tmp/" "codex" t)))
          (should-not (buffer-local-value 'term-panel-group new))
          (should (buffer-live-p old))
          (should-not inserted)
          (with-current-buffer new
            (cl-letf (((symbol-function 'agent-shell-initialized-p) (lambda () nil)))
              (funcall callback nil))
            (should (buffer-live-p old))
            (cl-letf (((symbol-function 'agent-shell-initialized-p) (lambda () t))
                      ((symbol-function 'agent-shell--prompt-input) (lambda () "unsent draft"))
                      ((symbol-function 'agent-shell-unsubscribe) (lambda (&rest _) nil))
                      ((symbol-function 'agent-shell-insert)
                       (lambda (&rest args) (setq inserted args)))
                      ((symbol-function 'agent-shell--prompt-queue-display)
                       (lambda (&rest _) (setq displayed t)))
                      ((symbol-function 'agent-shell--prompt-queue-process-next)
                       (lambda () (ert-fail "Recovery submitted queued work")))
                      ((symbol-function 'weft-agent--save-safely) #'ignore))
              (funcall callback nil))
            (should-not (buffer-live-p old))
            (should (equal term-panel-group "work"))
            (should (eq comint-input-ring history))
            (should (equal (map-elt agent-shell--state :pending-prompts)
                           '("queued follow-up" "another follow-up" "replacement follow-up")))
            (should displayed)
            (should (equal (plist-get inserted :text) "unsent draft"))
            (should-not (plist-get inserted :submit))))
      (dolist (buffer (list old new))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest weft-agent-reconnect-retains-tab-on-start-failure ()
  (with-temp-buffer
    (setq-local weft-agent--target "codex" weft-agent--session "saved"
                comint-input-ring nil)
    (let ((old (current-buffer)))
      (cl-letf (((symbol-function 'shell-maker-busy) (lambda () nil))
                ((symbol-function 'agent-shell--prompt-input) (lambda () "draft"))
                ((symbol-function 'weft-agent-start) (lambda (&rest _) (error "Unavailable"))))
        (should-error (weft-agent-reconnect))
        (should (buffer-live-p old))))))

(defmacro weft-agent-test--with-state (&rest body)
  (declare (indent 0))
  `(let* ((directory (make-temp-file "weft-agent-test-" t))
          (weft-agent-state-file (expand-file-name "tabs.json" directory))
          (weft-agent--records nil)
          (weft-agent--loaded nil)
          (weft-agent-mode t)
          (weft-agent--stopping nil))
     (unwind-protect (progn ,@body)
       (delete-directory directory t))))

(defun weft-agent-test--record (session)
  `((target . "redfish/codex") (session . ,session)
    (directory . "/tmp/") (name . ,(concat "agent-" session)) (used . 1)))

(ert-deftest weft-agent-state-roundtrip ()
  (weft-agent-test--with-state
    (let ((records (list (weft-agent-test--record "owner/session-1")
                         (weft-agent-test--record "owner/session-2"))))
      (weft-agent--write-records records)
      (weft-agent--read)
      (should (equal weft-agent--records records))
      (should (= (file-modes weft-agent-state-file) #o600)))))

(ert-deftest weft-agent-state-unicode-does-not-prompt ()
  (weft-agent-test--with-state
    (let ((records '(((target . "codex") (session . "owner/unicode")
                      (directory . "/tmp/") (name . "Codex · café — 日本語")))))
      (cl-letf (((symbol-function 'select-safe-coding-system-interactively)
                 (lambda (&rest _) (ert-fail "Tab persistence requested an encoding"))))
        (let ((coding-system-for-write 'us-ascii))
          (weft-agent--write-records records)))
      (weft-agent--read)
      (should (equal weft-agent--records records)))))

(ert-deftest weft-agent-autosave-defers-in-minibuffer ()
  (let ((weft-agent-mode t))
    (cl-letf (((symbol-function 'minibuffer-depth) (lambda () 1))
              ((symbol-function 'weft-agent-save)
               (lambda () (ert-fail "Autosave entered an active minibuffer"))))
      (weft-agent--save-safely))))

(ert-deftest weft-agent-invalid-state-is-preserved ()
  (weft-agent-test--with-state
    (with-temp-file weft-agent-state-file (insert "[{\"target\":42}]"))
    (should-error (weft-agent--read))
    (should-not weft-agent--loaded)
    (with-temp-buffer
      (insert-file-contents weft-agent-state-file)
      (should (equal (buffer-string) "[{\"target\":42}]")))))

(ert-deftest weft-agent-restore-keeps-unavailable-references ()
  (weft-agent-test--with-state
    (let ((records (list (weft-agent-test--record "owner/offline"))))
      (weft-agent--write-records records)
      (cl-letf (((symbol-function 'weft-agent--buffers) (lambda () nil))
                ((symbol-function 'weft-agent-start)
                 (lambda (&rest _) (error "Peer unavailable"))))
        (weft-agent-restore)
        (weft-agent-save))
      (setq weft-agent--loaded nil)
      (weft-agent--read)
      (should (equal records weft-agent--records)))))

(ert-deftest weft-agent-restore-loads-id-without-prompt ()
  (weft-agent-test--with-state
    (require 'agent-shell)
    (let* ((record (weft-agent-test--record "owner/saved"))
           (buffer (generate-new-buffer " *weft-agent-restore-test*"))
           (opened nil))
      (unwind-protect
          (progn
            (weft-agent--write-records (list record))
            (cl-letf (((symbol-function 'weft-agent--buffers)
                       (lambda () (when (buffer-local-value 'weft-agent--target buffer)
                                    (list buffer))))
                      ((symbol-function 'agent-shell-start)
                       (lambda (&rest args) (setq opened args) buffer))
                      ((symbol-function 'agent-shell-subscribe-to) (lambda (&rest _) nil))
                      ((symbol-function 'agent-shell-send-input)
                       (lambda (&rest _) (ert-fail "Restore sent a prompt"))))
              (weft-agent-restore)
              (should (equal (plist-get opened :session-id) "owner/saved"))
              (should (equal (buffer-local-value 'weft-agent--session buffer) "owner/saved"))
              (setq opened nil)
              (weft-agent-restore)
              (should-not opened)))
        (let ((weft-agent--stopping t)) (kill-buffer buffer))))))

(ert-deftest weft-agent-restore-reopens-every-open-conversation ()
  (weft-agent-test--with-state
    (let ((sessions '("a" "b" "c" "d" "e" "f"))
          opened)
      (weft-agent--write-records
       (mapcar (lambda (entry)
                 (let ((record (copy-tree (weft-agent-test--record (car entry)))))
                   (setf (alist-get 'used record nil t) (cdr entry))
                   record))
               (cons '("unprompted")
                     (seq-map-indexed (lambda (session index) (cons session (1+ index)))
                                      sessions))))
      (cl-letf (((symbol-function 'weft-agent--buffers) (lambda () nil))
                ((symbol-function 'weft-agent-start)
                 (lambda (_target session &rest _)
                   (push session opened)
                   (error "Peer unavailable"))))
        (weft-agent-restore)
        (weft-agent-save))
      (should (equal (nreverse opened) sessions))
      (setq weft-agent--loaded nil)
      (weft-agent--read)
      (should (equal (mapcar (lambda (record) (alist-get 'session record))
                             weft-agent--records)
                     sessions)))))

(ert-deftest weft-agent-loaded-conversation-reopens-unless-dismissed ()
  (dolist (dismissed '(nil t))
    (weft-agent-test--with-state
      (with-temp-buffer
        (let ((tab (current-buffer)) handlers)
          (cl-letf (((symbol-function 'weft-agent--buffers) (lambda () (list tab)))
                    ((symbol-function 'weft-agent--prune-failed-tabs) #'ignore)
                    ((symbol-function 'agent-shell-subscribe-to)
                     (lambda (&rest args)
                       (push (cons (plist-get args :event) (plist-get args :on-event))
                             handlers))))
            (setq-local weft-agent--target "redfish/codex"
                        weft-agent--session "owner/loaded"
                        weft-agent--directory "/tmp/"
                        weft-agent--dismissed dismissed)
            (weft-agent--track tab)
            (should-not (weft-agent--reopenable weft-agent--records))
            (funcall (alist-get 'session-restored handlers) nil)
            (should (eq (not dismissed)
                        (and (weft-agent--reopenable weft-agent--records) t))))
          (let ((weft-agent--stopping t))
            (remove-hook 'kill-buffer-hook #'weft-agent--on-kill t)))))))

(ert-deftest weft-agent-ended-conversations-are-not-reopened ()
  (dolist (ending '(clear dismiss kill))
    (weft-agent-test--with-state
      (weft-agent--write-records (list (weft-agent-test--record "owner/old")))
      (weft-agent--read)
      (let ((tab (generate-new-buffer " *weft-ended*"))
            (replacement (generate-new-buffer " *weft-ended-replacement*")))
        (unwind-protect
            (cl-letf (((symbol-function 'weft-agent--buffers)
                       (lambda ()
                         (seq-filter (lambda (buffer)
                                       (and (buffer-live-p buffer)
                                            (buffer-local-value 'weft-agent--target buffer)))
                                     (list tab replacement))))
                      ((symbol-function 'weft-agent--prune-failed-tabs) #'ignore))
              (with-current-buffer tab
                (setq-local weft-agent--target "redfish/codex"
                            weft-agent--session "owner/old"
                            weft-agent--directory "/tmp/"
                            weft-agent--used 5
                            agent-shell--state '((:session . ((:id . "owner/old"))))))
              (pcase ending
                ('clear (with-current-buffer tab
                          (setq agent-shell--state '((:session . ((:id . "owner/new"))))))
                        (weft-agent-save))
                ('dismiss (weft-agent-dismiss tab))
                ('kill (with-current-buffer replacement
                         (setq-local weft-agent--target "redfish/codex"
                                     weft-agent--session "owner/old"
                                     weft-agent--directory "/tmp/"))
                       (with-current-buffer tab
                         (setq weft-agent--replacement replacement)
                         (add-hook 'kill-buffer-hook #'weft-agent--on-kill nil t))
                       (kill-buffer tab)
                       (weft-agent-save)
                       (should-not (buffer-live-p replacement))))
              (setq weft-agent--loaded nil)
              (weft-agent--read)
              (should-not (weft-agent--reopenable weft-agent--records)))
          (let ((weft-agent--stopping t))
            (mapc (lambda (buffer) (when (buffer-live-p buffer) (kill-buffer buffer)))
                  (list tab replacement))))))))

(ert-deftest weft-agent-close-forgets-only-closed-tab ()
  (weft-agent-test--with-state
    (let* ((first (weft-agent-test--record "owner/one"))
           (second (weft-agent-test--record "owner/two")))
      (weft-agent--write-records (list first second))
      (weft-agent--read)
      (with-temp-buffer
        (setq-local weft-agent--target "redfish/codex"
                    weft-agent--session "owner/one")
        (weft-agent--on-kill))
      (setq weft-agent--loaded nil)
      (weft-agent--read)
      (should (equal weft-agent--records (list second))))))

(ert-deftest weft-agent-shutdown-does-not-forget-tabs ()
  (weft-agent-test--with-state
    (let ((records (list (weft-agent-test--record "owner/saved"))))
      (weft-agent--write-records records)
      (weft-agent--read)
      (cl-letf (((symbol-function 'weft-agent--buffers) (lambda () nil)))
        (weft-agent--shutdown))
      (with-temp-buffer
        (setq-local weft-agent--target "redfish/codex"
                    weft-agent--session "owner/saved")
        (weft-agent--on-kill))
      (setq weft-agent--loaded nil)
      (weft-agent--read)
      (should (equal records weft-agent--records)))))

(ert-deftest weft-agent-bridge-launches-locally ()
  (require 'agent-shell)
  (let ((weft-program (executable-find "cat"))
        (agent-shell-command-prefix '("ssh" "must-not-connect")))
    (should weft-program)
    (with-temp-buffer
      (setq-local default-directory "/ssh:redfish:/home/nehrbash/project/")
      (let* ((config (weft-agent--config "redfish/codex"))
             (client (funcall (map-elt config :client-maker) (current-buffer)))
             process stderr)
        (unwind-protect
            (progn
              (should (equal (map-elt client :command) weft-program))
              (should (equal (map-elt client :command-params)
                             '("acp" "--observe" "redfish/codex")))
              (should (eq (map-elt client :context-buffer) (current-buffer)))
              (map-put! client :command-params nil)
              (acp--start-client :client client)
              (setq process (map-elt client :process)
                    stderr (get-buffer (format "acp-client-stderr(%s)-%s"
                                               weft-program (map-elt client :instance-count))))
              (should (process-live-p process))
              (should (integerp (process-id process)))
              (should-not (process-get process 'remote-pid))
              (should (equal (process-command process) (list weft-program)))
              (should (equal default-directory "/ssh:redfish:/home/nehrbash/project/")))
          (when (processp process)
            (set-process-sentinel process #'ignore)
            (delete-process process))
          (when (buffer-live-p stderr) (kill-buffer stderr)))))))

(ert-deftest weft-agent-local-launch-does-not-change-other-clients ()
  (let ((default-directory "/ssh:redfish:/home/nehrbash/project/")
        captured)
    (weft-agent--start-local-client
     (lambda (&rest _) (setq captured default-directory))
     :client '((:command . "codex-acp")))
    (should (equal captured default-directory))))

(ert-deftest weft-agent-observer-acknowledges-only-accepted-push ()
  (with-temp-buffer
    (setq-local weft-agent--target "redfish/codex")
    (let* ((request '((id . "push-1") (method . "session/push")))
           (state '((:client . test-client)
                    (:active-requests . (((:method . "session/push") (:id . "push-1"))))))
           (sent nil))
      (cl-letf (((symbol-function 'acp-send-notification)
                 (lambda (&rest arguments) (push arguments sent))))
        (weft-agent--observer-ready :state state :acp-request request)
        (should (= 1 (length sent)))
        (should (equal (map-nested-elt (plist-get (car sent) :notification)
                                       '(:params requestId)) "push-1"))
        (setq sent nil)
        (weft-agent--observer-ready :state '((:active-requests . nil)) :acp-request request)
        (should-not sent)
        (setq weft-agent--target nil)
        (weft-agent--observer-ready :state state :acp-request request)
        (should-not sent)))))

(ert-deftest weft-agent-resume-failure-cannot-create-a-conversation ()
  (with-temp-buffer
    (setq-local weft-agent--target "redfish/codex"
                weft-agent--session "owner/saved")
    (let (failure reported)
      (cl-letf (((symbol-function 'agent-shell--make-error-handler)
                 (lambda (&rest _) (lambda (error _raw) (setq reported error)))))
        (weft-agent--strict-resume
         (lambda (&rest args) (setq failure (plist-get args :on-failure)))
         :shell-buffer (current-buffer) :session-id "owner/saved")
        (should (functionp failure))
        (funcall failure)
        (should (string-match-p "reference is retained" (alist-get 'message reported)))
        (should (equal weft-agent--session "owner/saved"))))))

(ert-deftest weft-agent-local-profile-preserves-launch-context ()
  (require 'agent-shell)
  (let ((directory (make-temp-file "weft-project-" t))
        requests)
    (unwind-protect
        (with-temp-buffer
          (setq default-directory (file-name-as-directory directory))
          (setq-local agent-shell--state '((:agent-config . ((:identifier . codex)))))
          (cl-letf (((symbol-function 'weft-agent--request)
                     (lambda (request)
                       (push request requests)
                       (json-parse-string (json-serialize request)
                                          :object-type 'alist :array-type 'list :false-object :false)))
                    ((symbol-function 'agent-shell--mcp-servers)
                     (lambda () [((name . "fixture") (command . "fixture-mcp"))])))
            (let* ((client `((:command . ,(executable-find "cat"))
                             (:command-params . ("--"))
                             (:environment-variables . ("TOKEN=private" "EMPTY="))))
                   (bridge (weft-agent--local-client client (current-buffer)))
                   (profile (car requests)))
              (should (equal (alist-get 'cwd profile) (file-truename directory)))
              (should (member "TOKEN=private" (append (alist-get 'environment profile) nil)))
              (should (member "EMPTY=" (append (alist-get 'environment profile) nil)))
              (should (equal (alist-get 'argv profile) (vector (executable-find "cat") "--")))
              (should (equal (alist-get 'mcpServers profile)
                             [((name . "fixture") (command . "fixture-mcp"))]))
              (should (equal (map-elt bridge :command) weft-program))
              (should-not (member "TOKEN=private" (map-elt bridge :command-params)))
              (weft-agent--local-client client (current-buffer))
              (should (= (length requests) 1)))))
      (delete-directory directory t))))

(ert-deftest weft-agent-environment-preserves-unsets-and-first-value ()
  (let ((process-environment '("KEEP=base" "DROP=base" "OVERRIDE=base")))
    (should (equal (weft-agent--environment '("DROP" "OVERRIDE=first" "OVERRIDE=second"))
                   ["KEEP=base" "OVERRIDE=first"]))))

(ert-deftest weft-agent-profiles-separate-projects-and-reuse-equal-inputs ()
  (require 'agent-shell)
  (let ((first (make-temp-file "weft-project-a-" t))
        (second (make-temp-file "weft-project-b-" t))
        targets)
    (unwind-protect
        (cl-letf (((symbol-function 'weft-agent--request)
                   (lambda (request)
                     (push (alist-get 'name request) targets)
                     (json-parse-string (json-serialize request) :object-type 'alist
                                        :array-type 'list :false-object :false))))
          (dolist (directory (list first second first))
            (with-temp-buffer
              (setq default-directory (file-name-as-directory directory))
              (setq-local agent-shell--state '((:agent-config . ((:identifier . codex)))))
              (weft-agent--local-client `((:command . ,(executable-find "cat"))) (current-buffer))))
          (should (equal (car targets) (nth 2 targets)))
          (should-not (equal (car targets) (cadr targets))))
      (delete-directory first t)
      (delete-directory second t))))

(ert-deftest weft-agent-creation-resolves-secrets-only-at-initialization ()
  (require 'agent-shell)
  (weft-agent-test--with-state
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (let* ((weft-agent-auto-host '(codex))
             (agent-shell-command-prefix nil)
             (lookups 0)
             (maker (lambda (_)
                      `((:command . "cat")
                        (:environment-variables . (("TOKEN" . ,(lambda ()
                                                                 (cl-incf lookups)
                                                                 "secret")))))))
             (config `((:identifier . codex) (:client-maker . ,maker)
                       (:default-session-mode-id . "agent-full-access")
                       (:default-model-id . "test-model"))))
        (setq-local agent-shell--state
                    (agent-shell--make-state :buffer (current-buffer)
                                             :agent-config config :client-maker maker))
        (funcall maker (current-buffer))
        (funcall maker (current-buffer))
        (should (= lookups 0))
        (cl-letf (((symbol-function 'agent-shell--update-bootstrapping-fragment) #'ignore)
                  ((symbol-function 'agent-shell--emit-event) #'ignore)
                  ((symbol-function 'weft-agent--local-client)
                   (lambda (client _)
                     (should (equal (map-elt client :environment-variables) '("TOKEN=secret")))
                     (setq-local weft-agent--target "emacs-test")
                     '((:weft-local-directory . "/tmp/")))))
          (agent-shell--initialize-client)
          (should (= lookups 1))
          (should (equal (map-nested-elt agent-shell--state '(:agent-config :default-model-id))
                         "test-model"))
          (should (equal (map-nested-elt agent-shell--state '(:agent-config :default-session-mode-id))
                         "agent-full-access"))
          (should-not (map-elt config :weft-target))
          (should (memq #'weft-agent--on-kill kill-buffer-hook)))))))

(ert-deftest weft-agent-creation-keeps-native-resumes-direct ()
  (require 'agent-shell)
  (let ((config '((:identifier . codex) (:client-maker . ignore))))
    (dolist (extra '((:session-id "native") (:fork-session-id "native")))
      (apply #'weft-agent--start
             (lambda (&rest args)
               (should (map-elt (plist-get args :config) :weft-direct)))
             :config config extra))
    (should-not (map-elt config :weft-direct))))

(ert-deftest weft-agent-creation-checks-effective-transport ()
  (require 'agent-shell)
  (let ((weft-agent-mode t) (weft-agent-auto-host '(codex)))
    (dolist (remote '(nil t))
      (with-temp-buffer
        (setq-local default-directory (if remote "/ssh:host:/project/" "/tmp/")
                    agent-shell-command-prefix (unless remote '("ssh" "host"))
                    agent-shell--state '((:agent-config . ((:identifier . codex)))
                                         (:client . ((:command . "cat")))))
        (cl-letf (((symbol-function 'weft-agent--local-client)
                   (lambda (&rest _) (ert-fail "Explicit transport was hosted"))))
          (weft-agent--initialize-client)
          (should-not weft-agent--target))))))

(ert-deftest weft-agent-reload-tracks-the-replacement-once ()
  (require 'agent-shell)
  (weft-agent-test--with-state
    (with-temp-buffer
      (let ((weft-agent-auto-host '(codex)) (agent-shell-command-prefix nil)
            (subscriptions 0))
        (setq-local agent-shell--state
                    '((:agent-config . ((:identifier . codex) (:weft-target . "emacs-saved")))
                      (:client . ((:command . "cat")))))
        (cl-letf (((symbol-function 'weft-agent--bridge-client)
                   (lambda (target _) (should (equal target "emacs-saved")) '((:weft-local-directory . "/tmp/"))))
                  ((symbol-function 'agent-shell-subscribe-to)
                   (lambda (&rest _) (cl-incf subscriptions))))
          (weft-agent--initialize-client)
          (weft-agent--track (current-buffer))
          (should (= subscriptions 4))
          (should (memq #'weft-agent--on-kill kill-buffer-hook)))))))

(ert-deftest weft-agent-profile-failure-does-not-start-directly ()
  (require 'agent-shell)
  (with-temp-buffer
    (setq-local agent-shell--state '((:agent-config . ((:identifier . codex)))))
    (cl-letf (((symbol-function 'weft-agent--request) (lambda (_) (error "Broker unavailable"))))
      (should-error (weft-agent--local-client `((:command . ,(executable-find "cat")))
                                              (current-buffer)))
      (should-not weft-agent--target))))

(ert-deftest weft-agent-restored-config-keeps-provider-defaults ()
  (require 'agent-shell)
  (let* ((config '((:identifier . codex) (:default-model-id . "preferred")
				   (:default-session-mode-id . "agent-full-access") (:client-maker . ignore)))
         (weft-agent-mode t) (weft-agent-auto-host '(codex)))
    (cl-letf (((symbol-function 'agent-shell--resolve-config-designator)
			   (lambda (agent) (should (eq agent 'codex)) config)))
      (let ((restored (weft-agent--config "emacs-saved" "codex")))
        (should (equal (map-elt restored :default-model-id) "preferred"))
        (should (equal (map-elt restored :weft-target) "emacs-saved"))
        (should-not (map-elt config :weft-target))
        (weft-agent--start
         (lambda (&rest args) (should (eq (plist-get args :config) restored)))
         :config restored)))))

;;; weft-agent-tests.el ends here

(defmacro weft-agent-test--focusing (rows &rest body)
  "Run BODY with the broker listing ROWS and display side effects recorded."
  (declare (indent 1))
  `(let (shown started)
     (cl-letf (((symbol-function 'weft--call)
                (lambda (&rest _) (json-encode (list (cons 'sessions (vconcat ,rows))))))
               ((symbol-function 'agent-shell--display-buffer)
                (lambda (buffer) (push buffer shown)))
               ((symbol-function 'select-frame-set-input-focus) #'ignore)
               ((symbol-function 'get-buffer-window) (lambda (&rest _) (selected-window)))
               ((symbol-function 'weft-agent-start)
                (lambda (&rest args)
                  (push args started)
                  (let ((buffer (generate-new-buffer " weft-started")))
                    (with-current-buffer buffer
                      (setq-local weft-agent--target (car args)
                                  weft-agent--session (cadr args)))
                    buffer))))
       ,@body)))

(ert-deftest weft-agent-focus-session-shows-open-tab ()
  (weft-agent-test--with-state
    (let ((tab (generate-new-buffer " weft-tab")))
      (unwind-protect
          (progn
            (with-current-buffer tab
              (setq-local weft-agent--target "emacs-1" weft-agent--session "owner:a"))
            (weft-agent-test--focusing
                '(((sessionId . "owner:a") (profile . "emacs-1") (cwd . "/tmp/")
                   (providerSessionId . "native-a")))
              (should (eq tab (weft-agent-focus-session "claude:native-a")))
              (should (equal shown (list tab)))
              (should-not started)))
        (kill-buffer tab)))))

(ert-deftest weft-agent-focus-session-opens-hosted-session ()
  (weft-agent-test--with-state
    (weft-agent-test--focusing
        '(((sessionId . "owner:b") (profile . "emacs-2") (cwd . "/tmp/")
           (providerSessionId . "native-b")))
      (let ((buffer (weft-agent-focus-session "codex:native-b")))
        (unwind-protect
            (progn
              (should (equal (car started) '("emacs-2" "owner:b" "/tmp/" nil)))
              (should (equal shown (list buffer))))
          (kill-buffer buffer))))))

(ert-deftest weft-agent-focus-session-leaves-unhosted-sessions ()
  (weft-agent-test--with-state
    (weft-agent-test--focusing '()
      (should-error (weft-agent-focus-session "claude:terminal") :type 'user-error)
      (should-not started))))

(ert-deftest weft-agent-reconnect-retries-failed-replacement ()
  (let ((old (generate-new-buffer " *weft-old*"))
        (new (generate-new-buffer " *weft-failed*"))
        retried)
    (unwind-protect
        (cl-letf (((symbol-function 'shell-maker-busy) (lambda () nil))
                  ((symbol-function 'process-live-p) (lambda (_) t)))
          (with-current-buffer new
            (setq-local weft-agent--target "codex" weft-agent--session "saved"
                        weft-agent--restore-error '((message . "busy"))
                        agent-shell--state nil
                        weft-agent--resume (lambda () (setq retried (current-buffer)))))
          (with-current-buffer old
            (setq-local weft-agent--target "codex" weft-agent--session "saved"
                        weft-agent--replacement new)
            (weft-agent-reconnect))
          (should (eq retried new)))
      (kill-buffer old)
      (kill-buffer new))))

(ert-deftest weft-agent-reconnect-follows-failed-handshake ()
  (with-temp-buffer
    (let* ((client `((:weft-local-directory . "/") (:process . :process)
                     (:context-buffer . ,(current-buffer))))
           scheduled)
      (setq-local agent-shell--state `((:client . ,client)))
      (cl-letf (((symbol-function 'weft-agent--schedule-reconnect)
                 (lambda () (setq scheduled (current-buffer)))))
        (weft-agent--client-ended
         (lambda (&rest _) (setf (map-elt agent-shell--state :client) nil))
         :client client)
        (should (eq scheduled (current-buffer)))
        (setq scheduled nil)
        (weft-agent--client-ended #'ignore :client client)
        (should-not scheduled)))))

(ert-deftest weft-agent-reconnect-replaces-failed-replacement-without-client ()
  (let ((old (generate-new-buffer " *weft-old*"))
        (new (generate-new-buffer " *weft-failed*"))
        restarted)
    (unwind-protect
        (cl-letf (((symbol-function 'shell-maker-busy) (lambda () nil))
                  ((symbol-function 'acp-shutdown)
                   (lambda (&rest _) (error "acp-shutdown: :client is required")))
                  ((symbol-function 'weft-agent-start)
                   (lambda (&rest _) (setq restarted t) (error "Broker unavailable"))))
          (with-current-buffer new
            (setq-local weft-agent--target "codex" weft-agent--session "saved"
                        agent-shell--state '((:client))))
          (with-current-buffer old
            (setq-local weft-agent--target "codex" weft-agent--session "saved"
                        weft-agent--replacement new agent-shell--state nil)
            (should-error (weft-agent-reconnect))
            (should restarted)
            (should-not (buffer-live-p new))))
      (kill-buffer old)
      (kill-buffer new))))

(ert-deftest weft-agent-automatic-reconnect-defers-and-stops ()
  (with-temp-buffer
    (setq-local weft-agent--session "saved")
    (let ((weft-agent-mode t) (weft-agent-auto-reconnect t)
          callback arguments delay (attempts 0) (busy t))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (seconds _repeat fn &rest args)
                   (setq delay seconds callback fn arguments args) :timer))
                ((symbol-function 'timerp) (lambda (value) (eq value :timer)))
                ((symbol-function 'shell-maker-busy) (lambda () busy))
                ((symbol-function 'weft-agent-reconnect)
                 (lambda () (cl-incf attempts) (error "Unavailable"))))
        (weft-agent--schedule-reconnect)
        (should (= delay 1))
        (funcall callback (car arguments))
        (should (= attempts 0))
        (setq busy nil)
        (dotimes (_ 12) (funcall callback (car arguments)))
        (should (= attempts 12))
        (should (= delay 30))
        (should-not weft-agent--retry-timer)
        (weft-agent--schedule-reconnect)
        (should-not weft-agent--retry-timer)))))

(ert-deftest weft-agent-resume-retry-preserves-native-callback ()
  (with-temp-buffer
    (setq-local weft-agent--target "codex" weft-agent--session "saved")
    (let ((weft-agent-mode nil) received reported
          (callback #'ignore))
      (cl-letf (((symbol-function 'agent-shell--make-error-handler)
                 (lambda (&rest _) (lambda (error _) (setq reported error)))))
        (weft-agent--strict-resume
         (lambda (&rest args) (setq received args))
         :shell-buffer (current-buffer) :session-id "saved" :on-session-init callback)
        (setq weft-agent--restore-error '((message . "Session is busy; attach when idle")))
        (funcall (plist-get received :on-failure))
        (should (string-match-p "Session is busy" (map-elt reported 'message)))
        (funcall weft-agent--resume)
        (should (eq callback (plist-get received :on-session-init)))
        (should (equal "saved" (plist-get received :session-id)))))))

(ert-deftest weft-agent-replacement-failure-keeps-original-owner ()
  (dolist (failure '(dead invalidated))
    (let ((original (generate-new-buffer " *weft-original*"))
          (failed (generate-new-buffer " *weft-failed*"))
          (replacement (generate-new-buffer " *weft-replacement*"))
          source)
      (unwind-protect
          (progn
            (with-current-buffer original
              (setq-local weft-agent--target "codex" weft-agent--session "saved"
                          weft-agent--replacement failed agent-shell--state nil))
            (with-current-buffer failed
              (setq-local weft-agent--target "codex" weft-agent--session "saved"
                          weft-agent--origin original agent-shell--state nil
                          weft-agent--restore-error
                          '((data . ((weft . ((reason . "not-initialized"))))))
                          weft-agent--resume (lambda () (ert-fail "Invalid attachment reused")))
              (cl-letf (((symbol-function 'shell-maker-busy) (lambda () nil))
                        ((symbol-function 'process-live-p) (lambda (_) (eq failure 'invalidated)))
                        ((symbol-function 'acp-shutdown) #'ignore)
                        ((symbol-function 'weft-agent-start)
                         (lambda (&rest _) (setq source (current-buffer)) replacement))
                        ((symbol-function 'agent-shell-subscribe-to) #'ignore)
                        ((symbol-function 'pop-to-buffer) #'ignore))
                (weft-agent-reconnect)))
            (should (eq source original))
            (should (eq (buffer-local-value 'weft-agent--origin replacement) original))
            (should (buffer-live-p original)))
        (dolist (buffer (list original failed replacement)) (kill-buffer buffer))))))

(ert-deftest weft-agent-active-restore-keeps-provider-settings-and-warns-on-gap ()
  (with-temp-buffer
    (setq-local agent-shell--state nil)
    (let (sent warning success)
      (cl-letf (((symbol-function 'agent-shell--update-bootstrapping-fragment)
                 (lambda (&rest args) (setq warning args)))
                ((symbol-function 'agent-shell--make-boxed-message)
                 (lambda (&rest args) (plist-get args :text))))
        (weft-agent--send-request
         (lambda (&rest args) (setq sent args))
         :client '((:weft-local-directory . "/tmp/"))
         :request '((:method . "session/load") (:params . ((sessionId . "saved"))))
         :on-success (lambda (_)
                       (should (map-elt agent-shell--state :set-model))
                       (should (map-elt agent-shell--state :set-session-mode))
                       (should (map-elt agent-shell--state :set-config-options))
                       (setq success t)))
        (should (eq t (map-nested-elt (plist-get sent :request)
                                      '(:params _meta weft allowHistoryGap))))
        (funcall (plist-get sent :on-success)
                 '((_meta . ((weft . ((activeTurn . t) (historyGap . t)))))))
        (should success)
        (should (string-match-p "Earlier history is unavailable" (plist-get warning :body)))))))

(ert-deftest weft-agent-cleanup-removes-only-empty-failed-duplicates ()
  (weft-agent-test--with-state
    (let* ((kinds '(healthy empty draft queued active initialized live origin unrelated refused initializing))
           (buffers (mapcar (lambda (kind) (generate-new-buffer (format " *weft-cleanup-%s*" kind))) kinds))
           (healthy (car buffers))
           (origin (nth 7 buffers))
           (weft-agent--records (list (weft-agent-test--record "saved"))))
      (unwind-protect
          (cl-letf (((symbol-function 'process-live-p) (lambda (p) (eq p :live)))
                    ((symbol-function 'agent-shell-initialized-p)
                     (lambda () (memq (current-buffer) (list healthy (nth 5 buffers)))))
                    ((symbol-function 'shell-maker-busy) (lambda () nil))
                    ((symbol-function 'agent-shell--prompt-input)
                     (lambda () (when (eq (current-buffer) (nth 2 buffers)) "keep draft"))))
            (cl-mapc
             (lambda (kind buffer)
               (with-current-buffer buffer
                 (setq-local weft-agent--target "redfish/codex"
                             weft-agent--session (if (eq kind 'unrelated) "other" "saved")
                             agent-shell--state
                             `((:client . ((:process . ,(when (memq kind '(healthy live)) :live))))
                               (:pending-prompts . ,(when (eq kind 'queued) '("queued work")))
                               (:active-requests . ,(cond ((eq kind 'active) '(((:method . "session/prompt"))))
                                                         ((eq kind 'initializing) '(((:method . "initialize"))))))))
                 (when (eq kind 'refused) (setq-local kill-buffer-query-functions (list (lambda () nil))))
                 (add-hook 'kill-buffer-hook #'weft-agent--on-kill nil t)))
             kinds buffers)
            (with-current-buffer healthy (setq weft-agent--origin origin))
            (let ((names (mapcar #'buffer-name (list (nth 1 buffers) (nth 10 buffers)))))
              (should (equal (sort (weft-agent--prune-failed-tabs healthy) #'string<)
                             (sort names #'string<))))
            (should (equal weft-agent--records (list (weft-agent-test--record "saved"))))
            (should-not (buffer-live-p (nth 1 buffers)))
            (should-not (buffer-live-p (nth 10 buffers)))
            (dolist (buffer (cons healthy (butlast (cddr buffers)))) (should (buffer-live-p buffer)))
            (should-not (weft-agent--prune-failed-tabs healthy)))
        (let ((weft-agent--stopping t))
          (dolist (buffer buffers)
            (when (buffer-live-p buffer)
              (with-current-buffer buffer
                (setq-local kill-buffer-query-functions nil)
                (kill-buffer buffer)))))))))

(ert-deftest weft-agent-cleanup-requires-a-connected-replacement ()
  (with-temp-buffer
    (setq-local weft-agent--target "codex" weft-agent--session "saved"
                agent-shell--state nil)
    (cl-letf (((symbol-function 'agent-shell-initialized-p) (lambda () t))
              ((symbol-function 'weft-agent--buffers) (lambda () (ert-fail "No healthy connection"))))
      (should-not (weft-agent--prune-failed-tabs (current-buffer))))))

(ert-deftest weft-agent-reconnect-reuses-windows-without-stealing-focus ()
  (dolist (switch-away '(nil t))
    (let ((old (generate-new-buffer " *weft-window-old*"))
          (new (generate-new-buffer " *weft-window-new*"))
          (other (generate-new-buffer " *weft-window-other*"))
          callback)
      (unwind-protect
          (save-window-excursion
            (delete-other-windows)
            (let* ((window (selected-window))
                   (sibling (split-window-right)))
              (set-window-buffer window old)
              (set-window-buffer sibling other)
              (set-window-dedicated-p window t)
              (with-current-buffer old
                (setq-local weft-agent--target "codex" weft-agent--session "saved"
                            agent-shell--state nil comint-input-ring (make-ring 5))
                (cl-letf (((symbol-function 'shell-maker-busy) (lambda () nil))
                          ((symbol-function 'weft-agent-start)
                           (lambda (_target _session _directory _agent no-focus)
                             (should no-focus)
                             new))
                          ((symbol-function 'agent-shell-subscribe-to)
                           (lambda (&rest args) (setq callback (plist-get args :on-event))))
                          ((symbol-function 'pop-to-buffer)
                           (lambda (&rest _) (ert-fail "Reconnect opened a window"))))
                  (weft-agent-reconnect)))
              (should (eq (window-buffer window) old))
              (should (= (length (window-list)) 2))
              (when switch-away
                (set-window-dedicated-p window nil)
                (set-window-buffer window other))
              (select-window sibling)
              (with-current-buffer new
                (cl-letf (((symbol-function 'agent-shell-initialized-p) (lambda () t))
                          ((symbol-function 'agent-shell-unsubscribe) #'ignore)
                          ((symbol-function 'agent-shell--prompt-input) (lambda () nil))
                          ((symbol-function 'weft-agent--save-safely) #'ignore))
                  (funcall callback nil)))
              (should (eq (selected-window) sibling))
              (should (eq (window-buffer sibling) other))
              (should (= (length (window-list)) 2))
              (should (eq (window-buffer window) (if switch-away other new)))
              (unless switch-away (should (window-dedicated-p window)))
              (should-not (buffer-live-p old))))
        (dolist (buffer (list old new other))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest weft-agent-background-start-passes-no-focus-to-native-start ()
  (require 'agent-shell)
  (with-temp-buffer
    (let ((buffer (current-buffer)) arguments)
      (cl-letf (((symbol-function 'weft-agent--read) #'ignore)
                ((symbol-function 'weft-agent--config) (lambda (&rest _) :config))
                ((symbol-function 'weft-agent--track) #'ignore)
                ((symbol-function 'agent-shell--start)
                 (lambda (&rest args) (setq arguments args) buffer))
                ((symbol-function 'agent-shell-start)
                 (lambda (&rest _) (ert-fail "Foreground startup during recovery"))))
        (weft-agent-start "codex" "saved" "/tmp/" "codex" t)
        (should (plist-get arguments :no-focus))
        (should (plist-get arguments :new-session))
        (should (equal (plist-get arguments :session-id) "saved"))))))
