;;; weft-agent-tests.el --- Hosted tab recovery tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'weft-agent)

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
    (directory . "/tmp/") (name . ,(concat "agent-" session))))

(ert-deftest weft-agent-state-roundtrip ()
  (weft-agent-test--with-state
    (let ((records (list (weft-agent-test--record "owner/session-1")
                         (weft-agent-test--record "owner/session-2"))))
      (weft-agent--write-records records)
      (weft-agent--read)
      (should (equal weft-agent--records records))
      (should (= (file-modes weft-agent-state-file) #o600)))))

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

;;; weft-agent-tests.el ends here
