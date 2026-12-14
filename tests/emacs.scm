(use-modules (weft emacs)
             (weft runtime)
             (weft cli)
             (weft daemon)
             (ice-9 threads)
             (ice-9 textual-ports)
             (srfi srfi-1)
             (srfi srfi-64))

(test-begin "emacs")

;;; A stub emacsclient on PATH: the form selects its behaviour, and every call logs start and end
;;; so overlapping calls are visible.
(define root (dirname (dirname (canonicalize-path (current-filename)))))
(define directory (string-append (or (getenv "TMPDIR") "/tmp") "/weft-emacs-" (number->string (getpid))))
(define log-file (string-append directory "/log"))
(mkdir directory #o700)
(call-with-output-file (string-append directory "/emacsclient")
  (lambda (port)
    (display "#!/bin/sh
form=\"$3\"
echo start >> \"$WEFT_EMACS_LOG\"
case \"$form\" in
  *slow*) sleep 0.2; echo '\"slow\"' ;;
  *fail*) echo '*ERROR*: boom'; echo end >> \"$WEFT_EMACS_LOG\"; exit 1 ;;
  *down*) echo \"emacsclient: can't find socket; have you started the server?\"; echo end >> \"$WEFT_EMACS_LOG\"; exit 1 ;;
  *buffer-modified-p*) echo '\"(\\\"/tmp/a.org\\\")\"' ;;
  *timeout*) echo \"\\\"$1\\\"\" ;;
  *raw*) echo t ;;
  *hang*) exec sleep 30 ;;
  *) echo '\"ok\"' ;;
esac
echo end >> \"$WEFT_EMACS_LOG\"
" port)))
(chmod (string-append directory "/emacsclient") #o755)
(setenv "PATH" (string-append directory ":" (getenv "PATH")))
(setenv "WEFT_EMACS_LOG" log-file)

(define transitions '())
(emacs-on-transition! (lambda (reachable?) (set! transitions (cons reachable? transitions))))

(test-equal "a printed string returns as a string" "ok" (emacs-eval "(ok)"))
(test-equal "other printed values return as text" "t" (emacs-eval "(raw)"))
(test-equal "the timeout reaches emacsclient, rounded up" "--timeout=3"
            (emacs-eval "(timeout)" #:timeout 2.4))
(test-equal "the first success reports Emacs reachable" '(#t) transitions)
(test-error "non-string forms are refused" #t (emacs-eval 'ok))
(test-error "a zero timeout is refused" #t (emacs-eval "(ok)" #:timeout 0))

(test-error "an Elisp error raises" #t (emacs-eval "(fail)" #:purpose "probe"))
(let ((status (emacs-status)))
  (test-equal "an Elisp error keeps Emacs reachable" #t (assq-ref status 'reachable))
  (test-equal "the error is recorded with its purpose" "probe"
              (assq-ref (assq-ref status 'last-error) 'purpose))
  (test-equal "failures are counted" 1 (assq-ref status 'failures))
  (test-equal "unsaved file buffers are listed" '("/tmp/a.org") (assq-ref status 'modified))
  (test-equal "no call is running between calls" #f (assq-ref status 'current)))

(let ((start (current-time)))
  (test-error "a client that outlives its timeout is killed" #t (emacs-eval "(hang)" #:timeout 1))
  (test-assert "the kill comes soon after the timeout" (< (- (current-time) start) 10))
  (test-equal "a hung Emacs counts as unreachable" '(#f #t) transitions))
(test-equal "a call after the kill runs" "ok" (emacs-eval "(ok)"))
(set! transitions '(#t))

(test-error "an unreachable server raises" #t (emacs-eval "(down)"))
(test-equal "losing the server is a transition" '(#f #t) transitions)
(test-equal "status probes Emacs and reports it back" #t
            (assq-ref (emacs-status) 'reachable))
(test-equal "recovering is a transition" '(#t #f #t) transitions)

(when (file-exists? log-file) (delete-file log-file))
(let ((threads (map (lambda (n) (call-with-new-thread (lambda () (emacs-eval "(slow)"))))
                    (iota 3))))
  (test-equal "concurrent calls all return" '("slow" "slow" "slow") (map join-thread threads)))
(test-equal "concurrent calls never overlap"
            '("start" "end" "start" "end" "start" "end")
            (string-split (string-trim-right (call-with-input-file log-file get-string-all)) #\newline))
(test-assert "the slowest call is remembered"
             (>= (assq-ref (assq-ref (emacs-status) 'slowest) 'seconds) 0.2))

(define workspace (make-workspace))
(define (value code) (call-with-input-string (assq-ref (workspace-evaluate workspace code) 'value) read))
(test-equal "the trusted workspace binds emacs-status" #t
            (value "(assq-ref (emacs-status) 'reachable)"))
(test-assert "the trusted guide covers Emacs" (string? (assq-ref (workspace-help workspace) 'emacs)))
(test-assert "isolated workspaces cannot reach Emacs"
             (not (eq? 'ok (assq-ref (workspace-evaluate (make-workspace #:isolated? #t) "emacs-eval")
                                     'status))))

(define (daemon-calls socket)
  (call-with-input-string (assq-ref (remote-evaluate socket "(assq-ref (emacs-status) 'calls)") 'value) read))

;;; default-socket-path resolves to XDG_RUNTIME_DIR/weft/workspace.sock.
(let ((socket (string-append directory "/weft/workspace.sock"))
      (runtime (getenv "XDG_RUNTIME_DIR")))
  (mkdir (string-append directory "/weft") #o700)
  ;; Spawned rather than forked: this process already ran threads above.
  (let ((child (spawn "guile" (list "guile" "--no-auto-compile" "-L" (string-append root "/modules")
                                    "-s" (string-append root "/bin/weft") "daemon" socket))))
    (let loop ((remaining 250))
      (unless (and (file-exists? socket)
                   (catch #t (lambda () (remote-evaluate socket "#t") #t) (lambda _ #f)))
        (when (zero? remaining) (error "Weft daemon did not start"))
        (usleep 20000)
        (loop (- remaining 1))))
    (dynamic-wind
      (lambda () (setenv "XDG_RUNTIME_DIR" directory))
      (lambda ()
        (let ((before (daemon-calls socket))
              (output (open-output-string)))
          (test-equal "weft emacs-eval prints a string result raw" '(0 . "ok\n")
                      (cons (parameterize ((current-output-port output))
                              (main '("emacs-eval" "--timeout" "2" "(ok)")))
                            (get-output-string output)))
          (test-equal "weft emacs-eval exits 1 on an Elisp error" 1
                      (parameterize ((current-error-port (open-output-string)))
                        (main '("emacs-eval" "(fail)"))))
          ;; emacs-status itself probes once, so two CLI calls plus that probe.
          (test-equal "the daemon's Emacs resource recorded the CLI calls" (+ before 3)
                      (daemon-calls socket))))
      (lambda ()
        (if runtime (setenv "XDG_RUNTIME_DIR" runtime) (unsetenv "XDG_RUNTIME_DIR"))
        (kill child SIGTERM)
        (waitpid child)))))

(system* "rm" "-rf" directory)
(define failed (test-runner-fail-count (test-runner-current)))
(test-end "emacs")
(exit (if (zero? failed) 0 1))
