(use-modules (weft daemon) (ice-9 ftw) (rnrs bytevectors) (srfi srfi-13) (srfi srfi-64))

(test-begin "daemon")
(define runner (test-runner-current))
(define directory (mkdtemp "/tmp/weft-daemon-XXXXXX"))
(define path (string-append directory "/workspace.sock"))
(define child #f)
(define initial #f)

(define (start!)
  (force-output)
  (set! child (primitive-fork))
  (when (zero? child)
    (catch #t
      (lambda ()
        (serve-workspace path #:initialize
          (lambda (module) (module-define! module 'initialized 42)))
        (primitive-exit 0))
      (lambda args
        (write args (current-error-port))
        (primitive-exit 1))))
  (let loop ((remaining 100))
    (unless (and (file-exists? path)
                 (catch #t (lambda () (remote-evaluate path "#t") #t)
                        (lambda args #f)))
      (when (zero? remaining) (error "Daemon did not start"))
      (usleep 20000)
      (loop (- remaining 1)))))

(define (stop!)
  (when child
    (kill child SIGTERM)
    (let ((status (cdr (waitpid child))))
      (set! child #f)
      status)))

(dynamic-wind
  (lambda () #t)
  (lambda ()
    (start!)
    (test-equal "socket private" #o600 (stat:perms (stat path)))
    (test-equal "agent discovery uses this daemon's broker" #()
      (assoc-ref (remote-agent-list path) "sessions"))
    (test-equal "initializer available" "42"
      (assq-ref (remote-evaluate path "initialized") 'value))
    (let ((caller (lambda (label)
                    (assq-ref (remote-evaluate path "((@ (weft attribution) current-caller))"
                                               #:caller label)
                              'value))))
      (test-equal "evaluation sees the connection's session" "\"claude:abc-1\"" (caller "claude:abc-1"))
      (test-equal "a malformed session label is dropped" "#f" (caller "root; rm"))
      (test-equal "no label, no caller" "#f" (caller #f)))
    (set! initial (remote-evaluate path "(define shared 9) shared"))
    (let ((controls (list->string (map integer->char (iota 32)))))
      (test-equal "control characters cross request and response transports" controls
        (assq-ref (remote-evaluate path
                    (string-append "(display " (object->string controls) ")"))
                  'output)))
    (test-equal "separate clients share definitions" "10"
      (assq-ref (remote-evaluate path "(+ shared 1)") 'value))
    (remote-evaluate path "(define (transform x) (+ x shared))")
    (test-equal "live command uses existing state" "12"
      (assq-ref (remote-evaluate path "(transform 3)") 'value))
    (remote-evaluate path "(define (transform x) (* x shared))")
    (test-equal "live command redefinition crosses Rust transport" "27"
      (assq-ref (remote-evaluate path "(transform 3)") 'value))
    (test-equal "separate clients retain generation" (assq-ref initial 'generation)
      (assq-ref (remote-evaluate path "shared") 'generation))
    (test-error "live daemon cannot be replaced" #t (serve-workspace path))
    (let ((idle (socket AF_UNIX SOCK_STREAM 0)))
      (dynamic-wind
        (lambda () (connect idle AF_UNIX path))
        (lambda ()
          (send idle (string->utf8 "{\"code\":"))
          (test-equal "partial idle request does not block another client" "9"
            (assq-ref (remote-evaluate path "shared") 'value)))
        (lambda () (close-port idle))))
    (test-equal "deadline still interrupts evaluation" 'timeout
      (assq-ref (remote-evaluate path "(let loop () (loop))" #:seconds 0.05) 'status))
    (test-equal "daemon recovers after deadline" "9"
      (assq-ref (remote-evaluate path "shared") 'value))
    (test-error "invalid explicit deadline is rejected" #t
      (remote-evaluate path "shared" #:seconds #f))
    (remote-evaluate path "(define job (job-start (list \"sleep\" \"30\")))")
    (test-equal "disconnect retains managed job" "running"
      (assq-ref (remote-evaluate path "(assq-ref (job-status (assq-ref job 'id)) 'state)") 'value))
    (remote-evaluate path
      "(define dispatched 0) (define (first e) (event-emit! 'second #f)) (define (second e) (set! dispatched (+ dispatched 1))) (event-on! 'one 'first 'first) (event-on! 'two 'second 'second) (event-emit! 'first #f)")
    (usleep 300000)
    (test-equal "daemon dispatches queued followup while clients are idle" "1"
      (assq-ref (remote-evaluate path "dispatched") 'value))
    (test-equal "clean shutdown" 0 (stop!))
    (test-assert "shutdown removes socket" (not (file-exists? path)))
    (let ((stale (socket AF_UNIX SOCK_STREAM 0)))
      (bind stale AF_UNIX path)
      (close-port stale))
    (start!)
    (test-assert "restart changes generation"
      (not (equal? (assq-ref initial 'generation)
                   (assq-ref (remote-evaluate path "#t") 'generation))))
    (test-equal "restart clears definitions" 'error
      (assq-ref (remote-evaluate path "shared") 'status))
    (stop!))
  (lambda ()
    (when child (stop!))
    (when (file-exists? path) (delete-file path))
    (when (file-exists? (string-append path ".lock"))
      (delete-file (string-append path ".lock")))
    (for-each (lambda (name) (delete-file (string-append directory "/" name)))
              (scandir directory (lambda (name) (not (member name '("." ".."))))))
    (rmdir directory)))

(define (serve-echo! socket trusted-actor?)
  (force-output)
  (let ((pid (primitive-fork)))
    (when (zero? pid)
      (catch #t
        (lambda ()
          (serve-workspace socket #:isolated? #t #:trusted-actor? trusted-actor?
            #:evaluator (lambda (code seconds . rest)
                          `((generation . "g") (status . ok) (output . "") (truncated . #f)
                            (value . ,(object->string rest)))))
          (primitive-exit 0))
        (lambda args (write args (current-error-port)) (primitive-exit 1))))
    (let loop ((remaining 100))
      (unless (and (file-exists? socket)
                   (catch #t (lambda () (remote-evaluate socket "#t") #t) (lambda args #f)))
        (when (zero? remaining) (error "Echo daemon did not start"))
        (usleep 20000)
        (loop (- remaining 1))))
    pid))

(define (stop-echo! pid socket)
  (kill pid SIGTERM)
  (waitpid pid)
  (when (file-exists? socket) (delete-file socket)))

(let* ((echo-directory (mkdtemp "/tmp/weft-daemon-trusted-XXXXXX"))
       (public (string-append echo-directory "/public.sock"))
       (private (string-append echo-directory "/private.sock"))
       (forged `(("actor" . "claude:forged") ("retired" . #("claude:victim"))
                 ("directory" . #())))
       (pids '()))
  (dynamic-wind
    (lambda ()
      (set! pids (list (serve-echo! public #f) (serve-echo! private #t))))
    (lambda ()
      (test-equal "public socket ignores the trusted key"
        "()" (assq-ref (remote-evaluate public "1" #:trusted forged) 'value))
      (test-equal "private socket passes validated context as symbol-keyed data"
        "(#f ((actor . \"claude:forged\") (retired \"claude:victim\") (directory)))"
        (assq-ref (remote-evaluate private "1" #:trusted forged) 'value))
      (test-equal "absent key stays absent so maintenance calls cannot prune"
        "()" (assq-ref (remote-evaluate private "1") 'value))
      (test-equal "private socket preserves dormant advice records"
        "(#f ((retired) (dormant-advice ((name . \"ghost\") (target . \"workspace-evaluate\") (kind . \"before\") (command . \"missing\"))) (directory)))"
        (assq-ref (remote-evaluate private "1"
                    #:trusted '(("dormant-advice" . #((("name" . "ghost") ("target" . "workspace-evaluate")
                                                       ("kind" . "before") ("command" . "missing")))))) 'value))
      (test-error "private socket rejects malformed dormant advice" #t
        (remote-evaluate private "1" #:trusted '(("dormant-advice" . #((("name" . "ghost")))))))
      (test-equal "explicit context without an actor is anonymous"
        "(#f ((retired) (directory)))"
        (assq-ref (remote-evaluate private "1" #:trusted '(("retired" . #()) ("directory" . #()))) 'value))
      (test-equal "directory records are flat owner/name/first_shared_at"
        "(#f ((retired) (directory ((owner . \"a\") (name . \"f\") (first_shared_at . 7)))))"
        (assq-ref (remote-evaluate private "1"
                    #:trusted '(("directory" . #((("owner" . "a") ("name" . "f") ("first_shared_at" . 7))))))
                  'value))
      (for-each
        (lambda (label trusted)
          (test-error label #t (remote-evaluate private "1" #:trusted trusted)))
        (list "non-string actor refused" "too many retired peers refused" "malformed directory record refused"
              "directory above 32 per owner refused" "directory above 1024 total refused"
              "non-integer first_shared_at refused" "overlong name refused")
        (list '(("actor" . 7))
              `(("retired" . ,(list->vector (map number->string (iota 129)))))
              '(("directory" . #((("owner" . "a")))))
              `(("directory" . ,(list->vector
                                 (map (lambda (i) `(("owner" . "a") ("name" . ,(number->string i)) ("first_shared_at" . 1)))
                                      (iota 33)))))
              `(("directory" . ,(list->vector
                                 (map (lambda (i) `(("owner" . ,(number->string (quotient i 32)))
                                                    ("name" . ,(number->string i)) ("first_shared_at" . 1)))
                                      (iota 1025)))))
              '(("directory" . #((("owner" . "a") ("name" . "f") ("first_shared_at" . "7")))))
              `(("directory" . #((("owner" . "a") ("name" . ,(make-string 129 #\x)) ("first_shared_at" . 1)))))))
      (test-equal "private socket still serves after refused contexts"
        "()" (assq-ref (remote-evaluate private "1") 'value)))
    (lambda ()
      (for-each (lambda (pid) (kill pid SIGTERM) (waitpid pid)) pids)
      (for-each (lambda (name) (let ((f (string-append echo-directory "/" name))) (when (file-exists? f) (delete-file f))))
                (or (scandir echo-directory (lambda (n) (not (member n '("." ".."))))) '()))
      (rmdir echo-directory))))

(define (serve-real! socket trusted-actor?)
  (force-output)
  (let ((pid (primitive-fork)))
    (when (zero? pid)
      (catch #t
        (lambda () (serve-workspace socket #:isolated? #t #:external-persistence? #t #:trusted-actor? trusted-actor?)
                   (primitive-exit 0))
        (lambda args (write args (current-error-port)) (primitive-exit 1))))
    (let loop ((remaining 100))
      (unless (and (file-exists? socket)
                   (catch #t (lambda () (remote-evaluate socket "#t") #t) (lambda args #f)))
        (when (zero? remaining) (error "Isolated daemon did not start"))
        (usleep 20000)
        (loop (- remaining 1))))
    pid))

(let* ((real-directory (mkdtemp "/tmp/weft-daemon-recover-XXXXXX"))
       (public (string-append real-directory "/public.sock"))
       (private (string-append real-directory "/private.sock"))
       (saved "((kept . (quote 7)) (car . (quote 1)) (broken . (+ undefined-variable 1)))")
       (forged '(("actor" . "claude:forged") ("retired" . #()) ("directory" . #())))
       (pids '()))
  (dynamic-wind
    (lambda () (set! pids (list (serve-real! public #f) (serve-real! private #t))))
    (lambda ()
      (remote-evaluate public "#t" #:recover saved #:trusted forged)
      (test-equal "a public socket neither restores nor trusts the private fields" "#f"
        (assq-ref (remote-evaluate public "(saved-ref 'kept)") 'value))
      (test-equal "a public socket gives the forged actor no share authority" 'error
        (assq-ref (remote-evaluate public "(define (f) \"d\" 1) (share! 'f)" #:trusted forged) 'status))
      (remote-evaluate private "#t" #:recover saved)
      (test-equal "the private socket restores the readable entry" "7"
        (assq-ref (remote-evaluate private "(saved-ref 'kept)") 'value))
      (test-equal "colliding and invalid entries are quarantined, not fatal" '("broken" "car")
        (sort (map (lambda (e) (assoc-ref e "name"))
                   (vector->list (assq-ref (remote-evaluate private "#t") 'quarantined)))
              string<?))
      (test-error "malformed recovery data is refused" #t
        (remote-evaluate private "#t" #:recover "(not-a-pair)")))
    (lambda ()
      (for-each (lambda (pid) (kill pid SIGTERM) (waitpid pid)) pids)
      (for-each (lambda (name) (let ((f (string-append real-directory "/" name))) (when (file-exists? f) (delete-file f))))
                (or (scandir real-directory (lambda (n) (not (member n '("." ".."))))) '()))
      (rmdir real-directory))))
;; Caller identity: what the host learns about the envelope credential, and the private identity it forwards.
(let* ((caller-context (@@ (weft daemon) caller-context))
       (decode-trusted (@@ (weft daemon) decode-trusted))
       (good '(("participant" . "claude:abc") ("sessionId" . "s1") ("credentialId" . "cid") ("owner" . "me")))
       (verify (lambda (credential)
                 (cond ((equal? credential "good") good)
                       ((equal? credential "malformed") '())
                       (else (error "Invalid participant credential")))))
       (context (lambda (request)
                  (parameterize ((participant-verifier verify)) (caller-context request "(+ 1 2)"))))
       (identity (lambda (identity) (assq-ref (decode-trusted `(("identity" . ,identity))) 'identity))))
  (test-equal "no credential presented stays anonymous" #f (context '()))
  (let ((rejected (context '(("credential" . "bad")))))
    (test-equal "a rejected credential is unverified with reason rejected" '(#f "rejected")
      (list (assoc-ref rejected "verified") (assoc-ref rejected "reason")))
    (test-assert "and carries the broker's message"
      (string-contains (assoc-ref rejected "error") "Invalid participant credential")))
  (test-equal "a verifier answer without a participant is rejected" "rejected"
    (assoc-ref (context '(("credential" . "malformed"))) "reason"))
  (let ((mismatch (context '(("credential" . "good") ("expectedOwner" . "someone-else")))))
    (test-equal "a different broker owner is unverified with reason owner-mismatch" '(#f "owner-mismatch")
      (list (assoc-ref mismatch "verified") (assoc-ref mismatch "reason"))))
  (let ((accepted (context '(("credential" . "good") ("expectedOwner" . "me")))))
    (test-equal "a good credential is verified" '(#t "claude:abc")
      (list (assoc-ref accepted "verified") (assoc-ref accepted "participant"))))
  (test-equal "a valid identity is accepted and unknown keys are dropped"
    '((verified . #t) (participant . "claude:abc") (reason . "joined"))
    (identity '(("verified" . #t) ("participant" . "claude:abc") ("reason" . "joined") ("bogus" . "x"))))
  (test-error "a non-alist identity is refused" #t (identity "claude:abc"))
  (test-error "an oversized identity string is refused" #t
    (identity `(("verified" . #t) ("participant" . ,(make-string 300 #\a)))))
  (test-error "a non-boolean verified flag is refused" #t (identity '(("verified" . "yes"))))
  (test-equal "an absent identity stays absent" #f
    (assq-ref (decode-trusted '(("actor" . "claude:abc"))) 'identity)))
(test-end "daemon")
(exit (if (zero? (test-runner-fail-count runner)) 0 1))
