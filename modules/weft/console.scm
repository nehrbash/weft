(define-module (weft console)
  #:use-module (weft daemon)
  #:use-module (weft state)
  #:use-module (weft transport)
  #:use-module (ice-9 rdelim)
  #:use-module (rnrs bytevectors)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 match)
  #:use-module (json)
  #:use-module (srfi srfi-1)
  #:export (serve-stage-bridge owner-stage-call owner-envelope stage-connect stage-protocol
            stage-methods max-stage-frame))

(define stage-protocol "weft-stage/1")
(define max-stage-frame 1048576)
(define max-wait-seconds 6)

(define mutating '("act" "layout" "route" "control" "decide" "answer" "renderer-report"))
(define observing '("snapshot" "wait" "look"))
(define stage-methods (append '("hello") observing mutating))
(define forbidden-keys '("token" "owner" "authority" "channel" "connection" "principal"))

(define (failure code message)
  (throw 'stage-failure code message))

(define (char-utf8-length char)
  (let ((code (char->integer char)))
    (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (else 4))))

(define (read-frame port)
  "Read one newline-terminated frame of at most `max-stage-frame` UTF-8 bytes.
An oversized frame is drained to its newline without being kept and reported as `oversized`."
  (let loop ((chars '()) (bytes 0) (oversized? #f))
    (let ((char (read-char port)))
      (cond ((eof-object? char)
             (if (and (null? chars) (not oversized?)) char (failure "bad-frame" "Truncated frame")))
            ((char=? char #\newline) (if oversized? 'oversized (list->string (reverse chars))))
            (oversized? (loop '() 0 #t))
            ((> (+ bytes (char-utf8-length char)) max-stage-frame) (loop '() 0 #t))
            (else (loop (cons char chars) (+ bytes (char-utf8-length char)) #f))))))

(define max-id-bytes 256)

(define (utf8-length text) (bytevector-length (string->utf8 text)))

(define (json-object? value) (and (list? value) (every pair? value)))

(define max-artifact-chars 716800)

(define (inspection-artifact inspection)
  "Validate a viewer-supplied PNG as inline bytes and return the core artifact object.
Paths and unknown fields are refused so a report can never make the host read a file."
  (cond
    ((not inspection) #f)
    ((not (json-object? inspection)) (failure "bad-args" "inspection must be an object"))
    (else
     (for-each (lambda (entry)
                 (unless (member (car entry) '("mime" "base64" "width" "height" "source"))
                   (failure "bad-args" (string-append "Unsupported inspection field " (car entry)))))
               inspection)
     (let ((mime (assoc-ref inspection "mime")) (data (assoc-ref inspection "base64"))
           (width (assoc-ref inspection "width")) (height (assoc-ref inspection "height"))
           (source (or (assoc-ref inspection "source") "hearth-overlay")))
       (unless (member mime '(#f "image/png")) (failure "bad-args" "inspection must be image/png"))
       (unless (and (string? data) (<= 12 (string-length data) max-artifact-chars)
                    (string-prefix? "iVBORw0KGgo" data)
                    (string-every (lambda (c) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\+ #\/ #\=))))
                                  data))
         (failure "bad-args" "inspection is not base64 PNG data within 700 KB"))
       (unless (and (exact-integer? width) (exact-integer? height) (< 0 width 16384) (< 0 height 16384))
         (failure "bad-args" "inspection needs positive width and height"))
       (unless (and (string? source) (<= 1 (string-length source) 128))
         (failure "bad-args" "inspection source must be 1..128 characters"))
       `(("png" . ,data) ("width" . ,width) ("height" . ,height) ("source" . ,source))))))

(define (required params . names)
  (map (lambda (name)
         (let ((entry (assoc name params)))
           (unless entry (failure "bad-args" (string-append "Missing parameter " name)))
           (cdr entry)))
       names))

(define (translate method params viewer)
  "Map a wire method to the domain's positional (OP . ARGS)."
  (define (named name) (assoc-ref params name))
  (cond
    ((equal? method "snapshot") '("snapshot"))
    ((equal? method "look") (if (named "zone") (list "look" (named "zone")) '("look")))
    ((equal? method "act")
     (cons "input" (required params "generation" "zone" "revision" "port" "value")))
    ((equal? method "layout")
     (match (required params "epoch" "layout")
       ((epoch layout)
        (list "layout" epoch
              (map (lambda (cell)
                     (apply list (required cell "zone" "x" "y" "width" "height")))
                   (if (vector? layout) (vector->list layout) (failure "bad-args" "layout must be an array")))))))
    ((equal? method "route")
     (let ((op (named "op")))
       (cond ((equal? op "add")
              (match (required params "epoch" "route" "from" "to")
                ((epoch route from to)
                 `("connect" ,epoch ,route ,@(required from "zone" "port") ,@(required to "zone" "port")))))
             ((equal? op "remove")
              (cons "disconnect" (required params "epoch" "route")))
             (else (failure "bad-args" "route op must be add or remove")))))
    ((equal? method "control")
     (let ((op (assoc-ref '(("take" . "take-control") ("release" . "release")
                            ("lock" . "lock") ("unlock" . "unlock")) (named "op"))))
       (unless op (failure "bad-args" "control op must be take, release, lock or unlock"))
       (if (equal? op "release")
           (cons op (required params "epoch"))
           (list op))))
    ((equal? method "answer") (cons "answer" (required params "id" "answer")))
    ((equal? method "decide")
     (match (required params "generation" "id" "expected" "decision")
       ((generation id expected decision)
        (unless (member decision '("approve" "reject"))
          (failure "bad-args" "decision must be approve or reject"))
        (list "decide-generation" generation id expected decision))))
    ((equal? method "renderer-report")
     (match (required params "zone" "revision" "state" "status" "summary" "errors")
       ((zone revision state status summary errors)
        (unless (member state '("presented" "offscreen" "unavailable"))
          (failure "bad-args" "state must be presented, offscreen or unavailable"))
        (unless (member status '("ok" "error")) (failure "bad-args" "status must be ok or error"))
        (let ((artifact (inspection-artifact (named "inspection"))))
          `("render-report" ,viewer ,zone ,revision ,state ,status ,summary ,errors
            ,@(if artifact (list artifact) '()))))))
    (else (failure "unknown-method" (string-append "Unknown stage method " method)))))

(define (printed->scheme text)
  (call-with-input-string text read))

(define (domain-failure text)
  (let ((found (string-match "\"([a-z]+(-[a-z]+)*): ([^\"]*)\"" text)))
    (if found
        (failure (match:substring found 1) (match:substring found 3))
        (failure "domain-error" text))))

(define (owner-envelope token operation arguments connection)
  "Owner request text. CONNECTION is the bridge-generated id the host may use to attribute
renders; it is host context on the token-authenticated channel, not caller input."
  (string-append "WEFT-OWNER "
    (scm->json-string `((token . ,token) (operation . ,(symbol->string operation))
                        (arguments . ,(encode-data arguments)) (connection . ,connection)))))

(define (owner-stage-call socket token-file)
  "Return a CALL procedure (OP ARGS CONNECTION) -> dispatch alist for the host's owner channel.
Authority is the owner token read from TOKEN-FILE, never anything a client sends. The host
checks the stage generation inside the dispatch (`stage-expect`) and answers `stale-generation`."
  (lambda (op args connection)
    (let* ((token (call-with-input-file token-file read-line))
           (decide? (equal? op "decide-generation"))
           (send (lambda (operation . arguments)
                   (remote-evaluate socket (owner-envelope token operation arguments connection))))
           (reply
            (cond
              (decide?
               (apply send 'decide-generation
                      (match args
                        ((generation id expected decision)
                         (list generation id (printed->scheme expected) (string->symbol decision))))))
              ((equal? op "snapshot") (send 'stage-snapshot))
              ((equal? op "look") (apply send 'stage-look args))
              ((equal? op "stage-expect")
               (match args
                 ((generation inner . rest)
                  (apply send 'stage-expect generation (string->symbol inner) rest))))
              (else (apply send 'stage (string->symbol op) args)))))
      (unless (eq? 'ok (assq-ref reply 'status))
        (domain-failure (assq-ref reply 'value)))
      (let ((value (if decide?
                       (printed->scheme (assq-ref reply 'value))
                       (json-string->scm (assq-ref reply 'value)))))
        (cond (decide? `(("ok" . #t) ("value" . ,(object->string value))))
              ((member op '("snapshot" "look")) `(("ok" . #t) ("value" . ,value)))
              (else value))))))

(define (dispatch-result method value)
  (unless (json-object? value) (failure "domain-error" "Domain returned a non-object"))
  (if (assoc-ref value "ok")
      (let ((payload (assoc-ref value "value")))
        (if (equal? method "snapshot")
            payload
            `(("value" . ,payload) ("revision" . ,(or (assoc-ref value "revision") 'null))
              ("epoch" . ,(or (assoc-ref value "epoch") 'null)))))
      (failure (or (assoc-ref value "code") "domain-error") (or (assoc-ref value "message") "refused"))))

(define* (serve-stage-bridge #:key call (sessions (lambda () '()))
                             (input (current-input-port)) (output (current-output-port))
                             (sync-seconds 30) (clock current-time) (pause (lambda () (usleep 100000))))
  "Serve owner stage RPCs as JSON lines: one reply per request, no replays.
CALL is (OP ARGS CONNECTION) -> dispatch alist; SESSIONS lists broker-verified hosted sessions."
  (let ((connection (format #f "conn-~a-~a-~a" (getpid) (car (gettimeofday))
                            (random 1000000000 (random-state-from-platform))))
        (baseline #f) (workspace #f) (last-sync #f) (broker-state "unknown")
        ;; The lease this connection last obtained, kept apart from the baseline so a
        ;; stale reply cannot forget a lease that release-on-exit must still hand back.
        (held #f))
    (define (reply id value)
      (let* ((text (scm->json-string (cons (cons "id" id) value) #:unicode #t))
             (frame (if (< (utf8-length text) max-stage-frame)
                        text
                        (let ((id-text (scm->json-string id #:unicode #t)))
                          (scm->json-string
                            `(("id" . ,(if (<= (utf8-length id-text) max-id-bytes) id 'null))
                              ("ok" . #f)
                              ("error" . (("code" . "frame-too-large")
                                          ("message" . "Reply exceeds 1 MiB"))))
                            #:unicode #t)))))
        (display frame output)
        (newline output) (force-output output)))
    (define (domain op . args) (call op args connection))
    (define (sync!)
      (when (or (not last-sync) (>= (- (clock) last-sync) sync-seconds))
        (set! last-sync (clock))
        (set! broker-state
              (catch #t (lambda () (sessions) "ok") (lambda _ "unavailable")))))
    (define (provenance snapshot)
      "Participants the host could not tie to a verified session, plus broker reachability."
      `(("broker" . ,broker-state)
        ("unverified"
         . ,(list->vector
              (filter (lambda (p) (and (json-object? p)
                                       (not (equal? "owner" (assoc-ref p "kind")))
                                       (not (assoc-ref p "verified"))))
                      (let ((all (and snapshot (assoc-ref snapshot "participants"))))
                        (if (vector? all) (vector->list all) '())))))))
    (define (snapshot!)
      (let ((value (dispatch-result "snapshot" (domain "snapshot"))))
        (when (string? (assoc-ref value "generation"))
          (set! baseline (assoc-ref value "generation"))
          (set! workspace (assoc-ref value "workspace")))
        value))
    (define (fence! method params)
      (when (member method mutating)
        (unless baseline
          (failure "baseline-required" "Take a fresh snapshot on this connection first"))
        (unless (equal? (if (equal? method "decide") workspace baseline) (assoc-ref params "generation"))
          (failure "stale-generation" "Workspace generation changed; refresh the snapshot"))))
    (define (changed? value since)
      (not (and (equal? (assoc-ref value "generation") (car since))
                (equal? (assoc-ref value "revision") (cdr since)))))
    (define (dispatch method params)
      (cond
        ((equal? method "hello")
         (sync!)
         `(("protocol" . ,stage-protocol) ("connection" . ,connection) ("channel" . "owner")
           ("methods" . ,(list->vector stage-methods)) ("provenance" . ,(provenance #f))))
        ((equal? method "snapshot")
         (sync!)
         (let ((value (snapshot!)) (since (assoc-ref params "revision")))
           (if (and since (equal? since (assoc-ref value "revision"))
                    (equal? (assoc-ref params "generation") (assoc-ref value "generation")))
               `(("unchanged" . #t) ("generation" . ,(assoc-ref value "generation"))
                 ("revision" . ,since))
               (acons "provenance" (provenance value) value))))
        ((equal? method "wait")
         ;; Short snapshot polls keep the host dispatcher free between checks.
         (let* ((seconds (let ((s (assoc-ref params "seconds"))) (if (real? s) (min max-wait-seconds (max 0 s)) 0)))
                (since (cons (assoc-ref params "generation") (assoc-ref params "revision")))
                (deadline (+ (clock) seconds)))
           (let loop ()
             (let ((value (snapshot!)))
               (cond ((changed? value since) value)
                     ((>= (clock) deadline)
                      `(("unchanged" . #t) ("generation" . ,(assoc-ref value "generation"))
                        ("revision" . ,(assoc-ref value "revision"))))
                     (else (pause) (loop)))))))
        (else
         (fence! method params)
         (let* ((operation (translate method params connection))
                (reply (if (equal? method "decide")
                           (apply domain operation)
                           (apply domain "stage-expect" (assoc-ref params "generation") operation)))
                (value (dispatch-result method reply)))
           (cond ((member method '("layout" "route"))
                  (set! held (cons (assoc-ref params "generation") (assoc-ref value "epoch"))))
                 ((and (equal? method "control") (equal? "take" (assoc-ref params "op")))
                  (set! held (cons (assoc-ref params "generation") (assoc-ref value "value"))))
                 ((and (equal? method "control") (equal? "release" (assoc-ref params "op")))
                  (set! held #f)))
           value))))
    (define (release-on-exit!)
      (when (and held (integer? (cdr held)))
        (catch #t
          (lambda ()
            (let ((reply (domain "stage-expect" (car held) "release" (cdr held))))
              (unless (assoc-ref reply "ok")
                (format (current-error-port) "weft stage-bridge: control release refused: ~a~%"
                        (assoc-ref reply "code")))))
          (lambda (key . args)
            (format (current-error-port) "weft stage-bridge: control release failed: ~a ~s~%" key args)))))
    (dynamic-wind
      (lambda () #t)
      (lambda ()
    (let loop ()
      (let ((line (catch 'stage-failure (lambda () (read-frame input))
                    (lambda (key code message)
                      (reply 'null `(("ok" . #f) ("error" . (("code" . ,code) ("message" . ,message)))))
                      'fatal))))
        (when (eq? line 'oversized)
          (reply 'null `(("ok" . #f) ("error" . (("code" . "frame-too-large")
                                                 ("message" . "Frame exceeds 1 MiB")))))
          (loop))
        (unless (or (eof-object? line) (memq line '(fatal oversized)))
          (let* ((request (and (string? line) (catch #t (lambda () (json-string->scm line)) (lambda _ #f))))
                 (id (if (json-object? request) (or (assoc-ref request "id") 'null) 'null)))
            (reply id
              (catch #t
                (lambda ()
                  (unless (and (json-object? request) (string? (assoc-ref request "method")))
                    (failure "bad-request" "Expected {id, method, params}"))
                  (let ((params (or (assoc-ref request "params") '()))
                        (method (assoc-ref request "method")))
                    (unless (or (null? params) (json-object? params))
                      (failure "bad-request" "Params must be an object"))
                    (for-each (lambda (entry)
                                (when (member (car entry) forbidden-keys)
                                  (failure "forged-authority"
                                           (string-append "Authority comes from the owner channel, not the field "
                                                          (car entry)))))
                              params)
                    (unless (member method stage-methods)
                      (failure "unknown-method" (string-append "Unknown stage method " method)))
                    `(("ok" . #t) ("result" . ,(dispatch method params)))))
                (lambda (key . args)
                  (cond ((eq? key 'stage-failure)
                         (when (string-prefix? "stale-" (car args)) (set! baseline #f))
                         `(("ok" . #f) ("error" . (("code" . ,(car args)) ("message" . ,(cadr args))))))
                        (else
                         `(("ok" . #f) ("error" . (("code" . "internal")
                                                   ("message" . ,(format #f "~a" key))))))))))
            (loop))))))
      release-on-exit!)
    0))

(define* (stage-connect host #:key (ssh-program "ssh"))
  "Replace this process with the fixed-argv SSH relay to HOST's stage bridge."
  (let ((program (transport-program)))
    (execl program "weft-transport" "stage-ssh" host ssh-program)))
