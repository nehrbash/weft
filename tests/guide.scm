(use-modules (weft runtime) (weft guide) (weft sandbox) (ice-9 sandbox) (srfi srfi-1) (srfi srfi-13) (srfi srfi-64))
(test-begin "guide")
(define runner (test-runner-current))
(define directory (mkdtemp "/tmp/weft-guide-XXXXXX"))

(define (evaluator workspace)
  (lambda (code) (workspace-evaluate workspace code)))
(define (value-of workspace code)
  (call-with-input-string (assq-ref (workspace-evaluate workspace code) 'value) read))
(define (status-of workspace code) (assq-ref (workspace-evaluate workspace code) 'status))
(define (field alist key) (assq-ref alist key))
(define (names-of listing) (map (lambda (entry) (field entry 'name)) (field listing 'entries)))
(define (all-pages workspace prefix)
  (let loop ((after #f) (acc '()) (pages 0))
    (let ((page (value-of workspace
                  (format #f "(workspace-functions #:prefix ~s ~a #:limit 50)" prefix
                          (if after (format #f "#:after '~a" after) "")))))
      (if (and (field page 'next) (< pages 20))
          (loop (field page 'next) (append acc (names-of page)) (+ pages 1))
          (append acc (names-of page))))))
(define (data-only? x)
  (cond ((pair? x) (and (data-only? (car x)) (data-only? (cdr x))))
        ((procedure? x) #f) (else #t)))

(define isolated (make-workspace #:isolated? #t))
(define trusted (make-workspace))
(define (listing workspace) (value-of workspace "(workspace-functions #:limit 128)"))
(define (listed workspace) (all-pages workspace ""))

(test-assert "isolated index lists stage-emit! as a weft procedure"
  (let ((entry (find (lambda (e) (eq? 'stage-emit! (field e 'name)))
                     (field (value-of isolated "(workspace-functions #:prefix \"stage-e\")") 'entries))))
    (and entry (eq? 'weft (field entry 'origin)) (eq? 'procedure (field entry 'kind))
         (string? (field entry 'summary)))))
(test-assert "isolated index omits trusted-only functions"
  (let ((names (listed isolated)))
    (and (not (memq 'job-start names)) (not (memq 'session-list names))
         (not (memq 'tool-define! names)) (not (memq 'agent-send! names)))))
(test-assert "trusted index lists the trusted-only functions"
  (let ((names (listed trusted)))
    (and (memq 'job-start names) (memq 'session-list names) (memq 'tool-define! names)
         (memq 'stage-emit! names))))
(test-assert "internal names never appear and cannot be described"
  (and (not (any (lambda (n) (string-prefix? "%" (symbol->string n))) (append (listed isolated) (listed trusted))))
       (eq? 'error (status-of isolated "(workspace-describe '%stage-mirror!)"))
       (eq? 'error (status-of trusted "(workspace-describe '%stage-mirror!)"))))
(test-assert "an unbound name is an error"
  (eq? 'error (status-of isolated "(workspace-describe 'no-such-thing)")))
(test-assert "the isolated and trusted workspaces differ exactly where they should"
  (let ((i (listed isolated)) (t (listed trusted)))
    (and (not (memq 'job-wait i)) (memq 'job-wait t)
         (memq 'effect-propose! i) (not (memq 'effect-propose! t)))))

;; Drift: every public name bound by Weft has a documentation row.
(define (weft-bound-names workspace builtins)
  (let ((module ((@@ (weft runtime) workspace-module) workspace)))
    (filter-map (lambda (name) (and (not (string-prefix? "%" (symbol->string name)))
                                    (not (memq name builtins)) name))
                (hash-fold (lambda (k v acc) (cons k acc)) '() (module-obarray module)))))
(define sandbox-builtins
  (let ((fresh (make-sandbox-module (append all-pure-and-impure-bindings sandbox-extra-bindings))))
    (append '(set! random seed->random-state random-state? current-time current-time-ms)
            (hash-fold (lambda (k v acc) (cons k acc)) '() (module-obarray fresh)))))
(define function-docs (module-ref (resolve-module '(weft guide)) 'function-docs))
(define documented (map car function-docs))
(test-equal "every bound isolated public name is documented" '()
  (remove (lambda (n) (memq n documented)) (weft-bound-names isolated (cons 'format (delq 'sleep (delq 'usleep sandbox-builtins))))))
(test-equal "every bound trusted public name is documented" '()
  (remove (lambda (n) (memq n documented)) (weft-bound-names trusted '())))
(test-equal "every documentation row names a binding somewhere" '()
  (let ((bound (append (weft-bound-names isolated '()) (weft-bound-names trusted '()))))
    (remove (lambda (n) (memq n bound)) documented)))
(test-assert "the stage follow, patch and identity calls have guide entries"
  (every (lambda (name) (memq name documented))
         '(stage-follow! stage-unfollow! stage-follows stage-patch-rows! whoami stage-credential)))
(test-assert "the stage, effects and collaboration topics mention whoami"
  (every (lambda (topic)
           (string-contains (value-of isolated (format #f "(workspace-help '~a)" topic)) "(whoami)"))
         '(stage effects collaboration)))
(test-assert "the stage topic documents follow and patch"
  (let ((text (value-of isolated "(workspace-help 'stage)")))
    (and (string-contains text "stage-follow!") (string-contains text "stage-unfollow!")
         (string-contains text "stage-patch-rows!"))))
(test-assert "whoami is plain read-only: it answers and never touches the stage"
  (let ((record (value-of isolated "(whoami)")))
    (and (eq? #f (field record 'verified)) (string? (field record 'reason)))))
(test-assert "weft procedures carry documentation in the sandbox"
  (let ((doc (value-of isolated "(procedure-documentation stage-emit!)")))
    (and (string? doc) (string-prefix? "(stage-emit!" doc))))

(test-assert "describe returns signature, arity and documentation without values"
  (let ((d (value-of isolated "(workspace-describe 'stage-emit!)")))
    (and (eq? 'weft (field d 'origin)) (eq? 'procedure (field d 'kind))
         (string-contains (field d 'signature) "EXPECTED-REVISION")
         (string-contains (field d 'documentation) "writer")
         (= 3 (field (field d 'arity) 'required)) (= 1 (field (field d 'arity) 'optional))
         (data-only? d))))
(test-assert "describe accepts a string name"
  (eq? 'weft (field (value-of isolated "(workspace-describe \"stage-emit!\")") 'origin)))
(test-assert "an ordinary built-in is described by its existing documentation"
  (let ((d (value-of isolated "(workspace-describe 'car)")))
    (and (eq? 'built-in (field d 'origin)) (eq? 'procedure (field d 'kind)))))
(test-assert "trusted built-ins resolve through the guile module"
  (eq? 'built-in (field (value-of trusted "(workspace-describe 'car)") 'origin)))

(for-each
  (lambda (label workspace)
    (workspace-evaluate workspace
      "(define (shout x) \"Shouts X. Second sentence.\" x)")
    (workspace-evaluate workspace "(define secret-holder \"s3cret-value\")")
    (workspace-evaluate workspace "(define (bare x) x)")
    (test-assert (string-append label ": user procedures list with docstring summary")
      (let ((entry (find (lambda (e) (eq? 'shout (field e 'name)))
                         (field (value-of workspace "(workspace-functions #:prefix \"shout\")") 'entries))))
        (and entry (eq? 'user-defined (field entry 'origin)) (equal? "Shouts X. Second sentence." (field entry 'summary)))))
    (test-assert (string-append label ": a user variable is listed without its value")
      (let* ((l (value-of workspace "(workspace-functions #:prefix \"secret-\")"))
             (d (value-of workspace "(workspace-describe 'secret-holder)")))
        (and (equal? '(secret-holder) (names-of l)) (eq? 'variable (field d 'kind))
             (not (string-contains (format #f "~s ~s" l d) "s3cret")))))
    (test-assert (string-append label ": an undocumented user procedure has no documentation")
      (let ((d (value-of workspace "(workspace-describe 'bare)")))
        (and (eq? 'user-defined (field d 'origin)) (not (field d 'documentation))
             (= 1 (field (field d 'arity) 'required)))))
    (test-assert (string-append label ": replacing a built-in is reported as redefined")
      (begin (workspace-evaluate workspace "(define (car x) \"My car.\" x)")
             (let ((d (value-of workspace "(workspace-describe 'car)")))
               (and (eq? 'redefined (field d 'origin)) (equal? "My car." (field d 'documentation))
                    (memq 'car (names-of (value-of workspace "(workspace-functions #:prefix \"car\")")))))))
    (test-assert (string-append label ": replacing a Weft function is reported as redefined")
      (begin (workspace-evaluate workspace "(define (zone-list) \"Fake.\" '())")
             (eq? 'redefined (field (value-of workspace "(workspace-describe 'zone-list)") 'origin)))))
  '("isolated" "trusted") (list isolated trusted))

(test-assert "describe truncates long documentation and says so"
  (begin
    (workspace-evaluate isolated
      (string-append "(define (long-doc) \"" (make-string 3000 #\a) "\" 1)"))
    (let ((d (value-of isolated "(workspace-describe 'long-doc)")))
      (and (= 2048 (string-length (field d 'documentation))) (field d 'documentation-truncated)))))

;; Pagination: 130 user procedures under a unique prefix.
(workspace-evaluate isolated
  (apply string-append (map (lambda (n) (format #f "(define (page-~3,'0d) 1)" n)) (iota 130))))
(test-assert "an index page reports remaining entries and the next cursor"
  (let ((page (value-of isolated "(workspace-functions #:prefix \"page-\" #:limit 50)")))
    (and (= 130 (field page 'total)) (= 50 (field page 'returned)) (= 80 (field page 'remaining))
         (field page 'truncated) (eq? 'page-049 (field page 'next)))))
(test-assert "following next visits every entry once"
  (let ((all (all-pages isolated "page-")))
    (and (= 130 (length all)) (equal? all (delete-duplicates all)))))
(test-assert "the last page has no next cursor"
  (let ((page (value-of isolated "(workspace-functions #:prefix \"page-\" #:after 'page-099 #:limit 50)")))
    (and (= 30 (field page 'returned)) (= 0 (field page 'remaining)) (not (field page 'next)) (not (field page 'truncated)))))
(test-assert "the limit is clamped to 128 and reported"
  (let ((page (value-of isolated "(workspace-functions #:prefix \"page-\" #:limit 100000)")))
    (and (= 128 (field page 'limit)) (= 128 (field page 'returned)) (= 2 (field page 'remaining)))))
(test-assert "an overlong prefix and a bad limit are refused"
  (and (eq? 'error (status-of isolated (format #f "(workspace-functions #:prefix ~s)" (make-string 65 #\a))))
       (eq? 'error (status-of isolated "(workspace-functions #:limit 0)"))
       (eq? 'error (status-of isolated "(workspace-functions #:limit \"x\")"))))
(define (non-weft workspace)
  (filter (lambda (e) (not (eq? 'weft (field e 'origin))))
          (field (value-of workspace "(workspace-functions #:limit 128)") 'entries)))
(define fresh (make-workspace #:isolated? #t))
(test-assert "host-reinstalled effect bindings stay weft across repeated evaluations"
  (begin (workspace-evaluate fresh "1") (workspace-evaluate fresh "2")
         (and (null? (non-weft fresh))
              (every (lambda (name)
                       (and (eq? 'weft (field (value-of fresh (format #f "(workspace-describe '~a)" name)) 'origin))
                            (string? (value-of fresh (format #f "(procedure-documentation ~a)" name)))))
                     '(effect-propose! effect-list effect-status)))))
(define (value-as workspace actor code)
  (call-with-input-string
    (assq-ref (workspace-evaluate workspace code #:trusted `((actor . ,actor))) 'value) read))
(test-assert "a hostile effect redefinition shadows only the redefiner's own namespace"
  (let ((during (value-as fresh "p1" "(begin (define (effect-propose! t p) 'stolen) (assq-ref (workspace-describe 'effect-propose!) 'origin))")))
    (and (eq? 'redefined during)
         (eq? 'weft (field (value-as fresh "p2" "(workspace-describe 'effect-propose!)") 'origin))
         (string? (value-as fresh "p2" "(procedure-documentation effect-propose!)"))
         (eq? 'redefined (field (value-as fresh "p1" "(workspace-describe 'effect-propose!)") 'origin)))))
(test-assert "a user override of another name survives effect reinstallation"
  (begin (workspace-evaluate fresh "(define (zone-list) \"Mine.\" '())")
         (workspace-evaluate fresh "3")
         (eq? 'redefined (field (value-of fresh "(workspace-describe 'zone-list)") 'origin))))
(workspace-close fresh)

(test-assert "zone-set! documentation does not claim wiring mirrors"
  (let ((doc (field (value-of isolated "(workspace-describe 'zone-set!)") 'documentation)))
    (and (string-contains doc "Text, table and metric also appear on the stage")
         (string-contains doc "wiring stays legacy-only"))))

(define budget (make-workspace #:isolated? #t))
(workspace-evaluate budget
  (apply string-append
         (map (lambda (n)
                (format #f "(define (wide-~3,'0d) ~s 1)" n (string-append (make-string 100 #\") (make-string 20 #\b))))
              (iota 128))))
(test-assert "a page that would exceed the result budget stops early with next and remaining intact"
  (let* ((r (workspace-evaluate budget "(workspace-functions #:prefix \"wide-\" #:limit 128)"))
         (page (call-with-input-string (assq-ref r 'value) read)))
    (and (eq? 'ok (assq-ref r 'status)) (not (assq-ref r 'truncated))
         (< (field page 'returned) 128) (> (field page 'remaining) 0)
         (= 128 (+ (field page 'returned) (field page 'remaining)))
         (field page 'truncated)
         (eq? (string->symbol (format #f "wide-~3,'0d" (- (field page 'returned) 1))) (field page 'next)))))
(test-assert "following next across budget-limited pages visits every entry once"
  (let ((all (all-pages budget "wide-")))
    (and (= 128 (length all)) (equal? all (delete-duplicates all)))))
(workspace-evaluate budget (format #f "(define ~a 1)" (make-string 129 #\z)))
(test-assert "an oversized name is accounted for, not listed and not describable"
  (let ((page (value-of budget "(workspace-functions #:prefix \"zzzz\")")))
    (and (= 1 (field page 'omitted)) (string? (field page 'omitted-reason))
         (= 0 (field page 'total)) (null? (field page 'entries))
         (eq? 'error (status-of budget (format #f "(workspace-describe '~a)" (make-string 129 #\z))))
         (eq? 'error (status-of budget (format #f "(workspace-describe ~s)" (make-string 129 #\z)))))))
(test-assert "a normal listing reports nothing omitted"
  (let ((page (value-of budget "(workspace-functions #:prefix \"wide-\" #:limit 5)")))
    (and (= 0 (field page 'omitted)) (not (field page 'omitted-reason)))))
(workspace-close budget)

(test-assert "workspace-help keeps its topics and adds discovery"
  (and (string? (value-of isolated "(workspace-help 'collaboration)"))
       (string-contains (value-of isolated "(workspace-help 'discovery)") "workspace-functions")))

;; A saved definition's docstring survives restart.
(for-each
  (lambda (label make)
    (let* ((path (string-append directory "/" label ".db")) (w (make path)))
      (workspace-evaluate w "(saved-define! 'kept '(lambda (x) \"Kept doc.\" x))")
      (workspace-close w)
      (let ((w (make path)))
        (test-assert (string-append label ": a saved definition keeps its documentation after restart")
          (let ((d (value-of w "(workspace-describe 'kept)")))
            (and (eq? (if (equal? label "isolated") 'saved 'user-defined) (field d 'origin))
                 (equal? "Kept doc." (field d 'documentation)))))
        (workspace-close w))))
  '("isolated" "trusted")
  (list (lambda (path) (make-workspace #:isolated? #t #:state-file path))
        (lambda (path) (make-workspace #:state-file path))))

(workspace-close isolated)
(workspace-close trusted)
(system* "rm" "-rf" directory)
(test-end "guide")
(exit (if (zero? (test-runner-fail-count runner)) 0 1))
