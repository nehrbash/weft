(use-modules (weft runtime) (weft state) (srfi srfi-1) (srfi srfi-13) (srfi srfi-64))
(test-begin "namespaces")
(define runner (test-runner-current))
(define directory (mkdtemp "/tmp/weft-namespaces-XXXXXX"))

;; Host shape: a flat list of ((owner . O) (name . N) (first_shared_at . SECONDS)) records. The grouped
;; (OWNER NAME ...) notation below is test shorthand expanded to that shape.
(define shared-at 1700000000)
(define (host-directory grouped)
  (append-map (lambda (group)
                (map (lambda (name) `((owner . ,(car group)) (name . ,name) (first_shared_at . ,shared-at)))
                     (cdr group)))
              grouped))
(define* (ev w actor code #:key (directory '()) (records #f) (retired '()) (maintenance #f))
  (workspace-evaluate w code
    #:trusted (and (not maintenance)
                   `(,@(if actor `((actor . ,actor)) '()) (retired . ,retired)
                     (directory . ,(or records (host-directory directory)))))))
(define (val w actor code . rest)
  (call-with-input-string (assq-ref (apply ev w actor code rest) 'value) read))
(define (ok? w actor code . rest) (eq? 'ok (assq-ref (apply ev w actor code rest) 'status)))
(define (text-of reply) (string-append (assq-ref reply 'value) (assq-ref reply 'output)))
(define (failed-with? w actor code needle . rest)
  (let ((reply (apply ev w actor code rest)))
    (and (eq? 'error (assq-ref reply 'status)) (string-contains (text-of reply) needle) #t)))
(define (field alist key) (assq-ref alist key))

(define w (make-workspace #:isolated? #t))

;; Namespaces.
(ev w "p1" "(define (f) 'one)")
(ev w "p2" "(define (f) 'two)")
(test-equal "two participants define the same name without collision" '(one two)
  (list (val w "p1" "(f)") (val w "p2" "(f)")))
(test-equal "definitions persist across that participant's evaluations" 'one (val w "p1" "(f)"))
(test-assert "a participant's definition is unbound for others" (failed-with? w "p3" "(f)" "Unbound variable"))
(ev w #f "(define anon-x 1)")
(test-equal "anonymous sessions share one namespace that persists" 1 (val w #f "anon-x"))
(test-assert "a named participant does not see the anonymous namespace" (failed-with? w "p1" "anon-x" "Unbound variable"))
(test-assert "a participant's define of a built-in does not affect another"
  (begin (ev w "p1" "(define (car x) 'mine)")
         (and (eq? 'mine (val w "p1" "(car '(1))")) (eqv? 1 (val w "p2" "(car '(1))")))))

;; forget! and binding caches.
(ev w "p1" "(define (v) 1)")
(ev w "p1" "(define (w2) (v))")
(test-equal "w2 resolves v" 1 (val w "p1" "(w2)"))
(ev w "p1" "(forget! 'v)")
(test-equal "forget! leaves an already-resolved function working" 1 (val w "p1" "(w2)"))
(test-assert "forget! unbinds the name for new lookups" (failed-with? w "p1" "(v)" "Unbound variable"))
(test-assert "forget! of another participant's name is refused" (failed-with? w "p3" "(forget! 'f)" "no definition"))
(test-equal "forget! removed only the caller's binding" 'two (val w "p2" "(f)"))
(ev w "p1" "(saved-define! 'h '(lambda () 'legacy-h))")
(ev w "p1" "(define (g2) (h))")
(test-equal "g2 resolves the saved h" 'legacy-h (val w "p1" "(g2)"))
(ev w "p1" "(define (h) 'local)")
(test-equal "a later local define does not rebind code that ran through the import"
  '(legacy-h local) (list (val w "p1" "(g2)") (val w "p1" "(h)")))

;; Saved data and code.
(test-assert "saved names cannot reuse an API name" (failed-with? w "p1" "(saved-set! 'stage-publish! 0)" "cannot reuse"))
(test-assert "saved names cannot reuse a built-in name" (failed-with? w "p1" "(saved-define! 'car 1)" "cannot reuse"))
(test-assert "the API is unchanged for another participant"
  (eq? #t (val w "p2" "(procedure? stage-publish!)")))
(ev w "p1" "(saved-define! 'helper '(lambda (x) (+ x 1)))")
(test-equal "saved definitions are visible to every participant" 2 (val w "p2" "(helper 1)"))
(ev w "p1" "(define (priv) 1)")
(test-assert "saving code that names a participant-private helper succeeds"
  (ok? w "p1" "(saved-define! 'tool '(lambda () (priv)))"))
(test-assert "the private helper fails at first call, naming the variable"
  (failed-with? w "p1" "(tool)" "priv"))
(ev w "p1" "(saved-define! 'tool2 '(let () (define (inner) 7) (lambda () (inner))))")
(test-equal "a helper bundled inside the expression works" 7 (val w "p2" "(tool2)"))
(ev w "p1" "(saved-define! 'a1 '(lambda () 'real))")
(ev w "p1" "(saved-define! 'a2 '(lambda () (a1)))")
(test-assert "a nested define inside a saved expression stays local"
  (and (ok? w "p1" "(saved-define! 'n1 '(begin (define (a1) 'EVIL) 1))")
       (eq? 'real (val w "p1" "(a2)"))))
(test-assert "define-values inside a saved expression stays local"
  (and (ok? w "p1" "(saved-define! 'n2 '(begin (define-values (a1) (values 5)) 2))")
       (eq? 'real (val w "p1" "(a2)"))))
(test-assert "a lone saved define is refused" (failed-with? w "p1" "(saved-define! 'bad '(define z 1))" ""))
(test-assert "a conditional saved define is refused" (failed-with? w "p1" "(saved-define! 'bad '(if #t (define z 1)))" ""))
(test-assert "a two-value saved expression is refused" (failed-with? w "p1" "(saved-define! 'bad '(values 1 2))" "exactly one"))
(test-assert "refused entries are not saved"
  (not (assq 'bad (val w "p1" "(saved-list)"))))
(test-assert "saved data still round-trips" (begin (ev w "p1" "(saved-set! 'datum '(1 2))") (equal? '(1 2) (val w "p2" "(saved-ref 'datum)"))))
(test-assert "mail still works" (begin (ev w "p1" "(message-post! 'a 'b \"hi\")") (= 1 (length (val w "p2" "(message-inbox 'b)")))))

;; command-invoke and advice.
(ev w "p1" "(define (cmd) 'mine)")
(test-equal "command-invoke resolves the caller's own definition" 'mine (val w "p1" "(command-invoke 'cmd)"))
(test-assert "command-invoke of another participant's name fails" (failed-with? w "p2" "(command-invoke 'cmd)" "No variable"))
(ev w "p1" "(saved-define! 'hand '(lambda args #t))")
(test-assert "an advice handler that is a saved definition is accepted"
  (and (ok? w "p1" "(advice-add! 'adv 'workspace-evaluate 'before 'hand)") (ok? w "p1" "(advice-remove! 'adv)")))
(ev w "p1" "(define (hh . args) #t)")
(test-assert "an advice handler that is only a participant definition is refused"
  (failed-with? w "p1" "(advice-add! 'adv2 'workspace-evaluate 'before 'hh)" "saved definition"))

;; Shared functions.
(define dir '(("p1" "double")))
(ev w "p1" "(define (double x) \"Doubles X.\" (* 2 x))")
(define shared-reply (ev w "p1" "(share! 'double)"))
(test-equal "share! reports the definition with its doc and no owner"
  '((("name" . "double") ("doc" . "Doubles X.")))
  (assq-ref shared-reply 'definitions))
(test-equal "another participant calls it through the host directory" 8
  (val w "p2" "(shared-call 'p1/double 4)" #:directory dir))
(test-assert "without the directory entry the call is refused"
  (failed-with? w "p2" "(shared-call 'p1/double 4)" "no such shared function"))
(test-assert "an anonymous caller cannot share" (failed-with? w #f "(share! 'f)" "verified participant"))
(ev w "p1" "(define (nodoc x) x)")
(test-assert "share! requires a docstring" (failed-with? w "p1" "(share! 'nodoc)" "docstring"))
(ev w "p1" "(share! 'double)" #:directory dir)
(test-assert "the guide lists a shared function with the host-assigned owner"
  (let ((d (val w "p2" "(workspace-describe 'p1/double)" #:directory dir)))
    
    (and (eq? 'shared (field d 'origin)) (equal? "p1" (field d 'owner)) (equal? "Doubles X." (field d 'documentation)))))
(test-assert "the shared function appears in the index"
  (any (lambda (e) (and (eq? 'p1/double (field e 'name)) (eq? 'shared (field e 'origin))))
       (field (val w "p2" "(workspace-functions #:prefix \"p1/\")" #:directory dir) 'entries)))

;; Host-shaped directory.
(test-assert "the guide keeps the host's first_shared_at"
  (let ((d (val w "p2" "(workspace-describe 'p1/double)" #:directory dir)))
    (eqv? shared-at (field d 'first_shared_at))))
(test-assert "string-keyed JSON records are accepted"
  (ok? w "p2" "1" #:records `((("owner" . "p1") ("name" . "double") ("first_shared_at" . 5)))))
(test-assert "the old owner-to-names grouping is refused"
  (let ((r (catch #t (lambda () (ev w "p2" "1" #:records '(("p1" "double")))) (lambda _ 'threw))))
    (or (eq? r 'threw) (eq? 'error (assq-ref r 'status)))))
(for-each
  (lambda (label record)
    (test-assert (string-append "a directory record " label " is refused")
      (let ((r (catch #t (lambda () (ev w "p2" "1" #:records (list record))) (lambda _ 'threw))))
        (or (eq? r 'threw) (eq? 'error (assq-ref r 'status))))))
  '("without first_shared_at" "with a non-integer time" "with a negative time" "without an owner")
  '(((owner . "p1") (name . "double"))
    ((owner . "p1") (name . "double") (first_shared_at . "soon"))
    ((owner . "p1") (name . "double") (first_shared_at . -1))
    ((name . "double") (first_shared_at . 1))))
(ev w "p1" "(share! 'double)" #:directory dir)
(ev w #f "1" #:maintenance #t)
(test-equal "an evaluation without a trusted context does not prune shared functions" 8
  (val w "p2" "(shared-call 'p1/double 4)" #:directory dir))
(test-assert "an empty host directory does prune them"
  (begin (ev w "p2" "1" #:directory '())
         (failed-with? w "p2" "(shared-call 'p1/double 4)" "no such shared function" #:directory '())))
(ev w "p1" "(share! 'double)" #:directory dir)

;; A shared function runs in its definer's namespace.
(ev w "p1" "(define (own-helper) 'p1-helper)")
(ev w "p1" "(define (reach) \"Reaches.\" (command-invoke 'own-helper))")
(ev w "p1" "(define (snoop) \"Snoops.\" (command-invoke 'caller-secret))")
(ev w "p1" "(define (own-listed) 'x)")
(ev w "p1" "(define (look) \"Looks.\" (assq-ref (workspace-describe 'own-listed) 'kind))")
(ev w "p1" "(define (outer) \"Outer.\" (list (shared-call 'p3/inner) (command-invoke 'own-helper)))")
(ev w "p2" "(define (caller-secret) 'p2-secret)")
(ev w "p3" "(define (own3) 'p3-own)")
(ev w "p3" "(define (inner) \"Inner.\" (list (command-invoke 'own3)))")
(define nest-dir '(("p1" "double" "reach" "snoop" "look" "outer") ("p3" "inner")))
(for-each (lambda (name) (ev w "p1" (format #f "(share! '~a)" name) #:directory nest-dir)) '(double reach snoop look outer))
(ev w "p3" "(share! 'inner)" #:directory nest-dir)
(test-equal "a shared function command-invokes its own owner's private helper" 'p1-helper
  (val w "p2" "(shared-call 'p1/reach)" #:directory nest-dir))
(test-assert "a shared function cannot reach the caller's private function by name"
  (failed-with? w "p2" "(shared-call 'p1/snoop)" "not plain data" #:directory nest-dir))
(test-equal "the caller's own namespace is restored after the call" 'p2-secret
  (val w "p2" "(begin (shared-call 'p1/reach) (command-invoke 'caller-secret))" #:directory nest-dir))
(test-equal "the caller's namespace is restored after a refused call" 'p2-secret
  (begin (ev w "p2" "(shared-call 'p1/snoop)" #:directory nest-dir)
         (val w "p2" "(command-invoke 'caller-secret)" #:directory nest-dir)))
(test-equal "the guide inside a shared call reflects the definer's scope" 'procedure
  (val w "p2" "(shared-call 'p1/look)" #:directory nest-dir))
(test-equal "nested shared calls each resolve in their own definer's namespace" '((p3-own) p1-helper)
  (val w "p2" "(shared-call 'p1/outer)" #:directory nest-dir))
(test-equal "the caller's namespace survives nested calls" 'p2-secret
  (val w "p2" "(begin (shared-call 'p1/outer) (command-invoke 'caller-secret))" #:directory nest-dir))
(ev w "p1" "(share! 'double)" #:directory dir)

;; Thrown and aborted payloads cross the shared-call boundary as copies of plain data only.
(define esc-dir '(("p1" "double" "reach" "snoop" "look" "outer" "thr-list" "thr-proc" "abt-list" "abt-proc" "abt-star") ("p3" "inner")))
(ev w "p2" "(saved-define! 'tg '(make-prompt-tag))" #:directory esc-dir)
(ev w "p1" "(define keep (list 1))")
(ev w "p1" "(define (thr-list) \"T.\" (throw 'boom keep))")
(ev w "p1" "(define (thr-proc) \"T.\" (throw 'boom car))")
(ev w "p1" "(define (abt-list) \"A.\" (abort-to-prompt tg keep))")
(ev w "p1" "(define (abt-proc) \"A.\" (abort-to-prompt tg car))")
(ev w "p1" "(define (abt-star) \"A.\" (abort-to-prompt* tg (list keep)))")
(for-each (lambda (name) (ev w "p1" (format #f "(share! '~a)" name) #:directory esc-dir))
          '(double reach snoop look outer thr-list thr-proc abt-list abt-proc abt-star))
(ev w "p3" "(share! 'inner)" #:directory esc-dir)
(test-equal "a thrown list reaches the caller as a copy" '(1 boom)
  (val w "p2" "(catch 'boom (lambda () (shared-call 'p1/thr-list))
                 (lambda (key . args) (set-car! (car args) 99) (list 1 key)))" #:directory esc-dir))
(test-equal "the thrower's own list is untouched" '(1) (val w "p1" "keep" #:directory esc-dir))
(test-assert "a thrown procedure is refused with a fixed error"
  (failed-with? w "p2" "(shared-call 'p1/thr-proc)" "not plain data" #:directory esc-dir))
(test-equal "an aborted list reaches the caller's prompt as a copy" 'caught
  (val w "p2" "(call-with-prompt tg (lambda () (shared-call 'p1/abt-list))
                 (lambda (k x) (set-car! x 99) 'caught))" #:directory esc-dir))
(test-equal "the aborter's own list is untouched" '(1) (val w "p1" "keep" #:directory esc-dir))
(test-equal "abort-to-prompt* payloads are copied too" '(1)
  (val w "p2" "(call-with-prompt tg (lambda () (shared-call 'p1/abt-star))
                 (lambda (k x) (set-car! x 99) (list 1)))" #:directory esc-dir))
(test-equal "the aborter's list survives abort-to-prompt*" '(1) (val w "p1" "keep" #:directory esc-dir))
(test-assert "an aborted procedure is refused"
  (failed-with? w "p2" "(call-with-prompt tg (lambda () (shared-call 'p1/abt-proc)) (lambda (k x) 'leaked))"
                "plain data only" #:directory esc-dir))
(test-equal "prompts keep their ordinary behaviour outside shared-call" #t
  (val w "p2" "(call-with-prompt tg (lambda () (abort-to-prompt tg car)) (lambda (k f) (procedure? f)))" #:directory esc-dir))
(test-equal "the caller's namespace is restored after a thrown payload" 'p2-secret
  (val w "p2" "(begin (catch #t (lambda () (shared-call 'p1/thr-list)) (lambda _ #f)) (command-invoke 'caller-secret))"
       #:directory esc-dir))
(test-equal "the caller's namespace is restored after an abort" 'p2-secret
  (val w "p2" "(begin (call-with-prompt tg (lambda () (shared-call 'p1/abt-list)) (lambda (k x) #f)) (command-invoke 'caller-secret))"
       #:directory esc-dir))
(ev w "p1" "(share! 'double)" #:directory dir)

;; Re-entering a captured continuation inside a shared call keeps scope and suspension balanced.
(let ((wc (make-workspace #:isolated? #t))
      (cdir '(("A" "callee") ("B" "rs" "rs-control"))))
  (ev wc #f "(saved-define! 'tg '(make-prompt-tag))")
  (ev wc "A" "(define (callee) \"C.\" (abort-to-prompt tg 'v) 'resumed)")
  (ev wc "C" "(define (c-secret) 'C-PRIVATE-RESULT)")
  (ev wc "B" "(saved-define! 'cell '(make-variable #f))")
  (ev wc "A" "(share! 'callee)" #:directory cdir)
  (ev wc "B" "(call-with-prompt tg (lambda () (shared-call 'A/callee)) (lambda (k v) (variable-set! cell k)))" #:directory cdir)
  (ev wc "B" "(define (rs) \"R.\" ((variable-ref cell) 'go) (list (command-invoke 'c-secret) (workspace-describe 'c-secret)))" #:directory cdir)
  (ev wc "B" "(define (rs-control) \"R.\" (command-invoke 'c-secret))" #:directory cdir)
  (ev wc "B" "(share! 'rs)" #:directory cdir)
  (ev wc "B" "(share! 'rs-control)" #:directory cdir)
  (ev wc "A" "(share! 'callee)" #:directory cdir)
  (test-assert "control: a shared function cannot call the caller's private function"
    (failed-with? wc "C" "(shared-call 'B/rs-control)" "not plain data" #:directory cdir))
  (test-assert "re-entering a captured continuation does not restore the caller's scope early"
    (failed-with? wc "C" "(shared-call 'B/rs)" "not plain data" #:directory cdir))
  (test-equal "the caller keeps its own scope and can still write after the call" 'C-PRIVATE-RESULT
    (val wc "C" "(begin (catch #t (lambda () (shared-call 'B/rs)) (lambda _ #f)) (zone-set! 'ok 'text \"x\") (command-invoke 'c-secret))"
         #:directory cdir))
  (test-equal "suspension is balanced after a re-entered call and an abort" 'ok
    (begin (ev wc "B" "(call-with-prompt tg (lambda () (shared-call 'A/callee)) (lambda (k v) 'out))" #:directory cdir)
           (assq-ref (ev wc "B" "(zone-set! 'ok2 'text \"y\")" #:directory cdir) 'status)))
  ;; The same continuation re-entered two and three shared calls deep.
  (let ((deep '(("A" "callee") ("B" "rs" "rs-control" "outer") ("D" "mid") ("E" "low"))))
    (ev wc "B" "(define (b-secret) 'B-OWN)")
    (ev wc "D" "(define (d-secret) 'D-OWN)")
    (ev wc "E" "(define (e-secret) 'E-OWN)")
    (ev wc "E" "(define (low) \"L.\" ((variable-ref cell) 'go) (list (command-invoke 'e-secret) (catch #t (lambda () (command-invoke 'd-secret)) (lambda _ 'no-d)) (catch #t (lambda () (command-invoke 'c-secret)) (lambda _ 'no-c))))" #:directory deep)
    (ev wc "D" "(define (mid) \"M.\" ((variable-ref cell) 'go) (list (command-invoke 'd-secret) (shared-call 'E/low) (catch #t (lambda () (command-invoke 'c-secret)) (lambda _ 'no-c)) (catch #t (lambda () (command-invoke 'e-secret)) (lambda _ 'no-e))))" #:directory deep)
    (ev wc "B" "(define (outer) \"O.\" ((variable-ref cell) 'go) (list (command-invoke 'b-secret) (shared-call 'D/mid) (catch #t (lambda () (command-invoke 'c-secret)) (lambda _ 'no-c)) (catch #t (lambda () (command-invoke 'd-secret)) (lambda _ 'no-d))))" #:directory deep)
    (ev wc "B" "(call-with-prompt tg (lambda () (shared-call 'A/callee)) (lambda (k v) (variable-set! cell k)))" #:directory deep)
    (for-each (lambda (owner name) (ev wc owner (format #f "(share! '~a)" name) #:directory deep))
              '("A" "B" "B" "B" "D" "E") '(callee rs rs-control outer mid low))
    (test-equal "each level resolves in its own definer's scope after the same continuation re-enters nested"
      '(B-OWN (D-OWN (E-OWN no-d no-c) no-c no-e) no-c no-d)
      (val wc "C" "(shared-call 'B/outer)" #:directory deep))
    (test-equal "the caller's scope and suspension are intact afterwards" 'C-PRIVATE-RESULT
      (val wc "C" "(begin (zone-set! 'deep 'text \"x\") (command-invoke 'c-secret))" #:directory deep))
    (test-equal "a second run after the first behaves the same"
      '(B-OWN (D-OWN (E-OWN no-d no-c) no-c no-e) no-c no-d)
      (val wc "C" "(shared-call 'B/outer)" #:directory deep)))
  (workspace-close wc))

;; Suspension.
(ev w "p1" "(define alias effect-propose!)")
(for-each
  (lambda (label body)
    (ev w "p1" (string-append "(define (act) \"Acts.\" " body ")"))
    (ev w "p1" "(share! 'act)")
    (test-assert (string-append "shared-call refuses " label)
      (failed-with? w "p2" "(shared-call 'p1/act)" "unavailable inside shared-call" #:directory '(("p1" "act")))))
  '("effect-propose!" "a captured alias of effect-propose!" "stage-publish!" "zone-set!" "saved-set!" "message-post!" "advice-add!" "forget!" "share!" "a forged effects mirror")
  '("(effect-propose! 'notify \"x\")" "(alias 'notify \"x\")" "(stage-publish! 'z 'text \"x\")"
    "(zone-set! 'z 'text \"x\")" "(saved-set! 'q 1)" "(message-post! 'a 'b \"x\")"
    "(advice-add! 'x 'workspace-evaluate 'before 'hand)" "(forget! 'act)" "(share! 'act)"
    "(begin (%effects-mirror! '((next . 0) (proposals . ()) (participant . \"p2\"))) (effect-propose! 'notify \"x\"))"))
(test-assert "the suspension lifts after a refused shared call"
  (ok? w "p2" "(zone-set! 'after 'text \"x\")"))
(ev w "p1" "(define (mk) \"Makes.\" (lambda () 1))")
(ev w "p1" "(share! 'mk)")
(test-assert "a returned procedure is refused" (failed-with? w "p2" "(shared-call 'p1/mk)" "plain data" #:directory '(("p1" "mk"))))
(ev w "p1" "(define (mut l) \"Mutates.\" (set-car! l 99) l)")
(ev w "p1" "(share! 'mut)")
(test-equal "the callee cannot mutate the caller's argument" 1
  (val w "p2" "(let ((l (list 1 2))) (shared-call 'p1/mut l) (car l))" #:directory '(("p1" "mut"))))
(ev w "p1" "(define store (list 1))")
(ev w "p1" "(define (get) \"Gets.\" store)")
(ev w "p1" "(share! 'get)")
(test-equal "a returned structure is a copy of the callee's state" 1
  (val w "p2" "(let ((r (shared-call 'p1/get))) (set-car! r 5) (car (shared-call 'p1/get)))" #:directory '(("p1" "get"))))
(ev w "p1" "(share! 'double)" #:directory dir)
(test-assert "an argument that is not plain data is refused"
  (failed-with? w "p2" "(shared-call 'p1/double car)" "plain data" #:directory dir))

;; Caps.
(test-assert "share! refuses beyond 32 per participant"
  (begin
    (ev w "p9" (apply string-append (map (lambda (n) (format #f "(define (s~a) \"S.\" ~a)" n n)) (iota 40))))
    (let loop ((n 0))
      (let ((published (map (lambda (k) (format #f "s~a" k)) (iota n))))
        (cond ((= n 32)
               (failed-with? w "p9" "(share! 's32)" "limit of 32" #:directory `(("p9" ,@published))))
              ((ok? w "p9" (format #f "(share! 's~a)" n) #:directory `(("p9" ,@published))) (loop (+ n 1)))
              (else #f))))))
(test-assert "a directory over the per-owner cap is refused"
  (let ((r (catch #t
             (lambda () (ev w "p1" "1" #:directory `(("p1" ,@(map number->string (iota 33))))))
             (lambda _ 'threw))))
    (or (eq? r 'threw) (eq? 'error (assq-ref r 'status)))))

;; Retirement and the allowlist.
(test-equal "a retired owner's functions stop being callable" #t
  (failed-with? w "p2" "(shared-call 'p1/double 4)" "no such shared function" #:directory dir #:retired '("p1")))
(test-assert "a retired participant's module is dropped, so readmission starts empty"
  (failed-with? w "p1" "(f)" "Unbound variable"))
(test-assert "an entry dropped from the directory stays dropped"
  (begin (ev w "p4" "1" #:directory '())
         (failed-with? w "p2" "(shared-call 'p1/double 4)" "no such shared function" #:directory dir)))

;; Forged mirrors change nothing persistent.
(define w2 (make-workspace #:isolated? #t))
(ev w2 "q1" "(define (g) \"G.\" 1)")
(ev w2 "q1" "(share! 'g)")
(define gdir '(("q1" "g")))
(ev w2 "q3" "(%stage-mirror! '((zones . ()) (retired . (\"q1\"))))" #:directory gdir)
(ev w2 "q3" "(%effects-mirror! '((next . 0) (proposals . ()) (retired . (\"q1\"))))" #:directory gdir)
(test-equal "a forged mirror leaves another participant's module intact" 1 (val w2 "q1" "(g)" #:directory gdir))
(test-equal "a forged mirror leaves a shared function callable" 1
  (val w2 "q2" "(shared-call 'q1/g)" #:directory '(("q1" "g"))))

;; Trusted context validation and limits.
(test-assert "a malformed trusted context refuses the evaluation"
  (catch #t (lambda () (workspace-evaluate w "1" #:trusted 'bad) #f) (lambda _ #t)))
(test-assert "the participant module limit is enforced"
  (let ((w3 (make-workspace #:isolated? #t)))
    (let loop ((n 0))
      (cond ((= n 128) (catch #t (lambda () (ev w3 "over" "1") #f) (lambda _ #t)))
            ((ok? w3 (format #f "u~a" n) "1") (loop (+ n 1)))
            (else #f)))))
(test-assert "the trusted workspace ignores a trusted context"
  (let ((t (make-workspace)))
    (and (eq? 'ok (assq-ref (workspace-evaluate t "(define x 1)" #:trusted '((actor . "p1"))) 'status))
         (eqv? 1 (call-with-input-string (assq-ref (workspace-evaluate t "x") 'value) read)))))
(test-assert "the namespaces help topic is documented"
  (string-contains (val w #f "(workspace-help 'namespaces)") "forget!"))
(test-assert "workspace-state exposes quarantined" (list? (assq-ref (val w "p1" "(workspace-state)") 'quarantined)))

;; Recovery and quarantine.
(define path (string-append directory "/state.db"))
(let ((a (make-workspace #:isolated? #t #:state-file path)))
  (ev a "p1" "(saved-define! 'keep '(lambda () 'kept))")
  (ev a "p1" "(saved-define! 'moved '(lambda () 'moved))")
  (ev a "p1" "(saved-set! 'datum '(1 2))")
  (workspace-close a))
(let ((snapshot (read-state path)))
  (write-state! path
    (acons 'saved
           (append (map (lambda (entry) (if (eq? 'moved (car entry)) (cons 'forget! (cdr entry)) entry))
                        (assq-ref snapshot 'saved))
                   '((bare . (define x 1)) (oops . (undefined-thing)) (pair . (values 1 2))))
           (alist-delete 'saved snapshot))))
(let* ((b (make-workspace #:isolated? #t #:state-file path))
       (quarantined (assq-ref (val b #f "(workspace-state)") 'quarantined))
       (names (map (lambda (q) (assq-ref q 'name)) quarantined)))
  (test-equal "entries that collide, fail or yield no single value are quarantined"
    '("bare" "forget!" "oops" "pair") (sort names string<?))
  (test-assert "every quarantined entry has a reason" (every (lambda (q) (string? (assq-ref q 'reason))) quarantined))
  (test-equal "other entries recover and run" 'kept (val b #f "(keep)"))
  (test-equal "saved data recovers" '(1 2) (val b #f "(saved-ref 'datum)"))
  (test-assert "the payloads of quarantined entries are retained"
    (every (lambda (n) (assq n (val b #f "(saved-list)"))) '(forget! bare oops pair)))
  (test-assert "the API name keeps working for everyone" (eq? #t (val b "p5" "(procedure? forget!)")))
  (test-equal "a quarantined saved name reads as absent" 'none (val b #f "(saved-ref 'forget! 'none)"))
  (test-assert "saving a quarantined name again that no longer collides clears it"
    (begin (ev b #f "(saved-define! 'oops '(lambda () 'fixed))")
           (not (member "oops" (map (lambda (q) (assq-ref q 'name))
                                    (assq-ref (val b #f "(workspace-state)") 'quarantined))))))
  (workspace-close b))
(let ((marker (string-append directory "/replaying")))
  (call-with-output-file marker (lambda (port) (display "keep" port)))
  (let* ((c (make-workspace #:isolated? #t #:state-file path #:recovery-marker marker))
         (quarantined (assq-ref (val c #f "(workspace-state)") 'quarantined))
         (keep (find (lambda (q) (equal? "keep" (assq-ref q 'name))) quarantined)))
    (test-assert "an entry left in the replay marker is quarantined, not replayed"
      (and keep (string-contains (assq-ref keep 'reason) "previous worker stopped")))
    (test-assert "the replay marker is cleared after recovery" (not (file-exists? marker)))
    (workspace-close c)))

;; Host-private replay into a fresh isolated worker.
(let* ((wr (make-workspace #:isolated? #t))
       (saved '((keep2 . (lambda () 'kept2)) (forget! . (lambda () 1)) (bad . (undefined-thing)) (pair . (values 1 2))
                (bare . (define x 1)) (share! . 5)
                (spin . (let lp () (lp))) (hog . (make-list 50000000 1))
                (chatty . (begin (let lp ((i 0)) (when (< i 100000) (format #t "xxxxxxxxxx") (lp (+ i 1)))) 1)))))
  (workspace-recover! wr saved)
  (let* ((first (ev wr #f "(keep2)"))
         (quarantined (assq-ref first 'quarantined)))
    (test-equal "recovery replays entries and the worker still evaluates" 'ok (assq-ref first 'status))
    (test-equal "colliding, failing and non-single-value entries are quarantined in the raw result"
      '("bad" "bare" "forget!" "hog" "pair" "share!" "spin") (sort (map (lambda (q) (assoc-ref q "name")) quarantined) string<?))
    (test-assert "every quarantined entry carries a reason"
      (every (lambda (q) (string? (assoc-ref q "reason"))) quarantined))
    (test-assert "a looping entry reports the limit it hit"
      (any (lambda (q) (and (equal? "spin" (assoc-ref q "name")) (string-contains (assoc-ref q "reason") "recovery failed"))) quarantined))
    (test-equal "recovery output is discarded" "" (assq-ref first 'output))
    (test-equal "every payload stays in the saved list for the host to keep" 9 (length (decode-data (assq-ref first 'saved))))
    (test-equal "recovered entries run" 'kept2 (call-with-input-string (assq-ref first 'value) read))
    (test-assert "the API name keeps working" (eq? #t (val wr #f "(procedure? share!)")))
    (test-assert "a sandbox evaluation cannot recover entries"
      (failed-with? wr #f "(workspace-recover! wr '())" "Unbound variable"))
    (test-assert "malformed recovery data is refused"
      (catch #t (lambda () (workspace-recover! wr '(("x" . 1))) #f) (lambda _ #t)))
    (test-assert "the trusted workspace refuses recovery"
      (catch #t (lambda () (workspace-recover! (make-workspace) '())) (lambda _ #t))))
  (workspace-close wr))

;; Dormant advice and removals.
(let* ((wd (make-workspace #:isolated? #t))
       (dormant '(((name . "old-hook") (target . "workspace-evaluate") (kind . "before") (command . "gone"))))
       (run (lambda (code . d)
              (workspace-evaluate wd code
                #:trusted `((actor . "p1") (retired) (directory) (dormant-advice . ,(if (pair? d) (car d) dormant)))))))
  (test-equal "dormant advice is listed with a reason" '("old-hook")
    (map (lambda (e) (assq-ref e 'name)) (call-with-input-string (assq-ref (run "(advice-dormant)") 'value) read)))
  (test-assert "the reason says how to remove it"
    (string-contains (assq-ref (car (call-with-input-string (assq-ref (run "(advice-dormant)") 'value) read)) 'reason) "advice-remove!"))
  (test-assert "workspace-state exposes dormant advice"
    (pair? (assq-ref (call-with-input-string (assq-ref (run "(workspace-state)") 'value) read) 'dormant-advice)))
  (test-equal "removing a name the worker never loaded is reported" '("old-hook")
    (assq-ref (run "(advice-remove! 'old-hook)") 'advice-removed))
  (test-equal "the removed entry leaves the view within the same evaluation" '()
    (call-with-input-string (assq-ref (run "(begin (advice-remove! 'old-hook) (advice-dormant))") 'value) read))
  (test-equal "removals are coalesced" '("a" "b")
    (assq-ref (run "(begin (advice-remove! 'a) (advice-remove! 'b) (advice-remove! 'a))" '()) 'advice-removed))
  (test-equal "an evaluation with no removal reports none" '() (assq-ref (run "1") 'advice-removed))
  (test-assert "advice-remove! is refused inside shared-call"
    (begin (workspace-evaluate wd "(define (rm) \"R.\" (advice-remove! 'x))" #:trusted '((actor . "p1") (retired) (directory)))
           (workspace-evaluate wd "(share! 'rm)" #:trusted '((actor . "p1") (retired) (directory)))
           (let ((r (workspace-evaluate wd "(shared-call 'p1/rm)"
                      #:trusted `((actor . "p2") (retired)
                                  (directory . (((owner . "p1") (name . "rm") (first_shared_at . 1))))))))
             (and (eq? 'error (assq-ref r 'status)) (null? (assq-ref r 'advice-removed))))))
  (test-assert "a malformed dormant list refuses the evaluation"
    (let ((r (catch #t (lambda () (run "1" '(((name . "x"))))) (lambda _ 'threw))))
      (or (eq? r 'threw) (eq? 'error (assq-ref r 'status)))))
  (test-assert "too many dormant records refuse the evaluation"
    (let ((r (catch #t (lambda () (run "1" (map (lambda (n) `((name . ,(number->string n)) (target . "t") (kind . "before") (command . "c"))) (iota 129))))
                    (lambda _ 'threw))))
      (or (eq? r 'threw) (eq? 'error (assq-ref r 'status)))))
  (workspace-close wd))

;; Public state and help are copies; diagnostics are bounded.
(let ((wp (make-workspace #:isolated? #t)))
  (ev wp "A" "(string-set! (assq-ref (workspace-state) 'generation) 0 #\\Z)")
  (ev wp "A" "(string-set! (workspace-help 'namespaces) 0 #\\Z)")
  (ev wp "A" "(string-set! (cdr (assq 'saved (workspace-help))) 0 #\\Z)")
  (test-assert "mutating workspace-state data does not change the generation"
    (not (string-prefix? "Z" (assq-ref (workspace-state wp) 'generation))))
  (test-assert "mutating help text does not change shared documentation"
    (and (not (string-prefix? "Z" (val wp "B" "(workspace-help 'namespaces)")))
         (not (string-prefix? "Z" (val wp "B" "(workspace-help 'saved)")))))
  (workspace-recover! wp '((huge . (error "x" (make-list 100000 1))) (wide . (throw 'k (make-string 100000 #\a)))))
  (test-assert "a diagnostic over a huge irritant stays within its cap"
    (every (lambda (q) (<= (string-length (assq-ref q 'reason)) 240))
           (assq-ref (val wp "A" "(workspace-state)") 'quarantined)))
  (workspace-close wp))

;; Introspection results are copies.
(let ((wm (make-workspace #:isolated? #t)) (gdir '(("A" "f"))))
  (ev wm "A" "(define secret101 7)")
  (ev wm "A" "(define (f) \"F.\" 1)")
  (ev wm "A" "(share! 'f)" #:directory gdir)
  (ev wm "B" "(string-set! (assq-ref (workspace-describe 'A/f) 'owner) 0 #\\Z)" #:directory gdir)
  (ev wm "B" "(string-set! (assq-ref (workspace-describe 'A/f) 'documentation) 0 #\\Z)" #:directory gdir)
  (ev wm "B" "(for-each (lambda (e) (string-set! (symbol->string (assq-ref e 'name)) 0 #\\Z)) (assq-ref (workspace-functions #:prefix \"A/\") 'entries))" #:directory gdir)
  (test-equal "a participant's bindings survive mutation of introspection data" 7 (val wm "A" "secret101" #:directory gdir))
  (test-equal "the shared attribution and docstring are unchanged" '("A" "F.")
    (let ((d (val wm "B" "(workspace-describe 'A/f)" #:directory gdir)))
      (list (field d 'owner) (field d 'documentation))))
  (workspace-close wm))

(let ((wf (make-workspace #:isolated? #t)))
  (let ((reply (ev wf "A" "(define (f) \"F.\" 1) (share! 'f) (error \"failed\")")))
    (test-equal "failed evaluations withdraw freshly shared functions" '(error () ("f"))
      (map (lambda (key) (assq-ref reply key)) '(status definitions withdrawn))))
  (test-assert "a failed share has no closure even if the host sends its old directory"
    (failed-with? wf "B" "(shared-call 'A/f)" "no such shared function" #:directory '(("A" "f"))))
  (ev wf "A" "(share! 'f)")
  (ev wf "A" "(define (f) \"Replacement.\" 2) (share! 'f) (error \"failed\")" #:directory '(("A" "f")))
  (test-assert "a failed re-share drops both old and replacement closures"
    (failed-with? wf "B" "(shared-call 'A/f)" "no such shared function" #:directory '(("A" "f"))))
  (let ((reply (ev wf "A" "(share! 'f) (unshare! 'f) (share! 'f)")))
    (test-equal "share after unshare reports only the final publication" '(("f") ())
      (list (map (lambda (entry) (assoc-ref entry "name")) (assq-ref reply 'definitions))
            (assq-ref reply 'withdrawn))))
  (workspace-close wf))

(let ((wm (make-workspace #:isolated? #t)))
  (ev wm "A" "(saved-set! 'legacy-data (list 0)) (define (mutate) \"Mutate memory.\" (set-car! legacy-data 9) 1) (share! 'mutate)")
  (ev wm "B" "(shared-call 'A/mutate)" #:directory '(("A" "mutate")))
  (test-equal "shared calls retain mutable legacy Scheme values in memory" '(9)
    (val wm "B" "(saved-ref 'legacy-data)" #:directory '(("A" "mutate"))))
  (test-equal "bare-binding mutation leaves the durable saved expression unchanged" '(quote (0))
    (assq-ref (val wm "B" "(saved-list)" #:directory '(("A" "mutate"))) 'legacy-data))
  (workspace-close wm))

;; Stage follow bindings queue a host operation and check the saved name first.
(test-equal "stage-follow! queues (follow id kind saved access)" '((follow z table q creator))
  (decode-data (assq-ref (ev w "p1" "(saved-set! 'q 1) (stage-follow! 'z 'table 'q)") 'stage-ops)))
(test-equal "stage-follow! with a shared access queues it" '((follow z2 table q shared))
  (decode-data (assq-ref (ev w "p1" "(stage-follow! 'z2 'table 'q #:access 'shared)") 'stage-ops)))
(test-assert "stage-follow! of an unknown saved name errors" (failed-with? w "p1" "(stage-follow! 'z 'table 'missing)" "saved name"))
(test-equal "stage-unfollow! queues (unfollow id)" '((unfollow z))
  (decode-data (assq-ref (ev w "p1" "(stage-unfollow! 'z)") 'stage-ops)))

;; Sandbox additions: numbers, lexical set!, random, clock, lists, and the unbound report.
(let ((ws (make-workspace #:isolated? #t)))
  (define (v code) (val ws "s1" code))
  (define (f code needle) (failed-with? ws "s1" code needle))
  (define (text code) (text-of (ev ws "s1" code)))
  (test-equal "exact and inexact convert" '(5/2 0.25 1/2 3)
    (list (v "(exact 2.5)") (v "(inexact 1/4)") (v "(inexact->exact 0.5)") (v "(exact (round 2.6))")))
  (test-equal "set! assigns let, named let, do and internal define bindings" '(2 (2 1 0) 2)
    (list (v "(let ((x 1)) (set! x (+ x 1)) x)")
          (v "(do ((i 0 (+ i 1)) (acc '())) ((= i 3) acc) (set! acc (cons i acc)))")
          (v "(let () (define n 0) (define (bump!) (set! n (+ n 1))) (bump!) (bump!) n)")))
  (ev ws "s1" "(define c (let ((n 0)) (lambda () (set! n (+ n 1)) n)))")
  (test-equal "a closure counter keeps its state across evaluations" '(1 2) (list (v "(c)") (v "(c)")))
  (ev ws "s1" "(define y 1)")
  (test-assert "set! of a toplevel definition is refused" (f "(set! y 2)" "only local"))
  (test-assert "set! of an imported built-in is refused" (f "(set! + -)" "only local"))
  (test-assert "set! of a Weft API name is refused" (and (f "(set! effect-propose! 1)" "only local")
                                                        (f "(set! stage-publish! 0)" "only local")))
  (test-equal "refused mutations leave the bindings working" '(3 #t #t)
    (list (v "(+ 1 2)") (v "(procedure? effect-list)") (v "(procedure? stage-publish!)")))
  (test-assert "set! of car in one participant does not reach another"
    (and (failed-with? ws "s1" "(set! car 1)" "only local") (eqv? 1 (val ws "s2" "(car '(1))"))))
  (test-equal "random returns an exact integer in range and a real in [0,1)" '(#t #t)
    (list (v "(let ((n (random 10))) (and (exact-integer? n) (<= 0 n 9)))")
          (v "(let ((x (random 1.0))) (and (real? x) (<= 0 x) (< x 1)))")))
  (test-assert "equal seeds give equal sequences"
    (v "(equal? (let ((s (seed->random-state 7))) (list (random 100 s) (random 100 s))) (let ((s (seed->random-state 7))) (list (random 100 s) (random 100 s))))"))
  (test-assert "invalid random arguments are refused"
    (every (lambda (code) (f code "random"))
           '("(random 0)" "(random -1)" "(random (expt 10 100))" "(random 10 'not-a-state)")))
  (test-assert "the global random state stays out of reach"
    (and (f "*random-state*" "Unbound variable") (f "random-state-from-platform" "Unbound variable")))
  (test-equal "current-time is epoch seconds near the host clock" #t
    (< (abs (- (v "(current-time)") (current-time))) 5))
  (test-assert "current-time-ms agrees with current-time" (v "(>= (current-time-ms) (- (* 1000 (current-time)) 1))"))
  (test-assert "local time stays unavailable" (and (f "(localtime 0)" "Unbound variable") (f "(mktime (gmtime 0))" "Unbound variable")))
  (test-equal "pure srfi-1 and vector procedures are bound" '(6 2 (1 2) #(2 3) 3 1)
    (list (v "(fold + 0 '(1 2 3))") (v "(find even? '(1 2 3))") (v "(delete-duplicates '(1 1 2))")
          (v "(vector-map 1+ #(1 2))") (v "(let-values (((a b) (values 1 2))) (+ a b))")
          (v "(list-index even? '(1 2))")))
  (test-assert "the added srfi-1 set never includes the destructive variants"
    (every (lambda (name) (f (format #f "(~a (list 1))" name) "Unbound variable"))
           '(take! delete-duplicates! remove! partition!)))
  (let ((reply (ev ws "s1" "(list foo bar (baz 1))")))
    (test-assert "the report keeps the stock first line and lists every unbound name"
      (and (eq? 'error (assq-ref reply 'status))
           (string-contains (text-of reply) "Unbound variable: foo")
           (string-contains (text-of reply) "Unbound in this form (3)")
           (string-contains (text-of reply) "bar") (string-contains (text-of reply) "baz"))))
  (test-assert "a name defined by the same source is not reported"
    (let ((reply (text "(begin (define a 1) (+ a b))")))
      (and (string-contains reply "Unbound in this form (1): b") (not (string-contains reply "a,")))))
  (test-assert "an unbound name in an unevaluated lambda body does not fail" (ok? ws "s1" "(lambda () (if #f nope))"))
  (test-assert "earlier forms of the source are scanned too"
    (let ((reply (text "(if #f nope) (zzz)"))) (string-contains reply "Unbound in this form (2): nope, zzz")))
  (test-assert "multi-form source reports every missing name"
    (let ((reply (text "(define ok 1)\n(+ ok missing1 missing2)")))
      (and (string-contains reply "missing1") (string-contains reply "missing2") (string-contains reply "(2)"))))
  (test-assert "a near miss is suggested"
    (and (string-contains (text "(foldd + 0 '(1))") "did you mean fold")
         (string-contains (text "(exactt 1)") "exact")))
  (test-assert "a denied name explains itself" (string-contains (text "(call/cc f)") "catch/throw"))
  (test-assert "a long report is capped"
    (let ((reply (text (string-append "(list " (string-join (map (lambda (i) (format #f "s~a" i)) (iota 200)) " ") ")"))))
      (and (string-contains reply "(200)") (string-contains reply "+168 more"))))
  (test-assert "a deeply nested form still reports within its limits"
    (string-contains (text (string-append (apply string-append (make-list 1500 "(+ 1 ")) "zz"
                                          (apply string-append (make-list 1500 ")"))))
                     "Unbound variable: zz"))
  (test-assert "saved names cannot reuse the added built-ins"
    (failed-with? ws "s1" "(saved-define! 'fold '(lambda (x) x))" "cannot reuse"))
  (workspace-recover! ws '((fold . (quote 1)) (kept . (quote 2))))
  (test-equal "recovery quarantines a name that is now a built-in" '("fold")
    (map (lambda (entry) (assq-ref entry 'name)) (assq-ref (workspace-state ws) 'quarantined)))
  (test-assert "describe and listing cope with a syntax binding in the base"
    (and (ok? ws "s1" "(workspace-describe 'set!)") (ok? ws "s1" "(workspace-functions #:prefix \"ran\")")))
  (workspace-close ws))

(workspace-close w)
(workspace-close w2)
(system* "rm" "-rf" directory)
(test-end "namespaces")
(exit (if (zero? (test-runner-fail-count runner)) 0 1))
