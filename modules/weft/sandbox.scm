(define-module (weft sandbox)
  #:use-module (system syntax)
  #:use-module (language tree-il)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 sandbox)
  #:use-module (weft deadline)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:export (sandbox-extra-bindings install-sandbox-extras! unbound-report))

;; Import sets appended to Guile's all-pure-and-impure-bindings. Mutating srfi-1 variants stay out.
(define sandbox-extra-bindings
  '(((guile)
     inexact->exact make-promise
     gmtime strftime tm:sec tm:min tm:hour tm:mday tm:mon tm:year tm:wday tm:yday
     call-with-output-string)
    ((rnrs base) exact inexact vector-map vector-for-each)
    ((srfi srfi-11) let-values let*-values)
    ((ice-9 receive) receive)
    ((srfi srfi-1)
     fold fold-right reduce reduce-right remove partition delete-duplicates find find-tail any every
     take drop take-while drop-while span break last filter-map append-map list-index list-tabulate
     count first second third fourth fifth concatenate zip unfold
     lset-adjoin lset-union lset-intersection lset-difference)))

;; Guile cannot stop set! on imported bindings, so only lexical targets are assignable.
(define-syntax local-set!
  (lambda (x)
    (syntax-case x ()
      ((_ id val)
       (and (identifier? #'id)
            (eq? 'lexical (call-with-values (lambda () (syntax-local-binding #'id))
                            (lambda (type . rest) type))))
       #'(set! id val))
      ((_ id val)
       (syntax-violation 'set! "only local bindings (let, let*, letrec, named let, do, lambda parameters, internal define) can be assigned; use (define name ...) at toplevel, or a (make-variable v) cell with variable-ref and variable-set! for shared state" x #'id)))))

(define-record-type <sandbox-random-state>
  (make-sandbox-random-state state)
  sandbox-random-state?
  (state sandbox-random-state-ref))

(define (install-sandbox-extras! module)
  "Define the lexical-only set!, a private random state, seeded streams and wall-clock reads in MODULE."
  (let ((state (random-state-from-platform)))
    (define (state-of s)
      (cond ((eq? s 'default) state)
            ((sandbox-random-state? s) (sandbox-random-state-ref s))
            (else (error "random: the state must come from seed->random-state"))))
    (module-define! module 'set! (module-ref (resolve-module '(weft sandbox)) 'local-set!))
    (module-define! module 'random
      (lambda* (n #:optional (s 'default))
        (unless (or (and (exact-integer? n) (<= 1 n (expt 2 128)))
                    (and (real? n) (inexact? n) (< 0 n) (< n +inf.0)))
          (error "random: expected a positive exact integer up to 2^128 or a positive inexact real" n))
        (random n (state-of s))))
    (module-define! module 'seed->random-state
      (lambda (seed)
        (unless (or (and (exact-integer? seed) (< (abs seed) (expt 2 128)))
                    (and (string? seed) (<= (string-length seed) 256)))
          (error "seed->random-state: expected an exact integer or a string seed"))
        (make-sandbox-random-state (seed->random-state seed))))
    (module-define! module 'random-state? sandbox-random-state?)
    (module-define! module 'current-time (lambda () (car (gettimeofday))))
    (module-define! module 'current-time-ms
      (lambda () (let ((now (gettimeofday))) (+ (* 1000 (car now)) (quotient (cdr now) 1000)))))))

(define denied-hints
  '((call/cc . "not available in the sandbox; use catch/throw or call-with-prompt")
    (call-with-current-continuation . "not available in the sandbox; use catch/throw or call-with-prompt")
    (dynamic-wind . "not available in the sandbox")
    (system . "the sandbox has no process access")
    (system* . "the sandbox has no process access")
    (open-file . "the sandbox has no file access")
    (open-input-file . "the sandbox has no file access")
    (open-output-file . "the sandbox has no file access")
    (getenv . "the sandbox has no host environment")
    (localtime . "use gmtime; the sandbox has no time zone")
    (mktime . "use current-time for epoch seconds")
    (current-date . "use (current-time) and gmtime")))

(define max-reported 32)
(define max-candidates 6000)

(define (edit-distance a b limit)
  "Levenshtein distance of strings A and B, or #f when it exceeds LIMIT."
  (let ((la (string-length a)) (lb (string-length b)))
    (and (<= (abs (- la lb)) limit)
         (let loop ((i 1) (previous (list->vector (iota (+ lb 1)))))
           (if (> i la)
               (let ((d (vector-ref previous lb))) (and (<= d limit) d))
               (let ((row (make-vector (+ lb 1) i)))
                 (do ((j 1 (+ j 1))) ((> j lb))
                   (vector-set! row j
                     (min (+ 1 (vector-ref previous j))
                          (+ 1 (vector-ref row (- j 1)))
                          (+ (vector-ref previous (- j 1))
                             (if (char=? (string-ref a (- i 1)) (string-ref b (- j 1))) 0 1)))))
                 (loop (+ i 1) row)))))))

(define (visible-names module)
  "Up to max-candidates names bound in MODULE or the modules it uses."
  (let ((seen (make-hash-table)) (count 0))
    (let walk ((m module) (depth 0))
      (when (and (< depth 4) (< count max-candidates))
        (hash-for-each
          (lambda (name variable)
            (when (and (< count max-candidates) (variable-bound? variable) (not (hashq-ref seen name)))
              (hashq-set! seen name #t)
              (set! count (+ count 1))))
          (module-obarray m))
        (for-each (lambda (use) (walk use (+ depth 1))) (module-uses m))))
    (hash-map->list (lambda (name _) name) seen)))

(define (suggestions name candidates)
  (let* ((text (symbol->string name))
         (limit (max 1 (quotient (string-length text) 4)))
         (scored (filter-map (lambda (candidate)
                               (let ((d (edit-distance text (symbol->string candidate) limit)))
                                 (and d (cons d (symbol->string candidate)))))
                             candidates)))
    (map cdr (take-up-to (if (< (string-length text) 3) 0 3) (sort scored (lambda (a b) (or (< (car a) (car b))
                                                           (and (= (car a) (car b)) (string<? (cdr a) (cdr b))))))))))

(define (take-up-to n list) (if (> (length list) n) (take list n) list))

(define (describe-name name candidates isolated?)
  (let ((hint (and isolated? (assq name denied-hints))))
    (cond (hint (format #f "~a (~a)" name (cdr hint)))
          (else (let ((near (suggestions name candidates)))
                  (if (null? near)
                      (symbol->string name)
                      (format #f "~a (did you mean ~a?)" name (string-join near ", "))))))))

(define (scan-names forms module)
  "Free toplevel names referenced by FORMS and bound neither in MODULE nor by a toplevel define in FORMS, in source order."
  (let ((refs '()) (defined '()))
    (for-each
      (lambda (form)
        (let ((tree (save-module-excursion
                      (lambda ()
                        (set-current-module module)
                        (macroexpand form 'c '(compile))))))
          (tree-il-fold
            (lambda (x _) (when (toplevel-ref? x) (set! refs (cons (toplevel-ref-name x) refs))) #t)
            (lambda (x _) #t)
            #t tree)
          (tree-il-fold
            (lambda (x _) (when (toplevel-define? x) (set! defined (cons (toplevel-define-name x) defined))) #t)
            (lambda (x _) #t)
            #t tree)))
      forms)
    (filter (lambda (name)
              (and (not (memq name defined))
                   (let ((variable (module-variable module name)))
                     (not (and variable (variable-bound? variable))))))
            (delete-duplicates (reverse refs) eq?))))

(define (read-rest port)
  (let loop ((forms '()))
    (let ((form (catch #t (lambda () (read port)) (lambda _ the-eof))))
      (if (eof-object? form) (reverse forms) (loop (cons form forms))))))

(define the-eof (call-with-input-string "" read))

(define (unbound-name exception)
  (let ((args (exception-args exception)))
    (and (list? args) (= 4 (length args)) (pair? (caddr args)) (symbol? (car (caddr args)))
         (car (caddr args)))))

(define* (unbound-report exception forms port module #:key (isolated? #t))
  "Text for an unbound-variable EXCEPTION raised while evaluating the last of FORMS, or #f for any other exception.
The first line keeps the stock message; the second lists every unbound name the rest of the source
would hit, found by static expansion, with spelling suggestions."
  (let ((name (catch #t
                (lambda () (and (exception? exception) (eq? 'unbound-variable (exception-kind exception))
                                (unbound-name exception)))
                (lambda _ #f))))
    (and name
         (let* ((candidates (catch #t (lambda () (visible-names module)) (lambda _ '())))
                (names (catch #t
                         (lambda ()
                           (call-with-deadline 1
                             (lambda ()
                               (call-with-allocation-limit 8388608
                                 (lambda () (scan-names (append forms (read-rest port)) module))
                                 (lambda () '())))
                             (lambda () '())))
                         (lambda _ '())))
                (names (if (memq name names) names (cons name names)))
                (shown (take-up-to max-reported names))
                (more (- (length names) (length shown))))
           (format #f "Unbound variable: ~a\nUnbound in this form (~a): ~a~a"
                   name (length names)
                   (string-join (map (lambda (n) (describe-name n candidates isolated?)) shown) ", ")
                   (if (> more 0) (format #f " +~a more" more) ""))))))
