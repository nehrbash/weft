(define-module (weft views)
  #:use-module (hearth view-tree)
  #:use-module (hearth view-wire)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-9)
  #:export (view-live? view-define view-redraw view-press view-data))

;; The components of view zones, run where they were defined: in the isolated worker. They stay
;; here with their state and actions. Only drawn trees leave, and only pressed keys come back.

(define-record-type <shown> (make-shown module expression store expansion) shown?
  (module shown-module) (expression shown-expression) (store shown-store) (expansion shown-expansion))

(define shown (make-hash-table)) ; zone id -> the <shown> drawn last

(define (draw! id module expression store)
  (let ((view (eval expression module)))
    (unless (view? view) (error "Expected an expression that returns a view, such as (board DATA)" expression))
    (hash-set! shown id (make-shown module expression store (expand-view view #:store store)))))

(define (view-data id)
  "The zone data for what ID last drew."
  `(("root" . ,(tree->json (expansion-tree (shown-expansion (hash-ref shown id)))))))

(define (view-live? id) (shown? (hash-ref shown id)))
(define (shown-ref id)
  (or (hash-ref shown id) (error "No view with this name is defined here; call view-show! first" id)))

(define (view-define id definitions expression)
  "Draw EXPRESSION with the components in DEFINITIONS. State carries over from what ID showed
before; when anything fails, that stays as it was."
  (let* ((name (string->symbol id)) (parent (resolve-module '(weft-views)))
         (before (module-ref-submodule parent name))
         ;; Always a new module, so that nothing works only because of an earlier version of itself.
         (module (make-module)))
    (set-module-name! module (list 'weft-views name))
    (for-each (lambda (used) (module-use! module (resolve-interface used)))
              '((hearth pure) (hearth view) (hearth components)))
    (module-define-submodule! parent name module)
    (catch #t
      (lambda ()
        (for-each (lambda (form) (eval form module)) definitions)
        (draw! id module expression
               (match (hash-ref shown id) (#f (make-view-store)) (old (shown-store old)))))
      (lambda (key . args)
        (when before (module-define-submodule! parent name before))
        (apply throw key args)))))

(define (view-redraw id expression)
  "Draw EXPRESSION with the components ID already has."
  (let ((old (shown-ref id)))
    (draw! id (shown-module old) expression (shown-store old))))

(define (view-press id key)
  "Run the action at KEY of ID and draw it again. The result is the string the action is or
returns, or #f."
  (let* ((old (shown-ref id))
         (action (or (assoc-ref (expansion-actions (shown-expansion old)) key)
                     (error "Nothing to press there now" key)))
         (result (if (procedure? action) (action) action)))
    (view-redraw id (shown-expression old))
    (and (string? result) result)))
