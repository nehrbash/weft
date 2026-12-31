(define-module (weft stage)
  #:use-module (weft database)
  #:use-module (json)
  #:use-module (ice-9 match)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-11)
  #:use-module (gcrypt base64)
  #:use-module (gcrypt hash)
  #:use-module (gcrypt base16)
  #:use-module (rnrs bytevectors)
  #:export (make-actor actor? actor-id actor-kind actor-connection owner-actor agent-actor
            make-stage-store stage-store-dispatch! stage-store-snapshot
            stage-store-look stage-store-close! stage-store-mirror
            stage-protocol stage-kinds stage-clock stage-lease-seconds stage-owner-lease-seconds
            stage-database-init! apply-stage-op stage-snapshot->json
            stage-error-reply stage-store-refresh! stage-store-dispatch-expect! stage-store-session
            stage-store-artifact stage-store-look-data stage-change-statements stage-store-image))

(define stage-protocol "weft-stage/1")

(define stage-clock (make-parameter (lambda () (current-time))))
(define stage-lease-seconds (make-parameter 300))
(define stage-owner-lease-seconds (make-parameter 60))

(define owner-id "owner")

;; Only trusted host code constructs actors; the sandbox module never binds these.
;; An owner's connection scopes only its driver lease, not its authority.
(define-record-type <actor> (%make-actor id kind connection) actor?
  (id actor-id) (kind actor-kind) (connection actor-connection))
(define* (make-actor id kind #:optional connection) (%make-actor id kind connection))
(define cli-connection "cli")
(define* (owner-actor #:optional connection) (%make-actor owner-id 'owner (or connection cli-connection)))
(define (agent-actor id) (%make-actor id 'agent #f))
(define (owner? actor) (eq? 'owner (actor-kind actor)))

(define-record-type <stage>
  (make-stage generation revision zones layout routes locked driver epoch
              lease-expires participants decisions renders render-seq holder)
  stage?
  (generation stage-generation)
  (revision stage-revision)
  (zones stage-zones)
  (layout stage-layout)
  (routes stage-routes)
  (locked stage-locked)
  (driver stage-driver)
  (epoch stage-epoch)
  (lease-expires stage-lease-expires)
  (participants stage-participants)
  (decisions stage-decisions)
  (renders stage-renders)
  (render-seq stage-render-seq)
  ;; In memory only, so a restart revokes every owner lease.
  (holder stage-holder))

(define (stage-with stage . changes)
  (let loop ((rest changes)
             (fields (list (stage-generation stage) (stage-revision stage) (stage-zones stage)
                           (stage-layout stage) (stage-routes stage) (stage-locked stage)
                           (stage-driver stage) (stage-epoch stage) (stage-lease-expires stage)
                           (stage-participants stage) (stage-decisions stage) (stage-renders stage)
                           (stage-render-seq stage) (stage-holder stage))))
    (if (null? rest)
        (apply make-stage fields)
        (let ((index (list-index (lambda (k) (eq? k (car rest)))
                                 '(generation revision zones layout routes locked driver epoch
                                   lease-expires participants decisions renders render-seq holder))))
          (loop (cddr rest)
                (append (take fields index) (list (cadr rest)) (drop fields (+ index 1))))))))

(define (new-generation)
  (format #f "stage-~a-~a-~a" (getpid) (current-time)
          (number->string (random (expt 2 64) (random-state-from-platform)) 16)))

(define (fresh-stage)
  (make-stage (new-generation) 0 '() '() '() #t #f 0 #f
              (list (make-participant owner-id 'owner #f "owner" #f)) '() '() 0 #f))

(define (make-participant id kind session origin retired)
  `((id . ,id) (kind . ,kind) (session . ,session) (origin . ,origin) (retired . ,retired)))

(define (verified? p) (and (assq-ref p 'session) (not (assq-ref p 'retired))))

(define (fail code fmt . args)
  (throw 'stage-error code (apply format #f fmt args)))

(define (now) ((stage-clock)))

(define (key-ref alist key default)
  (cond ((assq key alist) => cdr)
        ((assoc (symbol->string key) alist) => cdr)
        (else default)))

(define (->name x what)
  (cond ((string? x) x) ((symbol? x) (symbol->string x))
        (else (fail 'invalid-data "~a must be a string or symbol" what))))

(define (reference x) (if (symbol? x) (symbol->string x) x))

(define (->items x what)
  (cond ((vector? x) (vector->list x)) ((list? x) x)
        (else (fail 'invalid-data "~a must be a list" what))))

(define (finite? x) (and (real? x) (not (nan? x)) (not (inf? x))))

(define (scalar x what)
  (cond ((string? x) (if (<= (string-length x) 4096) x (fail 'invalid-data "~a string exceeds 4096 characters" what)))
        ((boolean? x) x)
        ((symbol? x) (scalar (symbol->string x) what))
        ((and (real? x) (finite? x)) x)
        (else (fail 'invalid-data "~a must be a string, number or boolean" what))))

(define (identifier x what)
  (let ((name (->name x what)))
    (unless (and (<= 1 (string-length name) 128)
                 (string-every (lambda (c) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\- #\_ #\. #\: #\/)))) name))
      (fail 'invalid-data "~a must be 1..128 letters, digits or -_.:/" what))
    name))

(define (json-size value)
  (bytevector-length (string->utf8 (scm->json-string value))))

(define (check-size value what)
  (when (> (json-size value) 131072) (fail 'invalid-data "~a exceeds 128 KiB" what))
  value)

(define (normalize-text data)
  (unless (string? data) (fail 'invalid-data "text zone data must be a string"))
  (scalar data "text"))

(define (normalize-metric data)
  (if (or (string? data) (and (real? data) (finite? data)))
      (scalar data "metric")
      (fail 'invalid-data "metric zone data must be one number or string")))

(define (table-object? x)
  (and (pair? x) (every pair? x)
       (every (lambda (p)
                (let ((name (->name* (car p))))
                  (or (and (member name '("columns" "rows")) (vector? (cdr p)))
                      (and (equal? name "key") (or (string? (cdr p)) (symbol? (cdr p)))))))
              x)))

(define (->name* x) (cond ((string? x) x) ((symbol? x) (symbol->string x)) (else "")))

(define (normalize-table data)
  (let-values (((columns rows)
                (if (table-object? data)
                    (values (->items (key-ref data 'columns '()) "columns")
                            (->items (key-ref data 'rows '()) "rows"))
                    (let ((all (->items data "table")))
                      (if (null? all)
                          (values '() '())
                          (values (->items (car all) "table header") (cdr all)))))))
    (unless (<= 1 (length columns) 32) (fail 'invalid-data "table needs 1..32 columns"))
    (unless (<= (length rows) 1000) (fail 'invalid-data "table exceeds 1000 rows"))
    (let* ((columns (map (lambda (c) (->name c "column")) columns))
           (key (and (table-object? data) (key-ref data 'key #f)))
           (key (and key (->name key "table key"))))
      (when (and key (not (member key columns)))
        (fail 'invalid-data "table key ~a is not one of the columns" key))
      (check-size
        `(("columns" . ,(list->vector columns))
          ("rows" . ,(list->vector
                       (map (lambda (row)
                              (let ((cells (->items row "table row")))
                                (unless (= (length cells) (length columns))
                                  (fail 'invalid-data "table row has ~a cells; expected ~a" (length cells) (length columns)))
                                (list->vector (map (lambda (c) (scalar c "table cell")) cells))))
                            rows)))
          ,@(if key `(("key" . ,key)) '()))
        "table"))))

(define field-types '("text" "number" "integer" "choice" "boolean" "checkbox"))

(define (normalize-field field)
  (let* ((object? (and (pair? field) (pair? (car field))))
         (name (identifier (if object? (key-ref field 'name #f) (and (pair? field) (car field))) "form field name"))
         (label (->name (if object? (key-ref field 'label name) (if (> (length field) 1) (cadr field) name)) "form field label"))
         (type (->name (if object? (key-ref field 'type "text") (if (> (length field) 2) (caddr field) "text")) "form field type"))
         (options (if object? (key-ref field 'options '()) (if (> (length field) 3) (cdddr field) '())))
         (required (and object? (eq? #t (key-ref field 'required #f))))
         (placeholder (and object? (key-ref field 'placeholder #f))))
    (when (and placeholder (not (and (string? placeholder) (<= (string-length placeholder) 256))))
      (fail 'invalid-data "placeholder must be a string of at most 256 characters"))
    (unless (member type field-types) (fail 'invalid-data "form field type must be one of ~a" field-types))
    (let ((options (map (lambda (o) (->name o "form option")) (if (vector? options) (vector->list options) options))))
      (when (equal? type "choice")
        (unless (<= 1 (length options) 64) (fail 'invalid-data "choice field ~a needs 1..64 options" name)))
      (unless (or (equal? type "choice") (null? options))
        (fail 'invalid-data "only choice fields take options"))
      `(("name" . ,name) ("label" . ,(scalar label "label"))
        ("type" . ,(if (equal? type "checkbox") "boolean" type))
        ("options" . ,(list->vector options)) ("required" . ,required)
        ,@(if placeholder `(("placeholder" . ,placeholder)) '())))))

(define (form-object? data)
  (and (pair? data) (pair? (car data))
       (let ((fields (key-ref data 'fields #f)))
         (or (vector? fields) (and (pair? fields) (pair? (car fields)))))))

(define (normalize-form data)
  (let ((fields (map normalize-field (->items (if (form-object? data) (key-ref data 'fields '()) data) "form"))))
    (unless (<= 1 (length fields) 32) (fail 'invalid-data "form needs 1..32 fields"))
    (let ((names (map (lambda (f) (assoc-ref f "name")) fields)))
      (unless (= (length names) (length (delete-duplicates names)))
        (fail 'invalid-data "form field names must be unique")))
    (let ((submit (and (form-object? data) (key-ref data 'submit #f))))
      (when (and submit (not (and (string? submit) (<= 1 (string-length submit) 64))))
        (fail 'invalid-data "submit label must be 1..64 characters"))
      (check-size `(("fields" . ,(list->vector fields)) ,@(if submit `(("submit" . ,submit)) '())) "form"))))

(define (record-fields record spec what)
  (unless (and (pair? record) (every pair? record)) (fail 'invalid-data "~a must be an object" what))
  (for-each (lambda (entry)
              (unless (assoc (->name* (car entry)) spec)
                (fail 'invalid-data "~a has unknown field ~a" what (->name* (car entry)))))
            record)
  (filter-map
    (lambda (field)
      (match field
        ((name required? check)
         (let ((value (key-ref record (string->symbol name) 'absent)))
           (cond ((eq? value 'absent)
                  (and required? (fail 'invalid-data "~a needs ~a" what name)))
                 (else (cons name (check value (string-append what " " name)))))))))
    spec))

(define (text-limit limit)
  (lambda (value what)
    (unless (and (string? value) (<= (string-length value) limit))
      (fail 'invalid-data "~a must be a string of at most ~a characters" what limit))
    value))
(define (scalar-value value what) (scalar value what))
(define (number-value value what)
  (unless (and (real? value) (finite? value)) (fail 'invalid-data "~a must be a number" what))
  value)
(define (unit-value value what)
  (unless (and (real? value) (finite? value) (<= 0 value 1)) (fail 'invalid-data "~a must be a number from 0 to 1" what))
  value)

(define (assoc-or-key data key)
  (and (pair? data) (pair? (car data)) (or (assoc key data) (assq (string->symbol key) data))))

(define (records-normalizer key spec limit what)
  (lambda (data)
    (let* ((entry (assoc-or-key data key))
           (items (->items (if entry (cdr entry) data) what)))
      (unless (<= (length items) limit) (fail 'invalid-data "~a exceeds ~a entries" what limit))
      (check-size `((,key . ,(list->vector (map (lambda (r) (record-fields r spec what)) items)))) what))))

(define (lines-normalizer extra)
  (lambda (data)
    (let* ((entry (assoc-or-key data "lines"))
           (lines (cond (entry (cdr entry))
                        ((string? data) (string-split data #\newline))
                        (else data)))
           (items (->items lines "lines")))
      (unless (<= (length items) 1000) (fail 'invalid-data "at most 1000 lines"))
      (when entry
        (for-each (lambda (field)
                    (unless (member (->name* (car field)) (cons "lines" extra))
                      (fail 'invalid-data "unknown field ~a" (->name* (car field)))))
                  data))
      (let ((extras (if entry
                        (filter-map (lambda (e) (let ((v (key-ref data (string->symbol e) #f)))
                                                  (and v (cons e ((text-limit 64) v e))))) extra)
                        '())))
        (check-size `(("lines" . ,(list->vector (map (lambda (l) ((text-limit 4096) l "line")) items))) ,@extras) "lines")))))

(define job-states '("queued" "running" "done" "failed" "cancelled" "unknown"))
(define (normalize-job data)
  (unless (and (pair? data) (pair? (car data))) (fail 'invalid-data "job data must be an object"))
  (let ((fields (record-fields data `(("title" #t ,(text-limit 256)) ("state" #t ,(text-limit 32)) ("progress" #f ,unit-value)) "job")))
    (unless (member (assoc-ref fields "state") job-states)
      (fail 'invalid-data "job state must be one of ~a" job-states))
    fields))

;; Graph data is semantic: the viewer owns layout. Limits keep a snapshot and a drawing bounded.
(define graph-node-limit 64)
(define graph-edge-limit 128)
(define graph-parallel-limit 4)
(define graph-text-limit 64)

(define (graph-id value what)
  (let ((id (identifier value what)))
    (unless (<= (string-length id) graph-text-limit)
      (fail 'invalid-data "~a must be at most ~a characters" what graph-text-limit))
    id))

(define (graph-items value what limit)
  (let ((items (->items value what)))
    (unless (<= (length items) limit) (fail 'invalid-data "graph allows at most ~a ~a" limit what))
    items))

(define (graph-field fields key limit)
  (let ((entry (assoc key fields)))
    (if entry (graph-items (cdr entry) key limit) '())))

(define (normalize-graph data)
  (let* ((fields (if (null? data)
                     '()
                     (record-fields data `(("nodes" #f ,(lambda (v what) v)) ("edges" #f ,(lambda (v what) v))) "graph")))
         (nodes (map (lambda (n)
                       (let* ((f (record-fields n `(("id" #t ,graph-id) ("label" #f ,(text-limit graph-text-limit))) "graph node"))
                              (id (assoc-ref f "id")) (label (or (assoc-ref f "label") id)))
                         (when (string-null? label) (fail 'invalid-data "graph node ~a label must not be empty" id))
                         `(("id" . ,id) ("label" . ,label))))
                     (graph-field fields "nodes" graph-node-limit)))
         (ids (map (lambda (n) (assoc-ref n "id")) nodes))
         (edges (map (lambda (e)
                       (let ((f (record-fields e `(("from" #t ,graph-id) ("to" #t ,graph-id) ("label" #f ,(text-limit graph-text-limit))) "graph edge")))
                         (for-each (lambda (end)
                                     (unless (member (assoc-ref f end) ids)
                                       (fail 'invalid-data "graph edge ~a references unknown node ~a" end (assoc-ref f end))))
                                   '("from" "to"))
                         `(("from" . ,(assoc-ref f "from")) ("to" . ,(assoc-ref f "to")) ("label" . ,(or (assoc-ref f "label") "")))))
                     (graph-field fields "edges" graph-edge-limit))))
    (unless (= (length ids) (length (delete-duplicates ids)))
      (fail 'invalid-data "graph node ids must be unique"))
    (for-each (lambda (e)
                (let ((pair (cons (assoc-ref e "from") (assoc-ref e "to"))))
                  (when (> (count (lambda (x) (and (equal? (assoc-ref x "from") (car pair)) (equal? (assoc-ref x "to") (cdr pair)))) edges)
                           graph-parallel-limit)
                    (fail 'invalid-data "graph allows at most ~a edges from ~a to ~a" graph-parallel-limit (car pair) (cdr pair)))))
              edges)
    (check-size `(("nodes" . ,(list->vector nodes)) ("edges" . ,(list->vector edges))) "graph")))

(define (graph-node zone id)
  (find (lambda (n) (equal? id (assoc-ref n "id"))) (vector->list (assoc-ref (assq-ref zone 'data) "nodes"))))

(define (graph-degree zone id end)
  (count (lambda (e) (equal? id (assoc-ref e end))) (vector->list (assoc-ref (assq-ref zone 'data) "edges"))))

(define (graph-node-record zone id)
  (let ((node (graph-node zone id)))
    `(("id" . ,id) ("label" . ,(assoc-ref node "label"))
      ("in_degree" . ,(graph-degree zone id "to")) ("out_degree" . ,(graph-degree zone id "from")))))

(define (normalize-controls data)
  (let* ((normalized ((records-normalizer "buttons" `(("id" #t ,(lambda (v w) (identifier v w))) ("label" #f ,(text-limit 64))) 8 "controls") data))
         (ids (map (lambda (b) (assoc-ref b "id")) (vector->list (assoc-ref normalized "buttons")))))
    (unless (= (length ids) (length (delete-duplicates ids))) (fail 'invalid-data "control button IDs must be unique"))
    normalized))

(define pairs-spec `(("key" #t ,(text-limit 128)) ("value" #t ,scalar-value)))

(define-record-type <kind>
  (make-kind name status description schema ports normalize)
  kind? (name kind-name) (status kind-status) (description kind-description)
  (schema kind-schema) (ports kind-ports) (normalize kind-normalize))

(define png-magic (u8-list->bytevector '(137 80 78 71 13 10 26 10)))
(define ihdr-type (string->utf8 "IHDR"))

(define (png-dimensions bytes)
  "The IHDR width and height of PNG BYTES as a pair, or #f without a PNG signature and IHDR chunk."
  (and (>= (bytevector-length bytes) 24)
       (equal? png-magic (let ((m (make-bytevector 8))) (bytevector-copy! bytes 0 m 0 8) m))
       (equal? ihdr-type (let ((m (make-bytevector 4))) (bytevector-copy! bytes 12 m 0 4) m))
       (cons (bytevector-u32-ref bytes 16 (endianness big)) (bytevector-u32-ref bytes 20 (endianness big)))))

(define image-png-limit 94208)
(define image-alt-limit 512)
(define image-side-limit 1024)
(define image-pixel-budget 8388608)

(define (strict-base64 text what)
  "Decoded bytes of TEXT, which must be canonical padded standard base64."
  (let ((n (string-length text)))
    (unless (and (positive? n) (zero? (modulo n 4))
                 (string-every (lambda (c) (or (char<=? #\A c #\Z) (char<=? #\a c #\z) (char<=? #\0 c #\9)
                                               (memv c '(#\+ #\/))))
                               (string-trim-right text #\=))
                 (<= (- n (string-length (string-trim-right text #\=))) 2))
      (fail 'invalid-data "~a must be padded standard base64" what))
    (let ((bytes (base64-decode text)))
      (unless (equal? text (base64-encode bytes))
        (fail 'invalid-data "~a must be canonical base64" what))
      bytes)))

(define (normalize-image data)
  (let* ((fields (record-fields data `(("png" #t ,(text-limit (* 4 (quotient (+ image-png-limit 2) 3))))
                                       ("alt" #t ,(text-limit image-alt-limit)))
                                "image"))
         (png (assoc-ref fields "png")) (alt (assoc-ref fields "alt")))
    (when (string-null? alt) (fail 'invalid-data "image alt must be 1..~a characters" image-alt-limit))
    (let* ((bytes (strict-base64 png "image png"))
           (size (bytevector-length bytes))
           (dimensions (png-dimensions bytes)))
      (unless (<= size image-png-limit) (fail 'invalid-data "image png exceeds ~a bytes" image-png-limit))
      (unless (and dimensions (= 13 (bytevector-u32-ref bytes 8 (endianness big))))
        (fail 'invalid-data "image png has no PNG signature and IHDR header"))
      (unless (and (<= 1 (car dimensions) image-side-limit) (<= 1 (cdr dimensions) image-side-limit))
        (fail 'invalid-data "image dimensions must be 1..~a pixels on each side" image-side-limit))
      (check-size `(("png" . ,png) ("alt" . ,alt) ("width" . ,(car dimensions)) ("height" . ,(cdr dimensions))
                    ("bytes" . ,size) ("sha256" . ,(bytevector->base16-string (sha256 bytes))))
                  "image"))))

(define document-limit 65536)
(define view-node-limit 600)

(define (view-node-ref root key)
  (let find ((node root))
    (if (equal? key (assoc-ref node "key"))
        node
        (any find (vector->list (or (assoc-ref node "children") #()))))))

(define (view-pressable? zone key)
  (let ((node (view-node-ref (assoc-ref (assq-ref zone 'data) "root") key)))
    (and node (eq? #t (assoc-ref (assoc-ref node "options") "press")))))

(define (normalize-view data)
  "DATA with only the known fields of each node. The viewer checks what the options mean."
  (define count 0)
  (define (option-value value)
    (if (vector? value)
        (if (memv (vector-length value) '(2 4)) ; a tint or a place, else four edges or channels
            (list->vector (map (lambda (v) (scalar v "view option")) (vector->list value)))
            (fail 'invalid-data "a view option vector has 2 or 4 items"))
        (scalar value "view option")))
  (define (node value depth)
    (set! count (+ count 1))
    (when (> count view-node-limit) (fail 'invalid-data "a view has at most ~a nodes" view-node-limit))
    (when (> depth 48) (fail 'invalid-data "a view is at most 48 levels deep"))
    (unless (and (list? value) (every pair? value)) (fail 'invalid-data "a view node must be an object"))
    (let ((type (key-ref value 'type #f)) (key (key-ref value 'key #f)) (options (key-ref value 'options '())))
      (unless (member type '("row" "column" "scroll" "overlay" "box" "text" "icon" "part")) (fail 'invalid-data "unknown view node type ~s" type))
      (unless (and (string? key) (<= 1 (string-length key) 4096)) (fail 'invalid-data "a view node needs a key"))
      (unless (and (list? options) (every pair? options) (<= (length options) 32)) (fail 'invalid-data "view options must be an object"))
      `(("type" . ,type) ("key" . ,key)
        ("options" . ,(map (lambda (o) (cons (->name (car o) "view option") (option-value (cdr o)))) options))
        ,(if (member type '("text" "icon" "part"))
             (let ((text (key-ref value 'text #f)))
               (unless (string? text) (fail 'invalid-data "a ~a node needs its text" type))
               (cons "text" (scalar text "view text")))
             (cons "children" (list->vector (map (lambda (child) (node child (+ depth 1)))
                                                 (->items (key-ref value 'children #()) "view children"))))))))
  (unless (and (list? data) (every pair? data)) (fail 'invalid-data "a view must be {root: node}"))
  (check-size `(("root" . ,(node (key-ref data 'root #f) 0))) "view"))

(define document-budget 262144)

(define (document-size source) (bytevector-length (string->utf8 source)))

(define (normalize-document data)
  (record-fields data
                 `(("format" #t ,(lambda (value what)
                                   (let ((name (if (symbol? value) (symbol->string value) value)))
                                     (unless (member name '("markdown" "org"))
                                       (fail 'invalid-data "~a must be markdown or org" what))
                                     name)))
                   ("source" #t ,(lambda (value what)
                                   (unless (and (string? value) (<= (document-size value) document-limit))
                                     (fail 'invalid-data "~a must be a string of at most ~a bytes" what document-limit))
                                   value)))
                 "document"))

(define (document-bytes zones)
  (fold (lambda (z total)
          (if (equal? "document" (assq-ref z 'kind))
              (+ total (document-size (assoc-ref (assq-ref z 'data) "source")))
              total))
        0 zones))

(define (image-pixel-bytes zones)
  (fold (lambda (z total)
          (if (equal? "image" (assq-ref z 'kind))
              (let ((data (assq-ref z 'data))) (+ total (* 4 (assoc-ref data "width") (assoc-ref data "height"))))
              total))
        0 zones))

(define (public-data zone)
  "Zone data as published to viewers; image bytes are fetched separately by hash."
  (let ((data (assq-ref zone 'data)))
    (if (equal? "image" (assq-ref zone 'kind))
        (filter (lambda (entry) (not (equal? "png" (car entry)))) data)
        data)))

(define (supported name description schema ports normalize)
  (make-kind name 'supported description schema ports normalize))

(define unsupported-media
  '(map audio video pdf terminal canvas shader patcher page))

(define kinds
  (append
    (list
      (supported 'text "Plain text. A value arriving on port value replaces the displayed text."
                 "string" '(("value" "in" "string")) normalize-text)
      (supported 'document "A formatted page of Markdown or Org: headings, lists, checkboxes, tables, quotes, code and links. It scrolls inside its zone, and web and mail links open for the owner. Prefer it to text for reports and documentation."
                 "{format: markdown|org, source: string of at most 65536 bytes}; all documents on the stage share 262144 bytes"
                 '() normalize-document)
      (supported 'metric "One number or string. A value arriving on port value replaces it."
                 "number | string" '(("value" "in" "number")) normalize-metric)
      (supported 'view "An interactive panel made of components; show one with view-show!, which keeps its state and runs its actions. Pressing a node emits its key on press; the string an action is or returns is emitted on action."
                 "{root: {type: row|column|scroll|box|text, key, options, children|text}} as view-show! publishes it; at most 600 nodes"
                 '(("press" "out" "string") ("action" "out" "string")) normalize-view)
      (supported 'stats "Up to 16 labelled values."
                 "{items: [{label, value, unit?}]}" '()
                 (records-normalizer "items" `(("label" #t ,(text-limit 128)) ("value" #t ,scalar-value) ("unit" #f ,(text-limit 32))) 16 "stats"))
      (supported 'table "Rows under a header. Selecting a row emits its index on selection and, when column names are unique, the row as a record on row. Republishing keeps the selection on the row with the same key, else clears it; the key is the optional key column, defaulting to a first column whose values are unique."
                 "list of rows; first row is the header; cells are strings, numbers or booleans; or {columns: [name], rows: [[cell]], key?: column} with vectors"
                 '(("selection" "out" "integer") ("row" "out" "record") ("rows" "in" "table")) normalize-table)
      (supported 'form "Typed input fields. Submitting emits a record keyed by field name on submit."
                 "list of fields: (name label type . options) or ((name . N) (label . L) (type . T) (options . O) (required . #t) (placeholder . P)); type is text|number|integer|choice|boolean; or {fields, submit?}"
                 '(("submit" "out" "record") ("values" "in" "record")) normalize-form)
      (supported 'controls "Up to 8 buttons. Pressing one emits its id on press."
                 "{buttons: [{id, label?}]}" '(("press" "out" "string")) normalize-controls)
      (supported 'log "Append-style text lines, newest last; at most 1000 lines."
                 "{lines: [string]} | [string] | string" '() (lines-normalizer '()))
      (supported 'code "Source lines without highlighting; at most 1000 lines."
                 "{lines: [string], language?}" '() (lines-normalizer '("language")))
      (supported 'diff "Unified diff lines; + and - lines are coloured."
                 "{lines: [string]}" '() (lines-normalizer '()))
      (supported 'transcript "Speaker-attributed entries, newest last; at most 500."
                 "{entries: [{speaker, text}]}" '()
                 (records-normalizer "entries" `(("speaker" #t ,(text-limit 64)) ("text" #t ,(text-limit 4096))) 500 "transcript"))
      (supported 'timeline "Timestamped labelled events; at most 500."
                 "{events: [{time, label}]}" '()
                 (records-normalizer "events" `(("time" #t ,scalar-value) ("label" #t ,(text-limit 512))) 500 "timeline"))
      (supported 'job "One job's title, state and progress."
                 "{title, state: queued|running|done|failed|cancelled|unknown, progress?: 0..1}" '() normalize-job)
      (supported 'chart "Bars of up to 64 labelled numbers; the renderer paginates them."
                 "{series: [{label, value: number}]}" '()
                 (records-normalizer "series" `(("label" #t ,(text-limit 128)) ("value" #t ,number-value)) 64 "chart"))
      (supported 'graph "A directed graph; the viewer lays it out. Selecting a node emits its id on selection and the node as a record on node."
                 "{nodes: [{id, label?}], edges: [{from, to, label?}]}; at most 64 nodes and 128 edges; id is 1..64 characters of letters, digits and -_.:/ and unique; label is 1..64 characters (default the id) on a node and 0..64 on an edge (default empty); edge ends must be node ids; at most 4 edges per ordered pair, self-loops included; no other keys"
                 '(("selection" "out" "string") ("node" "out" "record")) normalize-graph)
      (supported 'inspector "Key/value pairs for inspecting an object; at most 200. A record arriving on port value replaces the shown entries."
                 "{entries: [{key, value}]}" '(("value" "in" "record")) (records-normalizer "entries" pairs-spec 200 "inspector"))
      (supported 'wiring "Key/value pairs describing connections; at most 200."
                 "{entries: [{key, value}]}" '() (records-normalizer "entries" pairs-spec 200 "wiring"))
      (supported 'image "One PNG with required alt text. Snapshots carry its hash, size and alt; viewers fetch the bytes by hash."
                 "{png: padded base64 of at most 94208 PNG bytes, each side 1..1024 pixels, alt: 1..512 characters}; all images on the stage share 8 MiB of RGBA pixels"
                 '() normalize-image))
    (map (lambda (name)
           (make-kind name 'unsupported
                      "No renderer primitive exists yet; publishing is refused rather than faked."
                      #f '() #f))
         unsupported-media)))

(define (kind-ref name)
  (or (find (lambda (k) (eq? name (kind-name k))) kinds)
      (fail 'unsupported-kind "unknown zone kind ~a; see (stage-kinds)" name)))

(define (supported-kind name)
  (let ((kind (kind-ref name)))
    (unless (eq? 'supported (kind-status kind))
      (fail 'unsupported-kind "zone kind ~a is registered but unsupported: no renderer primitive" name))
    kind))

(define (port-vector ports)
  (list->vector (map (lambda (p) `(("name" . ,(car p)) ("direction" . ,(cadr p)) ("type" . ,(caddr p)))) ports)))

(define (zone-port-vector zone)
  "Ports of ZONE with the record fields and availability its current content gives them."
  (list->vector
    (map (lambda (p)
           (let ((fields (and (equal? "record" (caddr p)) (port-fields zone (car p))))
                 (problem (port-unavailable zone (car p) (cadr p))))
             `(("name" . ,(car p)) ("direction" . ,(cadr p)) ("type" . ,(caddr p))
               ("fields" . ,(if fields
                                (list->vector (map (lambda (f) `(("name" . ,(car f)) ("type" . ,(cadr f)) ("required" . ,(caddr f)))) fields))
                                'null))
               ("available" . ,(not problem)) ("reason" . ,(or-null problem)))))
         (kind-ports (kind-of-zone zone)))))

(define (stage-kinds)
  "Registry of zone kinds with status, schema and ports as JSON-ready data."
  (list->vector
    (map (lambda (k)
           `(("kind" . ,(symbol->string (kind-name k))) ("status" . ,(symbol->string (kind-status k)))
             ("description" . ,(kind-description k))
             ("schema" . ,(or (kind-schema k) 'null))
             ("ports" . ,(port-vector (kind-ports k)))))
         kinds)))

(define (kind-of-zone zone) (kind-ref (string->symbol (assq-ref zone 'kind))))

(define (zone-port zone name direction)
  (find (lambda (p) (and (equal? name (car p)) (equal? direction (cadr p))))
        (kind-ports (kind-of-zone zone))))

(define (type-compatible? from to)
  (or (equal? from to) (and (equal? from "integer") (equal? to "number"))))

(define (coerce-flat-record port value)
  (unless (and (list? value) (every pair? value) (<= (length value) 200))
    (fail 'invalid-port "port ~a expects a record of at most 200 entries" port))
  (let ((record (map (lambda (p) (cons (->name (car p) "record key") (scalar (cdr p) "record value"))) value)))
    (let ((keys (map car record)))
      (unless (= (length keys) (length (delete-duplicates keys)))
        (fail 'invalid-port "port ~a record has duplicate keys" port)))
    record))

(define (zone-kind zone) (string->symbol (assq-ref zone 'kind)))

(define (table-columns zone)
  (vector->list (assoc-ref (assq-ref zone 'data) "columns")))

(define (unique-columns? zone)
  (let ((columns (table-columns zone)))
    (= (length columns) (length (delete-duplicates columns)))))

(define (table-key data)
  "(NAME . COLUMN-INDEX) of the row key of normalized table DATA, or #f when no column identifies rows uniquely."
  (let* ((columns (vector->list (assoc-ref data "columns")))
         (rows (vector->list (assoc-ref data "rows")))
         (name (or (assoc-ref data "key") (car columns)))
         (index (list-index (lambda (c) (equal? c name)) columns)))
    (and index
         (= (length columns) (length (delete-duplicates columns)))
         (let ((cells (map (lambda (row) (vector-ref row index)) rows)))
           (= (length cells) (length (delete-duplicates cells))))
         (cons name index))))

(define (preserved-selection old data)
  "Index in table DATA of the row OLD had selected, matched by key, or #f."
  (let ((selected (assoc-ref (assq-ref old 'outputs) "selection"))
        (old-data (assq-ref old 'data)))
    (and (exact-integer? selected)
         (< -1 selected (vector-length (assoc-ref old-data "rows")))
         (let ((before (table-key old-data)) (after (table-key data)))
           (and before after (equal? (car before) (car after))
                (let ((value (vector-ref (vector-ref (assoc-ref old-data "rows") selected) (cdr before))))
                  (list-index (lambda (row) (equal? value (vector-ref row (cdr after))))
                              (vector->list (assoc-ref data "rows")))))))))

(define (port-fields zone name)
  "Declared record schema of port NAME as ((name type required options) ...), or #f when the record is open."
  (case (zone-kind zone)
    ((form)
     (and (member name '("submit" "values"))
          (map (lambda (f)
                 (list (assoc-ref f "name") (assoc-ref f "type") (and (assoc-ref f "required") #t)
                       (vector->list (assoc-ref f "options"))))
               (vector->list (assoc-ref (assq-ref zone 'data) "fields")))))
    ((table)
     (and (equal? name "row") (map (lambda (c) (list c "any" #t '())) (table-columns zone))))
    ((graph)
     (and (equal? name "node")
          '(("id" "text" #t ()) ("label" "text" #t ()) ("in_degree" "integer" #t ()) ("out_degree" "integer" #t ()))))
    (else #f)))

(define (port-unavailable zone name direction)
  "Why port NAME cannot currently carry a value, or #f."
  (and (eq? 'table (zone-kind zone)) (equal? name "row") (equal? direction "out")
       (not (unique-columns? zone))
       "table column names are not unique"))

(define (field-compatible? from to)
  (let ((a (cadr from)) (b (cadr to)))
    (cond ((or (equal? a "any") (equal? b "any")) #t)
          ((and (equal? a "choice") (equal? b "choice")) (lset<= equal? (cadddr from) (cadddr to)))
          ((and (equal? a "choice") (equal? b "text")) #t)
          (else (type-compatible? a b)))))

(define (schema-problem source target)
  "Why records described by SOURCE fields cannot feed TARGET fields, or #f. #f fields are open."
  (and source target
       (or (any (lambda (s)
                  (let ((t (assoc (car s) target)))
                    (cond ((not t) (format #f "field ~a is not accepted by the target" (car s)))
                          ((not (field-compatible? s t))
                           (format #f "field ~a: ~a cannot feed ~a" (car s) (cadr s) (cadr t)))
                          (else #f))))
                source)
           (any (lambda (t)
                  (let ((s (assoc (car t) source)))
                    (and (caddr t) (not (and s (caddr s)))
                         (format #f "required field ~a is not always supplied by the source" (car t)))))
                target))))

(define (route-problem stage route)
  "Why ROUTE cannot deliver given the current zone content, or #f."
  (let* ((from (assq-ref route 'from)) (to (assq-ref route 'to))
         (source (zone-ref stage (car from))) (target (zone-ref stage (car to))))
    (or (let ((out (zone-port source (cadr from) "out")) (in (zone-port target (cadr to) "in")))
          (cond ((not out) (format #f "zone ~a has no output port ~a" (car from) (cadr from)))
                ((not in) (format #f "zone ~a has no input port ~a" (car to) (cadr to)))
                ((not (type-compatible? (caddr out) (caddr in)))
                 (format #f "port ~a (~a) cannot feed port ~a (~a)" (cadr from) (caddr out) (cadr to) (caddr in)))
                (else #f)))
        (port-unavailable source (cadr from) "out")
        (schema-problem (port-fields source (cadr from)) (port-fields target (cadr to))))))

(define (route-state route) (or (assq-ref route 'state) 'active))
(define (route-active? route) (eq? 'active (route-state route)))
(define (zone-providers zone) (or (assq-ref zone 'providers) '()))

(define (coerce-record zone value)
  (let* ((fields (vector->list (assoc-ref (assq-ref zone 'data) "fields")))
         (pairs (cond ((and (list? value) (every pair? value)) value)
                      (else (fail 'invalid-port "form submit must be a record of field values")))))
    (let ((record
            (map (lambda (p)
                   (let* ((name (->name (car p) "field name"))
                          (field (or (find (lambda (f) (equal? name (assoc-ref f "name"))) fields)
                                     (fail 'invalid-port "form has no field ~a" name)))
                          (v (cdr p)) (type (assoc-ref field "type")))
                     (unless (cond ((equal? type "text") (string? v))
                                   ((equal? type "number") (and (real? v) (finite? v)))
                                   ((equal? type "integer") (exact-integer? v))
                                   ((equal? type "boolean") (boolean? v))
                                   ((equal? type "choice") (and (string? v) (member v (vector->list (assoc-ref field "options")))))
                                   (else #f))
                       (fail 'invalid-port "field ~a expects ~a" name type))
                     (cons name (scalar v name))))
                 pairs)))
      (for-each (lambda (f)
                  (when (and (assoc-ref f "required") (not (assoc (assoc-ref f "name") record)))
                    (fail 'invalid-port "field ~a is required" (assoc-ref f "name"))))
                fields)
      record)))

(define (coerce-port zone port type value)
  (cond ((and (equal? type "string") (eq? 'controls (string->symbol (assq-ref zone 'kind))) (equal? port "press"))
         (unless (and (string? value)
                      (find (lambda (b) (equal? value (assoc-ref b "id"))) (vector->list (assoc-ref (assq-ref zone 'data) "buttons"))))
           (fail 'invalid-port "controls zone has no button ~s" value))
         value)
        ((and (eq? 'view (zone-kind zone)) (equal? port "press"))
         (unless (and (string? value) (view-pressable? zone value))
           (fail 'invalid-port "view zone has nothing to press at ~s" value))
         value)
        ((and (equal? type "string") (eq? 'graph (zone-kind zone)) (equal? port "selection"))
         (unless (string? value) (fail 'invalid-port "graph selection must be a node id string"))
         (unless (graph-node zone value) (fail 'invalid-port "graph has no node ~s" value))
         value)
        ((equal? type "string") (if (string? value) (scalar value port) (fail 'invalid-port "port ~a expects a string" port)))
        ((equal? type "number") (if (and (real? value) (finite? value)) value (fail 'invalid-port "port ~a expects a number" port)))
        ((equal? type "integer")
         (unless (exact-integer? value) (fail 'invalid-port "port ~a expects an integer" port))
         (when (and (eq? 'table (string->symbol (assq-ref zone 'kind))) (equal? port "selection"))
           (unless (< -1 value (vector-length (assoc-ref (assq-ref zone 'data) "rows")))
             (fail 'invalid-port "selection ~a is outside the table's ~a rows" value
                   (vector-length (assoc-ref (assq-ref zone 'data) "rows")))))
         value)
        ((equal? type "record")
         (case (string->symbol (assq-ref zone 'kind))
           ((form) (coerce-record zone value))
           ((inspector) (coerce-flat-record port value))
           (else (fail 'invalid-port "port ~a record has no schema" port))))
        ((equal? type "table") (normalize-table value))
        (else (fail 'invalid-port "unsupported port type ~a" type))))

(define (expire stage)
  (if (and (stage-driver stage) (stage-lease-expires stage) (>= (now) (stage-lease-expires stage)))
      (stage-with stage 'driver #f 'holder #f 'epoch (+ 1 (stage-epoch stage)) 'lease-expires #f
                        'revision (+ 1 (stage-revision stage)))
      stage))

(define (participant-ref stage id)
  (find (lambda (p) (equal? id (assq-ref p 'id))) (stage-participants stage)))

(define (ensure-participant stage actor)
  (cond ((participant-ref stage (actor-id actor)) stage)
        ((owner? actor) stage)
        (else
         (when (>= (length (stage-participants stage)) 128)
           (fail 'limit "participant limit reached"))
         (stage-with stage 'participants
           (append (stage-participants stage)
                   (list (make-participant (identifier (actor-id actor) "participant id") 'agent #f "unverified" #f)))))))

(define (owner-holder stage)
  (and (equal? owner-id (stage-driver stage)) (stage-holder stage)))

(define (drive stage actor epoch)
  "STAGE with ACTOR driving one layout or route change; the epoch is checked before any lease change."
  (if (owner? actor)
      (let ((holder (owner-holder stage)) (expires (+ (now) (stage-owner-lease-seconds))))
        (cond ((and holder (not (equal? holder (actor-connection actor))))
               (fail 'driver-held "another owner console drives the stage; take control"))
              ((not (equal? epoch (stage-epoch stage)))
               (fail 'stale-epoch "lease epoch ~a is stale; current epoch is ~a" epoch (stage-epoch stage)))
              (holder (stage-with stage 'lease-expires expires))
              (else (stage-with stage 'driver owner-id 'holder (actor-connection actor)
                                'epoch (+ 1 epoch) 'lease-expires expires))))
      (begin (require-control stage actor epoch) stage)))

(define (require-owner actor what)
  (unless (owner? actor) (fail 'forbidden "~a requires the owner channel" what)))

(define (require-control stage actor epoch)
  (cond ((owner? actor) #t)
        ((stage-locked stage) (fail 'locked "stage control is locked by the owner"))
        ((not (equal? (stage-driver stage) (actor-id actor)))
         (fail 'not-driver "~a does not hold the driver lease (driver: ~a)" (actor-id actor) (or (stage-driver stage) "none")))
        ((not (equal? epoch (stage-epoch stage)))
         (fail 'stale-epoch "lease epoch ~a is stale; current epoch is ~a" epoch (stage-epoch stage)))
        (else #t)))

(define (bump stage . changes)
  (apply stage-with stage 'revision (+ 1 (stage-revision stage)) changes))

(define (zone-ref stage id)
  (find (lambda (z) (equal? id (assq-ref z 'id))) (stage-zones stage)))

(define (require-zone stage id)
  (or (zone-ref stage id) (fail 'unknown-zone "no zone named ~a" id)))

(define (replace-zone stage zone)
  (map (lambda (z) (if (equal? (assq-ref z 'id) (assq-ref zone 'id)) zone z)) (stage-zones stage)))

(define (set-field alist key value) (acons key value (alist-delete key alist)))

(define (can-write-zone? actor zone)
  (or (owner? actor) (equal? (assq-ref zone 'participant) (actor-id actor))
      (eq? 'shared (assq-ref zone 'access))))

;; In-memory form of stage_inputs: per zone, `inputs` (port . value) and `providers` (port . route id).
(define (clear-inputs stage gone?)
  "STAGE without the inputs whose (zone port route) satisfy GONE?; each affected zone gets a new revision."
  (stage-with stage 'zones
    (map (lambda (z)
           (let ((dropped (filter (lambda (p) (gone? (assq-ref z 'id) (car p) (cdr p))) (zone-providers z))))
             (if (null? dropped)
                 z
                 (let ((ports (map car dropped)))
                   (set-field
                     (set-field (set-field z 'inputs (remove (lambda (p) (member (car p) ports)) (assq-ref z 'inputs)))
                                'providers (remove (lambda (p) (member (car p) ports)) (zone-providers z)))
                     'revision (+ 1 (assq-ref z 'revision)))))))
         (stage-zones stage))))

(define (clear-route-inputs stage route-ids)
  (if (null? route-ids)
      stage
      (clear-inputs stage (lambda (zone port route) (member route route-ids)))))

(define (route-with-problem route problem)
  (let ((state (if problem 'inactive 'active)))
    (if (and (eq? state (route-state route)) (equal? problem (assq-ref route 'reason)))
        route
        (set-field (set-field route 'state state) 'reason problem))))

(define (revalidate stage zone-id)
  "STAGE with every route touching ZONE-ID marked active or inactive for the current content.
Invalidating a route deletes the inputs it provided and keeps the route."
  (let* ((touches? (lambda (r) (or (equal? zone-id (car (assq-ref r 'from))) (equal? zone-id (car (assq-ref r 'to))))))
         (routes (map (lambda (r)
                        (if (touches? r)
                            (route-with-problem r (route-problem stage r))
                            r))
                      (stage-routes stage)))
         (newly-inactive (filter-map (lambda (before after)
                                       (and (route-active? before) (not (route-active? after)) (assq-ref after 'id)))
                                     (stage-routes stage) routes)))
    (clear-route-inputs (stage-with stage 'routes routes) newly-inactive)))

(define (revalidate-all stage)
  "STAGE with every route rechecked against the current content; unchanged stages come back as-is."
  (let* ((routes (map (lambda (r) (route-with-problem r (route-problem stage r))) (stage-routes stage)))
         (invalid (filter-map (lambda (r) (and (not (route-active? r)) (assq-ref r 'id))) routes))
         (next (clear-route-inputs (stage-with stage 'routes routes) invalid)))
    (if (and (equal? (stage-routes next) (stage-routes stage)) (equal? (stage-zones next) (stage-zones stage)))
        stage
        (bump next))))

(define (op-publish stage actor id kind data access)
  (let* ((id (identifier id "zone id"))
         (kind-name (if (symbol? kind) kind (string->symbol (->name kind "kind"))))
         (k (supported-kind kind-name))
         (data ((kind-normalize k) data))
         (access (or access 'creator))
         (old (zone-ref stage id)))
    (unless (memq access '(creator shared)) (fail 'invalid-data "access must be creator or shared"))
    (when (and old (not (can-write-zone? actor old)))
      (fail 'forbidden "zone ~a belongs to ~a and is not shared" id (or (assq-ref old 'participant) "nobody")))
    (when (and (not old) (>= (length (stage-zones stage)) 64)) (fail 'limit "zone limit reached"))
    (commit-publish stage actor old id kind-name data access)))

(define (publish-zone stage actor old id kind-name data access keep)
  "STAGE with zone ID set to DATA. KEEP is the table row index to stay selected, or #f to clear a reshaped zone's selection."
  (let* ((same-kind? (and old (equal? (assq-ref old 'kind) (symbol->string kind-name))))
         (reshaped? (and same-kind? (memq kind-name '(table graph)) (not (equal? data (assq-ref old 'data)))))
         (cleared (if (and reshaped? (not keep)) (list "selection" (if (eq? 'graph kind-name) "node" "row")) '()))
         (derived (if keep '("selection" "row") '()))
         (zone `((id . ,id) (kind . ,(symbol->string kind-name)) (data . ,data)
                 (revision . ,(+ 1 (if old (assq-ref old 'revision) 0)))
                 (participant . ,(if old (assq-ref old 'participant) (actor-id actor)))
                 (access . ,(if old (if (owner? actor) access (assq-ref old 'access)) access))
                 (inputs . ()) (providers . ())
                 (outputs . ,(if same-kind?
                                 (remove (lambda (p) (or (member (car p) cleared) (member (car p) derived)))
                                         (assq-ref old 'outputs))
                                 '()))))
         (zone (if keep
                   (derive-outputs (set-field zone 'outputs (set-field (assq-ref zone 'outputs) "selection" keep))
                                   "selection")
                   zone))
         (zones (if old (replace-zone stage zone) (append (stage-zones stage) (list zone))))
         (pixels (and (eq? kind-name 'image) (image-pixel-bytes zones)))
         (documents (and (eq? kind-name 'document) (document-bytes zones)))
         (stale (filter-map (lambda (r)
                              (and (equal? id (car (assq-ref r 'from)))
                                   (or (not same-kind?) (member (cadr (assq-ref r 'from)) cleared))
                                   (assq-ref r 'id)))
                            (stage-routes stage))))
    (when (and pixels (> pixels image-pixel-budget))
      (fail 'limit "images would need ~a RGBA bytes; the stage allows ~a" pixels image-pixel-budget))
    (when (and documents (> documents document-budget))
      (fail 'limit "documents would need ~a bytes; the stage allows ~a" documents document-budget))
    (values (bump (revalidate
                    (clear-route-inputs (stage-with stage 'zones zones) stale)
                    id)
                  'renders (remove (lambda (r) (equal? id (assq-ref r 'zone))) (stage-renders stage)))
            zone)))

(define (commit-publish stage actor old id kind-name data access)
  "Publish DATA as zone ID; a table's selection follows its row key, re-delivering the row to routed inputs.
A re-delivery a route rejects falls back to clearing the selection, so a publish never fails downstream."
  (define (finish next zone) (values next (assq-ref zone 'revision)))
  (let ((keep (and old (eq? 'table kind-name) (equal? (assq-ref old 'kind) "table")
                   (not (equal? data (assq-ref old 'data)))
                   (preserved-selection old data))))
    (define (cleared)
      (call-with-values (lambda () (publish-zone stage actor old id kind-name data access #f)) finish))
    (if keep
        (catch 'stage-error
          (lambda ()
            (call-with-values (lambda () (publish-zone stage actor old id kind-name data access keep))
              (lambda (next zone)
                (let ((outputs (assq-ref zone 'outputs)))
                  (call-with-values
                      (lambda ()
                        (deliver-outputs next id (filter-map (lambda (name) (assoc name outputs)) '("selection" "row"))))
                    (lambda (delivered deliveries) (finish delivered zone)))))))
          (lambda (key code message)
            (if (eq? code 'limit) (throw key code message) (cleared))))
        (cleared))))

(define (table-patch old upserts deletes)
  "Normalized table data for OLD with rows upserted and deleted by key."
  (let* ((data (assq-ref old 'data))
         (key (or (table-key data) (fail 'invalid-data "zone ~a needs a unique key column to patch rows; publish it with a key" (assq-ref old 'id))))
         (width (vector-length (assoc-ref data "columns")))
         (cell-key (lambda (row) (vector-ref row (cdr key))))
         (fresh (map (lambda (row)
                       (let ((cells (->items row "upsert row")))
                         (unless (= (length cells) width)
                           (fail 'invalid-data "upsert row has ~a cells; expected ~a" (length cells) width))
                         (list->vector (map (lambda (c) (scalar c "table cell")) cells))))
                     (->items upserts "upserts")))
         (fresh (reverse (delete-duplicates (reverse fresh) (lambda (a b) (equal? (cell-key a) (cell-key b))))))
         (gone (map (lambda (k) (scalar k "delete key")) (->items deletes "deletes")))
         (kept (remove (lambda (row) (member (cell-key row) gone)) (vector->list (assoc-ref data "rows"))))
         (replaced (map (lambda (row)
                          (or (find (lambda (f) (equal? (cell-key f) (cell-key row))) fresh) row))
                        kept))
         (added (remove (lambda (f) (find (lambda (row) (equal? (cell-key row) (cell-key f))) kept))
                        (remove (lambda (f) (member (cell-key f) gone)) fresh))))
    (normalize-table `(("columns" . ,(assoc-ref data "columns"))
                       ("rows" . ,(list->vector (append replaced added)))
                       ,@(if (assoc-ref data "key") `(("key" . ,(assoc-ref data "key"))) '())))))

(define (op-patch-rows stage actor id upserts deletes)
  (let* ((id (reference id)) (old (require-zone stage id)))
    (unless (eq? 'table (zone-kind old)) (fail 'invalid-data "zone ~a is not a table" id))
    (unless (can-write-zone? actor old)
      (fail 'forbidden "zone ~a belongs to ~a and is not shared" id (or (assq-ref old 'participant) "nobody")))
    (commit-publish stage actor old id 'table (table-patch old upserts deletes) (assq-ref old 'access))))

(define (op-remove stage actor id)
  (let* ((id (reference id)) (zone (require-zone stage id)))
    (unless (can-write-zone? actor zone) (fail 'forbidden "zone ~a belongs to ~a" id (assq-ref zone 'participant)))
    (let* ((touches? (lambda (r) (or (equal? id (car (assq-ref r 'from))) (equal? id (car (assq-ref r 'to))))))
           (dropped (map (lambda (r) (assq-ref r 'id)) (filter touches? (stage-routes stage)))))
      (values (bump (clear-route-inputs
                      (stage-with stage
                        'zones (remove (lambda (z) (equal? id (assq-ref z 'id))) (stage-zones stage))
                        'routes (remove touches? (stage-routes stage)))
                      dropped)
                'layout (remove (lambda (l) (equal? id (car l))) (stage-layout stage))
                'renders (remove (lambda (r) (equal? id (assq-ref r 'zone))) (stage-renders stage)))
              #t))))

(define (coord x what max)
  (unless (and (real? x) (finite? x) (<= 0 x max)) (fail 'invalid-data "~a must be a number in [0,~a]" what max))
  x)

(define (op-layout stage actor epoch entries)
  (require-control stage actor epoch)
  (let ((entries (map (lambda (e)
                        (let* ((items (if (and (pair? e) (pair? (car e)))
                                          (map (lambda (k) (key-ref e k #f)) '(zone x y width height))
                                          (->items e "layout entry"))))
                          (unless (= 5 (length items)) (fail 'invalid-data "layout entry is (zone x y width height)"))
                          (let ((zone (->name (car items) "zone")))
                            (require-zone stage zone)
                            (list zone (coord (cadr items) "x" 100000) (coord (caddr items) "y" 100000)
                                  (let ((w (coord (cadddr items) "width" 100000))) (if (> w 0) w (fail 'invalid-data "width must be positive")))
                                  (let ((h (coord (list-ref items 4) "height" 100000))) (if (> h 0) h (fail 'invalid-data "height must be positive")))))))
                      (->items entries "layout"))))
    (values (bump stage 'layout
              (append (remove (lambda (l) (assoc (car l) entries)) (stage-layout stage)) entries))
            #t)))

(define (op-connect stage actor epoch id from-zone from-port to-zone to-port)
  (require-control stage actor epoch)
  (let* ((id (identifier id "route id"))
         (from-zone (->name from-zone "zone")) (to-zone (->name to-zone "zone"))
         (from-port (->name from-port "port")) (to-port (->name to-port "port"))
         (from (require-zone stage from-zone)) (to (require-zone stage to-zone))
         (out (or (zone-port from from-port "out")
                  (fail 'invalid-port "zone ~a has no output port ~a" from-zone from-port)))
         (in (or (zone-port to to-port "in")
                 (fail 'invalid-port "zone ~a has no input port ~a" to-zone to-port))))
    (when (equal? from-zone to-zone) (fail 'incompatible-route "a zone cannot route to itself"))
    (unless (type-compatible? (caddr out) (caddr in))
      (fail 'incompatible-route "port ~a:~a (~a) cannot feed ~a:~a (~a)" from-zone from-port (caddr out) to-zone to-port (caddr in)))
    (when (find (lambda (r) (equal? id (assq-ref r 'id))) (stage-routes stage)) (fail 'invalid-data "route ~a exists" id))
    (when (find (lambda (r) (and (equal? (assq-ref r 'from) (list from-zone from-port))
                                 (equal? (assq-ref r 'to) (list to-zone to-port)))) (stage-routes stage))
      (fail 'invalid-data "that route already exists"))
    (when (>= (length (stage-routes stage)) 128) (fail 'limit "route limit reached"))
    (let* ((route `((id . ,id) (from . ,(list from-zone from-port)) (to . ,(list to-zone to-port))
                    (state . active) (reason . #f) (last . #f)))
           (problem (route-problem stage route)))
      (when problem (fail 'incompatible-route "~a:~a cannot feed ~a:~a: ~a" from-zone from-port to-zone to-port problem))
      (values (bump stage 'routes (append (stage-routes stage) (list route))) id))))

(define (op-disconnect stage actor epoch route)
  (define id (reference route))
  (require-control stage actor epoch)
  (unless (find (lambda (r) (equal? id (assq-ref r 'id))) (stage-routes stage))
    (fail 'unknown-route "no route named ~a" id))
  (values (bump (clear-route-inputs (stage-with stage 'routes (remove (lambda (r) (equal? id (assq-ref r 'id))) (stage-routes stage)))
                                    (list id)))
          #t))

(define (op-acquire stage actor)
  (let ((participant (participant-ref stage (actor-id actor))))
    (when (owner? actor) (fail 'forbidden "the owner takes control; it does not acquire a lease"))
    (unless (and participant (verified? participant))
      (fail 'unverified "only a verified session participant may hold the driver lease"))
    (cond ((stage-locked stage) (fail 'locked "stage control is locked by the owner"))
          ((equal? (stage-driver stage) (actor-id actor))
           (values (bump stage 'lease-expires (+ (now) (stage-lease-seconds))) (stage-epoch stage)))
          ((stage-driver stage) (fail 'driver-held "~a currently drives the stage" (stage-driver stage)))
          (else
           (let ((epoch (+ 1 (stage-epoch stage))))
             (values (bump stage 'driver (actor-id actor) 'epoch epoch 'lease-expires (+ (now) (stage-lease-seconds)))
                     epoch))))))

(define* (op-release stage actor #:optional (epoch #f))
  "Release only the caller's own lease; an owner connection must also present the lease epoch."
  (if (owner? actor)
      (begin
        (unless (equal? (owner-holder stage) (actor-connection actor))
          (fail 'not-driver "this owner connection does not hold the driver lease"))
        (unless (equal? epoch (stage-epoch stage))
          (fail 'stale-epoch "lease epoch ~a is stale; current epoch is ~a" epoch (stage-epoch stage))))
      (begin
        (unless (equal? (stage-driver stage) (actor-id actor))
          (fail 'not-driver "~a does not hold the driver lease" (actor-id actor)))
        (when (and epoch (not (equal? epoch (stage-epoch stage))))
          (fail 'stale-epoch "lease epoch ~a is stale; current epoch is ~a" epoch (stage-epoch stage)))))
  (values (bump stage 'driver #f 'holder #f 'epoch (+ 1 (stage-epoch stage)) 'lease-expires #f) #t))

(define (op-take-control stage actor)
  (require-owner actor "take-control")
  (values (bump stage 'driver owner-id 'holder (actor-connection actor) 'epoch (+ 1 (stage-epoch stage))
                'lease-expires (+ (now) (stage-owner-lease-seconds)))
          (+ 1 (stage-epoch stage))))

(define (agent-driving? stage)
  (and (stage-driver stage) (not (equal? owner-id (stage-driver stage)))))

(define (op-lock stage actor)
  "Lock agent acquisition, fencing an agent driver; an owner console's lease is untouched."
  (require-owner actor "lock")
  (values (if (agent-driving? stage)
              (bump stage 'locked #t 'driver #f 'holder #f 'epoch (+ 1 (stage-epoch stage)) 'lease-expires #f)
              (bump stage 'locked #t))
          #t))

(define (op-unlock stage actor)
  (require-owner actor "unlock")
  (values (bump stage 'locked #f) #t))

(define* (op-join stage actor id session #:optional (origin "workspace"))
  (require-owner actor "join")
  (let ((id (identifier id "participant id")))
    (when (equal? id owner-id) (fail 'forbidden "the owner participant is reserved"))
    (unless (and (string? session) (<= 1 (string-length session) 256) (string? origin) (<= 1 (string-length origin) 256))
      (fail 'invalid-data "a verified participant needs a session id and origin"))
    (when (and (participant-ref stage id) (assq-ref (participant-ref stage id) 'retired))
      (fail 'forbidden "participant ~a is retired; the owner must readmit it" id))
    (when (and (not (participant-ref stage id)) (>= (length (stage-participants stage)) 128))
      (fail 'limit "participant limit reached"))
    (let* ((revoke? (equal? id (stage-driver stage)))
           (entry (make-participant id 'agent session origin #f))
           (participants (if (participant-ref stage id)
                             (map (lambda (p) (if (equal? id (assq-ref p 'id)) entry p)) (stage-participants stage))
                             (append (stage-participants stage) (list entry)))))
      (values (apply bump stage 'participants participants
                     (if revoke? (list 'driver #f 'epoch (+ 1 (stage-epoch stage)) 'lease-expires #f) '()))
              id))))

(define (op-leave stage actor participant)
  (define id (reference participant))
  (require-owner actor "leave")
  (when (equal? id owner-id) (fail 'forbidden "the owner cannot leave"))
  (let ((p (or (participant-ref stage id) (fail 'unknown-participant "no participant named ~a" id)))
        (revoke? (equal? id (stage-driver stage))))
    (values (apply bump stage
              'participants (map (lambda (q) (if (equal? id (assq-ref q 'id)) (acons 'retired #t (alist-delete 'retired q)) q))
                                 (stage-participants stage))
              (if revoke? (list 'driver #f 'epoch (+ 1 (stage-epoch stage)) 'lease-expires #f) '()))
            #t)))

(define (op-readmit stage actor participant)
  (define id (reference participant))
  (require-owner actor "readmit")
  (let ((p (or (participant-ref stage id) (fail 'unknown-participant "no participant named ~a" id))))
    (unless (assq-ref p 'retired) (fail 'invalid-data "participant ~a is not retired" id))
    (values (bump stage 'participants
              (map (lambda (q) (if (equal? id (assq-ref q 'id)) (acons 'retired #f (alist-delete 'retired q)) q))
                   (stage-participants stage)))
            #t)))

(define (derived-port zone)
  "The output port derived from selection on ZONE, or #f."
  (case (zone-kind zone) ((table) "row") ((graph) "node") (else #f)))

(define (derive-outputs zone port)
  (let ((derived (derived-port zone)))
    (if (and derived (equal? port "selection"))
        (let* ((outputs (remove (lambda (p) (equal? derived (car p))) (assq-ref zone 'outputs)))
               (selected (assoc-ref outputs "selection")))
          (set-field zone 'outputs
                     (case (zone-kind zone)
                       ((graph) (set-field outputs "node" (graph-node-record zone selected)))
                       (else
                        (if (unique-columns? zone)
                            (set-field outputs "row"
                                       (map cons (table-columns zone)
                                            (vector->list (vector-ref (assoc-ref (assq-ref zone 'data) "rows") selected))))
                            outputs)))))
        zone)))

(define (route-delivery route to-zone to-port in value)
  (catch 'stage-error
    (lambda () (coerce-port to-zone to-port (caddr in) value))
    (lambda (key code message) (fail code "route ~a: ~a" (assq-ref route 'id) message))))

(define (deliver-outputs stage zone-id emitted)
  "Deliver EMITTED, a list of (port . value) outputs of ZONE-ID, one hop along active routes; (values stage deliveries).
Nothing changes unless every delivery succeeds."
  (let ((deliveries '()))
    (let loop ((routes (stage-routes stage)) (stage stage) (kept '()))
      (if (null? routes)
          (values (stage-with stage 'routes (reverse kept)) (reverse deliveries))
          (let* ((route (car routes))
                 (from (assq-ref route 'from))
                 (emission (and (route-active? route) (equal? zone-id (car from)) (assoc (cadr from) emitted))))
            (if emission
                (let* ((to-zone (zone-ref stage (car (assq-ref route 'to))))
                       (to-port (cadr (assq-ref route 'to)))
                       (delivered (route-delivery route to-zone to-port (zone-port to-zone to-port "in") (cdr emission)))
                       (to-zone (set-field
                                  (set-field (set-field to-zone 'inputs (set-field (assq-ref to-zone 'inputs) to-port delivered))
                                             'providers (set-field (zone-providers to-zone) to-port (assq-ref route 'id)))
                                  'revision (+ 1 (assq-ref to-zone 'revision)))))
                  (set! deliveries (cons `(("route" . ,(assq-ref route 'id)) ("zone" . ,(assq-ref to-zone 'id))
                                          ("port" . ,to-port) ("revision" . ,(assq-ref to-zone 'revision)))
                                        deliveries))
                  (loop (cdr routes) (stage-with stage 'zones (replace-zone stage to-zone))
                        (cons (set-field route 'last delivered) kept)))
                (loop (cdr routes) stage (cons route kept))))))))

(define (send stage zone-id port raw)
  "Set output PORT of ZONE-ID to RAW and deliver it one hop along active routes; (values stage deliveries).
Nothing changes unless every delivery succeeds."
  (let* ((zone (require-zone stage zone-id))
         (out (or (zone-port zone port "out") (fail 'invalid-port "zone ~a has no output port ~a" zone-id port))))
    (when (equal? port (derived-port zone))
      (fail 'invalid-port "port ~a is derived from selection" port))
    (let* ((value (coerce-port zone port (caddr out) raw))
           (zone (derive-outputs (set-field zone 'outputs (set-field (assq-ref zone 'outputs) port value)) port))
           (emitted (filter-map (lambda (name) (assoc name (assq-ref zone 'outputs)))
                                (if (and (derived-port zone) (equal? port "selection")) (list port (derived-port zone)) (list port))))
           (stage (stage-with stage 'zones (replace-zone stage zone))))
      (deliver-outputs stage zone-id emitted))))

(define (op-input stage actor generation zone-id revision port value)
  (require-owner actor "stage input")
  (unless (equal? generation (stage-generation stage))
    (fail 'stale-generation "input is for generation ~a; the stage is now ~a" generation (stage-generation stage)))
  (let* ((zone-id (reference zone-id)) (zone (require-zone stage zone-id)))
    (unless (equal? revision (assq-ref zone 'revision))
      (fail 'stale-revision "zone ~a is at revision ~a, not ~a" zone-id (assq-ref zone 'revision) revision))
    (call-with-values (lambda () (send stage zone-id port value))
      (lambda (stage deliveries) (values (bump stage) deliveries)))))

(define* (op-emit stage actor zone-id port value #:optional revision)
  (let* ((zone-id (reference zone-id)) (zone (require-zone stage zone-id)))
    (unless (can-write-zone? actor zone)
      (fail 'forbidden "zone ~a belongs to ~a and is not shared" zone-id (or (assq-ref zone 'participant) "nobody")))
    (when (and revision (not (eq? 'null revision)) (not (equal? revision (assq-ref zone 'revision))))
      (fail 'stale-revision "zone ~a is at revision ~a, not ~a" zone-id (assq-ref zone 'revision) revision))
    (call-with-values (lambda () (send stage zone-id (->name port "port") value))
      (lambda (stage deliveries) (values (bump stage) deliveries)))))

(define max-viewers 4)
(define render-text-limit 256)
(define render-report-budget 65536)
(define (clip-text text limit) (if (> (string-length text) limit) (substring text 0 limit) text))
(define (report-bytes report)
  (json-size (list->vector (cons (assq-ref report 'summary) (assq-ref report 'errors)))))
(define (viewer-last reports viewer)
  (fold (lambda (r acc) (if (equal? viewer (assq-ref r 'viewer)) (max acc (assq-ref r 'reported-at)) acc)) 0 reports))

(define render-states '("presented" "offscreen" "unavailable"))
(define artifact-limit 524288)
(define (validate-artifact artifact)
  "Check a PNG artifact's size, signature and declared dimensions; return its metadata."
  (unless (and (pair? artifact) (every pair? artifact)) (fail 'invalid-data "artifact must be an object"))
  (let* ((png (artifact-png artifact)) (width (key-ref artifact 'width #f))
         (height (key-ref artifact 'height #f)) (source (key-ref artifact 'source "renderer"))
         (mime (key-ref artifact 'mime "image/png")) (claimed (key-ref artifact 'sha256 #f)))
    (unless (equal? mime "image/png") (fail 'invalid-data "artifact mime must be image/png"))
    (unless (and (string? png) (<= (string-length png) (* 4 (quotient (+ artifact-limit 2) 3)) ))
      (fail 'invalid-data "artifact png must be base64 of at most ~a bytes" artifact-limit))
    (unless (and (exact-integer? width) (exact-integer? height) (<= 1 width 16384) (<= 1 height 16384))
      (fail 'invalid-data "artifact width and height must be integers from 1 to 16384"))
    (unless (and (string? source) (<= 1 (string-length source) 128))
      (fail 'invalid-data "artifact source must be 1..128 characters"))
    (let ((bytes (catch #t (lambda () (base64-decode png)) (lambda _ (fail 'invalid-data "artifact png is not valid base64")))))
      (unless (<= (bytevector-length bytes) artifact-limit)
        (fail 'invalid-data "artifact exceeds ~a decoded bytes" artifact-limit))
      (let ((dimensions (png-dimensions bytes)))
        (unless dimensions (fail 'invalid-data "artifact is not a PNG"))
        (unless (equal? dimensions (cons width height))
          (fail 'invalid-data "artifact dimensions do not match the PNG header")))
      (let ((digest (bytevector->base16-string (sha256 bytes))))
        (when (and claimed (not (equal? claimed digest))) (fail 'invalid-data "artifact sha256 does not match its bytes"))
        `((width . ,width) (height . ,height) (source . ,source) (bytes . ,(bytevector-length bytes))
          (sha256 . ,digest))))))

(define* (op-render-report stage actor viewer zone-id revision state status summary errors #:optional artifact)
  (require-owner actor "render report")
  (let* ((viewer (identifier viewer "viewer id"))
         (zone-id (reference zone-id))
         (zone (require-zone stage zone-id)))
    (unless (equal? revision (assq-ref zone 'revision))
      (fail 'stale-revision "render report is for revision ~a; zone ~a is at ~a" revision zone-id (assq-ref zone 'revision)))
    (unless (member state render-states) (fail 'invalid-data "render state must be one of ~a" render-states))
    (unless (member status '("ok" "error")) (fail 'invalid-data "render status must be ok or error"))
    (when (and (artifact-given? artifact) (equal? state "unavailable"))
      (fail 'invalid-data "an unavailable zone cannot carry an image"))
    (let* ((errors (map (lambda (e) (clip-text (->name e "error") render-text-limit)) (->items errors "errors")))
           (existing (find (lambda (r) (and (equal? viewer (assq-ref r 'viewer)) (equal? zone-id (assq-ref r 'zone)))) (stage-renders stage)))
           (viewers (delete-duplicates (map (lambda (r) (assq-ref r 'viewer)) (stage-renders stage)))))
      (when (> (length errors) 16) (fail 'invalid-data "at most 16 render errors"))
      (when (and (not existing) (>= (length (stage-renders stage)) 256)) (fail 'limit "render report limit reached"))
      (let ((report `((viewer . ,viewer) (zone . ,zone-id) (revision . ,revision) (state . ,state) (status . ,status)
                      (summary . ,(clip-text (scalar (or summary "") "summary") 512)) (errors . ,errors)
                      (reported-at . ,(now)) (artifact . ,(and (artifact-given? artifact) (validate-artifact artifact))))))
        (let* ((kept (remove (lambda (r) (and (equal? viewer (assq-ref r 'viewer)) (equal? zone-id (assq-ref r 'zone))))
                             (stage-renders stage)))
               (oldest (and (not (member viewer viewers)) (>= (length viewers) max-viewers)
                            (car (sort viewers (lambda (a b) (< (viewer-last kept a) (viewer-last kept b)))))))
               (kept (if oldest (remove (lambda (r) (equal? oldest (assq-ref r 'viewer))) kept) kept)))
          (when (> (+ (report-bytes report) (apply + (map report-bytes kept))) render-report-budget)
            (fail 'limit "render report text exceeds its ~a byte budget" render-report-budget))
          (values (stage-with stage 'renders (append kept (list report))
                              'render-seq (+ 1 (stage-render-seq stage)))
                  #t))))))

(define (op-ask stage actor id question options)
  (let ((id (identifier id "decision id"))
        (options (map (lambda (o) (scalar (->name o "option") "option")) (->items options "options"))))
    (unless (and (string? question) (<= 1 (string-length question) 4096)) (fail 'invalid-data "question must be 1..4096 characters"))
    (unless (<= (length options) 16) (fail 'invalid-data "at most 16 options"))
    (when (find (lambda (d) (equal? id (assq-ref d 'id))) (stage-decisions stage)) (fail 'invalid-data "decision ~a exists" id))
    (when (>= (length (stage-decisions stage)) 128) (fail 'limit "decision history full"))
    (values (bump stage 'decisions
              (append (stage-decisions stage)
                      (list `((id . ,id) (participant . ,(actor-id actor))
                              (question . ,question) (options . ,options) (state . pending)
                              (answer . #f) (answered-by . #f)))))
            id)))

(define (op-answer stage actor decision-id answer)
  (define id (reference decision-id))
  (require-owner actor "decision answer")
  (let ((decision (or (find (lambda (d) (equal? id (assq-ref d 'id))) (stage-decisions stage))
                      (fail 'unknown-decision "no decision named ~a" id))))
    (unless (eq? 'pending (assq-ref decision 'state)) (fail 'decided "decision ~a is already ~a" id (assq-ref decision 'state)))
    (let ((options (assq-ref decision 'options)))
      (unless (and (string? answer) (<= 1 (string-length answer) 4096)
                   (or (null? options) (member answer options)))
        (fail 'invalid-data "answer must be one of ~a" options)))
    (values (bump stage 'decisions
              (map (lambda (d) (if (equal? id (assq-ref d 'id))
                                   (set-field (set-field (set-field d 'state 'answered) 'answer answer) 'answered-by owner-id)
                                   d))
                   (stage-decisions stage)))
            #t)))

(define (op-cancel stage actor decision-id)
  (define id (reference decision-id))
  (let ((decision (or (find (lambda (d) (equal? id (assq-ref d 'id))) (stage-decisions stage))
                      (fail 'unknown-decision "no decision named ~a" id))))
    (unless (or (owner? actor) (equal? (assq-ref decision 'participant) (actor-id actor)))
      (fail 'forbidden "only the asker or the owner may cancel"))
    (unless (eq? 'pending (assq-ref decision 'state)) (fail 'decided "decision ~a is already ~a" id (assq-ref decision 'state)))
    (values (bump stage 'decisions
              (map (lambda (d) (if (equal? id (assq-ref d 'id)) (set-field d 'state 'cancelled) d)) (stage-decisions stage)))
            #t)))

(define (apply-stage-op stage actor op . args)
  "Apply OP as ACTOR, returning (values stage value) or throwing stage-error."
  (let* ((stage (expire (if (memq op '(input report-render render-report answer)) stage (ensure-participant stage actor))))
         (op (if (string? op) (string->symbol op) op))
         (self (participant-ref stage (actor-id actor))))
    (when (and self (assq-ref self 'retired) (not (owner? actor)))
      (fail 'forbidden "participant ~a is retired" (actor-id actor)))
    (match (cons op args)
      (('publish id kind data) (op-publish stage actor id kind data #f))
      (('publish id kind data access) (op-publish stage actor id kind data access))
      (('remove id) (op-remove stage actor id))
      (('patch-rows id upserts deletes) (op-patch-rows stage actor id upserts deletes))
      (('layout epoch entries) (op-layout (drive stage actor epoch) actor epoch entries))
      (('connect epoch id fz fp tz tp) (op-connect (drive stage actor epoch) actor epoch id fz fp tz tp))
      (('disconnect epoch id) (op-disconnect (drive stage actor epoch) actor epoch id))
      (('acquire) (op-acquire stage actor))
      (('release) (op-release stage actor))
      (('release epoch) (op-release stage actor epoch))
      (('take-control) (op-take-control stage actor))
      (('lock) (op-lock stage actor))
      (('unlock) (op-unlock stage actor))
      (('join id session) (op-join stage actor id session))
      (('join id session origin) (op-join stage actor id session origin))
      (('leave id) (op-leave stage actor id))
      (('input generation zone revision port value) (op-input stage actor generation zone revision port value))
      (('emit zone port value) (op-emit stage actor zone port value))
      (('emit zone port value revision) (op-emit stage actor zone port value revision))
      (('report-render zone revision status summary errors)
       (op-render-report stage actor "owner" zone revision "presented" status summary errors))
      (('report-render zone revision status summary errors viewer artifact)
       (op-render-report stage actor viewer zone revision "presented" status summary errors artifact))
      (('report-render zone revision status summary errors viewer artifact state)
       (op-render-report stage actor viewer zone revision state status summary errors artifact))
      (('render-report viewer zone revision state status summary errors)
       (op-render-report stage actor viewer zone revision state status summary errors))
      (('render-report viewer zone revision state status summary errors artifact)
       (op-render-report stage actor viewer zone revision state status summary errors artifact))
      (('readmit id) (op-readmit stage actor id))
      (('ask id question options) (op-ask stage actor id question options))
      (('answer id answer) (op-answer stage actor id answer))
      (('cancel id) (op-cancel stage actor id))
      (_ (fail 'unknown-operation "unknown or malformed stage operation ~s" (cons op args))))))

(define (artifact-json artifact)
  `(("width" . ,(assq-ref artifact 'width)) ("height" . ,(assq-ref artifact 'height))
    ("source" . ,(assq-ref artifact 'source)) ("bytes" . ,(assq-ref artifact 'bytes))
    ("sha256" . ,(assq-ref artifact 'sha256))))

(define (report-json stage report)
  `(("viewer" . ,(assq-ref report 'viewer)) ("revision" . ,(assq-ref report 'revision))
    ("state" . ,(assq-ref report 'state)) ("status" . ,(assq-ref report 'status))
    ("summary" . ,(assq-ref report 'summary)) ("errors" . ,(list->vector (assq-ref report 'errors)))
    ("age" . ,(max 0 (- (now) (assq-ref report 'reported-at))))
    ("artifact" . ,(if (assq-ref report 'artifact) (artifact-json (assq-ref report 'artifact)) 'null))))

(define (zone-reports stage zone-id)
  (filter (lambda (r) (equal? zone-id (assq-ref r 'zone))) (stage-renders stage)))

(define (render-reports stage zone-id)
  (list->vector (map (lambda (r) (report-json stage r)) (zone-reports stage zone-id))))

(define (legacy-render stage zone-id)
  "The most recent presented report, else the most recent report, else null."
  (let* ((all (zone-reports stage zone-id))
         (presented (filter (lambda (r) (equal? "presented" (assq-ref r 'state))) all))
         (pool (if (pair? presented) presented all)))
    (if (null? pool) 'null
        (report-json stage (fold (lambda (r best) (if (>= (assq-ref r 'reported-at) (assq-ref best 'reported-at)) r best))
                                 (car pool) (cdr pool))))))

(define (or-null x) (or x 'null))

(define (stage-snapshot->json stage)
  (let ((stage (expire stage)))
    `(("protocol" . ,stage-protocol)
      ("generation" . ,(stage-generation stage))
      ("revision" . ,(stage-revision stage))
      ("stageRevision" . ,(stage-revision stage))
      ("render_seq" . ,(stage-render-seq stage))
      ("zones" . ,(list->vector
                    (map (lambda (z)
                           `(("id" . ,(assq-ref z 'id)) ("kind" . ,(assq-ref z 'kind))
                             ("data" . ,(public-data z))
                             ("ports" . ,(zone-port-vector z))
                             ("revision" . ,(assq-ref z 'revision))
                             ("participant" . ,(assq-ref z 'participant))
                             ("access" . ,(symbol->string (assq-ref z 'access)))
                             ("inputs" . ,(assq-ref z 'inputs)) ("outputs" . ,(assq-ref z 'outputs))
                             ("render" . ,(legacy-render stage (assq-ref z 'id)))
                             ("renders" . ,(render-reports stage (assq-ref z 'id)))))
                         (stage-zones stage))))
      ("layout" . ,(list->vector
                     (map (lambda (l) `(("zone" . ,(car l)) ("x" . ,(cadr l)) ("y" . ,(caddr l))
                                        ("width" . ,(cadddr l)) ("height" . ,(list-ref l 4))))
                          (stage-layout stage))))
      ("routes" . ,(list->vector
                     (map (lambda (r)
                            (let ((from (assq-ref r 'from)) (to (assq-ref r 'to)))
                              `(("id" . ,(assq-ref r 'id))
                                ("from" . (("zone" . ,(car from)) ("port" . ,(cadr from))))
                                ("to" . (("zone" . ,(car to)) ("port" . ,(cadr to))))
                                ("state" . ,(symbol->string (route-state r)))
                                ("reason" . ,(or-null (assq-ref r 'reason)))
                                ("last" . ,(or-null (assq-ref r 'last))))))
                          (stage-routes stage))))
      ("control" . (("locked" . ,(stage-locked stage)) ("driver" . ,(or-null (stage-driver stage)))
                    ("connection" . ,(or-null (owner-holder stage)))
                    ("epoch" . ,(stage-epoch stage))))
      ("participants" . ,(list->vector
                           (map (lambda (p) `(("id" . ,(assq-ref p 'id)) ("kind" . ,(symbol->string (assq-ref p 'kind)))
                                              ("verified" . ,(and (verified? p) #t))
                                              ("retired" . ,(and (assq-ref p 'retired) #t))
                                              ("origin" . ,(assq-ref p 'origin))))
                                (stage-participants stage))))
      ("decisions" . ,(list->vector
                        (map (lambda (d) `(("id" . ,(assq-ref d 'id)) ("participant" . ,(assq-ref d 'participant))
                                           ("question" . ,(assq-ref d 'question))
                                           ("options" . ,(list->vector (assq-ref d 'options)))
                                           ("state" . ,(symbol->string (assq-ref d 'state)))
                                           ("answer" . ,(or-null (assq-ref d 'answer)))))
                             (stage-decisions stage)))))))

(define route-columns
  '(("state" . "ALTER TABLE stage_routes ADD COLUMN state TEXT NOT NULL DEFAULT 'active' CHECK(state IN ('active','inactive'))")
    ("reason" . "ALTER TABLE stage_routes ADD COLUMN reason TEXT")))

(define (stage-database-init! path)
  (database-call path
    (map sql
      '("CREATE TABLE IF NOT EXISTS stage_participants (id TEXT PRIMARY KEY, kind TEXT NOT NULL CHECK(kind IN ('owner','agent')), session TEXT, origin TEXT NOT NULL, retired INTEGER NOT NULL CHECK(retired IN (0,1)), CHECK(kind<>'owner' OR session IS NULL))"
        "CREATE TABLE IF NOT EXISTS stage_meta (id INTEGER PRIMARY KEY CHECK(id=1), revision INTEGER NOT NULL, epoch INTEGER NOT NULL, locked INTEGER NOT NULL CHECK(locked IN (0,1)), driver TEXT REFERENCES stage_participants(id))"
        "CREATE TABLE IF NOT EXISTS stage_zones (id TEXT PRIMARY KEY, kind TEXT NOT NULL, data TEXT NOT NULL, revision INTEGER NOT NULL, participant TEXT NOT NULL REFERENCES stage_participants(id), access TEXT NOT NULL CHECK(access IN ('creator','shared')), inputs TEXT NOT NULL, outputs TEXT NOT NULL, render TEXT)"
        "CREATE TABLE IF NOT EXISTS stage_layout (zone TEXT PRIMARY KEY REFERENCES stage_zones(id) ON DELETE CASCADE, x REAL NOT NULL, y REAL NOT NULL, width REAL NOT NULL CHECK(width>0), height REAL NOT NULL CHECK(height>0))"
        "CREATE TABLE IF NOT EXISTS stage_routes (id TEXT PRIMARY KEY, from_zone TEXT NOT NULL REFERENCES stage_zones(id) ON DELETE CASCADE, from_port TEXT NOT NULL, to_zone TEXT NOT NULL REFERENCES stage_zones(id) ON DELETE CASCADE, to_port TEXT NOT NULL, last TEXT, state TEXT NOT NULL DEFAULT 'active' CHECK(state IN ('active','inactive')), reason TEXT, CHECK(from_zone<>to_zone))"
        "CREATE TABLE IF NOT EXISTS stage_decisions (id TEXT PRIMARY KEY, participant TEXT NOT NULL REFERENCES stage_participants(id), question TEXT NOT NULL, options TEXT NOT NULL, state TEXT NOT NULL CHECK(state IN ('pending','answered','cancelled')), answer TEXT, answered_by TEXT REFERENCES stage_participants(id))"
        "CREATE TABLE IF NOT EXISTS stage_renders (viewer TEXT NOT NULL, zone TEXT NOT NULL REFERENCES stage_zones(id) ON DELETE CASCADE, revision INTEGER NOT NULL, state TEXT NOT NULL CHECK(state IN ('presented','offscreen','unavailable')), status TEXT NOT NULL CHECK(status IN ('ok','error')), summary TEXT NOT NULL, errors TEXT NOT NULL, reported_at INTEGER NOT NULL, art_width INTEGER, art_height INTEGER, art_source TEXT, art_bytes INTEGER, art_sha256 TEXT, png TEXT, PRIMARY KEY(viewer, zone), CHECK((png IS NULL) OR (art_bytes IS NOT NULL AND art_bytes <= 524288)))"))
    #:transaction? #t)
  (let ((present (map (lambda (row) (vector-ref row 0))
                      (vector->list (car (database-call path (list (sql-query "SELECT name FROM pragma_table_info('stage_routes')"))))))))
    (database-call path
      (append
        (filter-map (lambda (column) (and (not (member (car column) present)) (sql (cdr column)))) route-columns)
        (map sql
          '("CREATE UNIQUE INDEX IF NOT EXISTS stage_routes_target ON stage_routes(id,to_zone,to_port)"
            "CREATE TABLE IF NOT EXISTS stage_inputs (zone TEXT NOT NULL, port TEXT NOT NULL, route TEXT NOT NULL, value TEXT NOT NULL, PRIMARY KEY(zone,port), FOREIGN KEY(route,zone,port) REFERENCES stage_routes(id,to_zone,to_port) ON DELETE CASCADE)"
            "UPDATE stage_zones SET inputs='{}' WHERE inputs<>'{}'")))
      #:transaction? #t)))

(define (j value) (scm->json-string value))

;; Per-table rows as (key . object); #f is the empty stage.
(define (stage-rows stage)
  (define (keyed key items) (map (lambda (x) (cons (key x) x)) items))
  (if stage
      (list (cons 'participants (keyed (lambda (p) (assq-ref p 'id)) (stage-participants stage)))
            (cons 'meta (list (cons 1 (list (stage-revision stage) (stage-epoch stage) (stage-locked stage) (stage-driver stage)))))
            (cons 'zones (keyed (lambda (z) (assq-ref z 'id)) (stage-zones stage)))
            (cons 'layout (keyed car (stage-layout stage)))
            (cons 'routes (keyed (lambda (r) (assq-ref r 'id)) (stage-routes stage)))
            (cons 'inputs (append-map (lambda (z)
                                        (map (lambda (p)
                                               (let ((row (list (assq-ref z 'id) (car p) (cdr p) (assoc-ref (assq-ref z 'inputs) (car p)))))
                                                 (cons (list (car row) (cadr row)) row)))
                                             (zone-providers z)))
                                      (stage-zones stage)))
            (cons 'decisions (keyed (lambda (d) (assq-ref d 'id)) (stage-decisions stage)))
            (cons 'renders (keyed (lambda (r) (list (assq-ref r 'viewer) (assq-ref r 'zone))) (stage-renders stage))))
      (map (lambda (t) (cons t '())) '(participants meta zones layout routes inputs decisions renders))))

(define (same-row? a b) (or (eq? a b) (equal? a b)))

(define (row-changes old new)
  "Return (values deleted-keys upserted-objects) between two (key . object) lists."
  (values (filter-map (lambda (e) (and (not (assoc (car e) new)) (car e))) old)
          (filter-map (lambda (e)
                        (let ((before (assoc (car e) old)))
                          (and (not (and before (same-row? (cdr before) (cdr e)))) (cdr e))))
                      new)))

(define (upsert-statement table row)
  (case table
    ((participants)
     (sql "INSERT INTO stage_participants(id,kind,session,origin,retired) VALUES(?,?,?,?,?) ON CONFLICT(id) DO UPDATE SET kind=excluded.kind,session=excluded.session,origin=excluded.origin,retired=excluded.retired"
          (assq-ref row 'id) (symbol->string (assq-ref row 'kind)) (or-null (assq-ref row 'session))
          (assq-ref row 'origin) (if (assq-ref row 'retired) 1 0)))
    ((meta)
     (sql "INSERT INTO stage_meta(id,revision,epoch,locked,driver) VALUES(1,?,?,?,?) ON CONFLICT(id) DO UPDATE SET revision=excluded.revision,epoch=excluded.epoch,locked=excluded.locked,driver=excluded.driver"
          (car row) (cadr row) (if (caddr row) 1 0) (or-null (cadddr row))))
    ((zones)
     (sql "INSERT INTO stage_zones(id,kind,data,revision,participant,access,inputs,outputs) VALUES(?,?,?,?,?,?,?,?) ON CONFLICT(id) DO UPDATE SET kind=excluded.kind,data=excluded.data,revision=excluded.revision,participant=excluded.participant,access=excluded.access,inputs=excluded.inputs,outputs=excluded.outputs"
          (assq-ref row 'id) (assq-ref row 'kind) (j (assq-ref row 'data)) (assq-ref row 'revision)
          (assq-ref row 'participant) (symbol->string (assq-ref row 'access))
          "{}" (j (assq-ref row 'outputs))))
    ((layout)
     (sql "INSERT INTO stage_layout(zone,x,y,width,height) VALUES(?,?,?,?,?) ON CONFLICT(zone) DO UPDATE SET x=excluded.x,y=excluded.y,width=excluded.width,height=excluded.height"
          (car row) (cadr row) (caddr row) (cadddr row) (list-ref row 4)))
    ((routes)
     (sql "INSERT INTO stage_routes(id,from_zone,from_port,to_zone,to_port,last,state,reason) VALUES(?,?,?,?,?,?,?,?) ON CONFLICT(id) DO UPDATE SET from_zone=excluded.from_zone,from_port=excluded.from_port,to_zone=excluded.to_zone,to_port=excluded.to_port,last=excluded.last,state=excluded.state,reason=excluded.reason"
          (assq-ref row 'id) (car (assq-ref row 'from)) (cadr (assq-ref row 'from))
          (car (assq-ref row 'to)) (cadr (assq-ref row 'to))
          (if (assq-ref row 'last) (j (assq-ref row 'last)) 'null)
          (symbol->string (route-state row)) (or-null (assq-ref row 'reason))))
    ((inputs)
     (sql "INSERT INTO stage_inputs(zone,port,route,value) VALUES(?,?,?,?) ON CONFLICT(zone,port) DO UPDATE SET route=excluded.route,value=excluded.value"
          (car row) (cadr row) (caddr row) (j (cadddr row))))
    ((decisions)
     (sql "INSERT INTO stage_decisions(id,participant,question,options,state,answer,answered_by) VALUES(?,?,?,?,?,?,?) ON CONFLICT(id) DO UPDATE SET participant=excluded.participant,question=excluded.question,options=excluded.options,state=excluded.state,answer=excluded.answer,answered_by=excluded.answered_by"
          (assq-ref row 'id) (assq-ref row 'participant) (assq-ref row 'question)
          (j (list->vector (assq-ref row 'options))) (symbol->string (assq-ref row 'state))
          (or-null (assq-ref row 'answer)) (or-null (assq-ref row 'answered-by))))
    ((renders)
     (let ((artifact (assq-ref row 'artifact)))
       (sql "INSERT INTO stage_renders(viewer,zone,revision,state,status,summary,errors,reported_at,art_width,art_height,art_source,art_bytes,art_sha256,png) VALUES(?,?,?,?,?,?,?,?,?,?,?,?,?,NULL) ON CONFLICT(viewer,zone) DO UPDATE SET revision=excluded.revision,state=excluded.state,status=excluded.status,summary=excluded.summary,errors=excluded.errors,reported_at=excluded.reported_at,art_width=excluded.art_width,art_height=excluded.art_height,art_source=excluded.art_source,art_bytes=excluded.art_bytes,art_sha256=excluded.art_sha256,png=NULL"
            (assq-ref row 'viewer) (assq-ref row 'zone) (assq-ref row 'revision)
            (assq-ref row 'state) (assq-ref row 'status) (assq-ref row 'summary)
            (j (list->vector (assq-ref row 'errors))) (assq-ref row 'reported-at)
            (if artifact (assq-ref artifact 'width) 'null) (if artifact (assq-ref artifact 'height) 'null)
            (if artifact (assq-ref artifact 'source) 'null) (if artifact (assq-ref artifact 'bytes) 'null)
            (if artifact (assq-ref artifact 'sha256) 'null))))))

(define (delete-statement table key)
  (case table
    ((participants meta) #f)
    ((zones) (sql "DELETE FROM stage_zones WHERE id=?" key))
    ((layout) (sql "DELETE FROM stage_layout WHERE zone=?" key))
    ((routes) (sql "DELETE FROM stage_routes WHERE id=?" key))
    ((inputs) (sql "DELETE FROM stage_inputs WHERE zone=? AND port=?" (car key) (cadr key)))
    ((decisions) (sql "DELETE FROM stage_decisions WHERE id=?" key))
    ((renders) (sql "DELETE FROM stage_renders WHERE viewer=? AND zone=?" (car key) (cadr key)))))

(define (stage-change-statements before after)
  "SQL that turns the persisted BEFORE stage (or #f) into AFTER, touching only changed rows."
  (let* ((old (stage-rows before)) (new (stage-rows after))
         (changes (map (lambda (table)
                         (call-with-values
                           (lambda () (row-changes (assq-ref old table) (assq-ref new table)))
                           (lambda (deleted upserts) (list table deleted upserts))))
                       '(participants meta zones layout routes inputs decisions renders))))
    (define (deletions table) (filter-map (lambda (key) (delete-statement table key)) (cadr (assq table changes))))
    (define (upserts table) (map (lambda (row) (upsert-statement table row)) (caddr (assq table changes))))
    (append (append-map deletions '(inputs decisions renders routes layout zones))
            (append-map upserts '(participants meta zones layout routes inputs decisions renders)))))

(define semantic-budget 524288)
(define encoded-snapshot-budget 786432)
(define exact-check-floor 49152)

(define (encoded-snapshot-size stage)
  "Bytes of the snapshot after the second JSON encoding it takes inside a transport reply."
  (json-size (scm->json-string (stage-snapshot->json stage))))

(define (utf8-length text) (bytevector-length (string->utf8 text)))

(define (row-bytes table row)
  (let ((text (lambda (value) (utf8-length (if (string? value) value (scm->json-string value))))))
    (case table
      ((participants) (+ (text (assq-ref row 'id)) (text (or (assq-ref row 'session) "")) (text (assq-ref row 'origin)) 16))
      ((zones) (+ (text (assq-ref row 'id)) (text (assq-ref row 'participant))
                  (json-size (assq-ref row 'data)) (json-size (assq-ref row 'outputs)) 64))
      ((layout) (+ (text (car row)) 48))
      ((routes) (+ (text (assq-ref row 'id)) (text (car (assq-ref row 'from))) (text (cadr (assq-ref row 'from)))
                   (text (car (assq-ref row 'to))) (text (cadr (assq-ref row 'to)))
                   (if (assq-ref row 'last) (json-size (assq-ref row 'last)) 0)
                   (text (or (assq-ref row 'reason) "")) 40))
      ((inputs) (+ (text (car row)) (text (cadr row)) (text (caddr row)) (json-size (cadddr row)) 32))
      ((decisions) (+ (text (assq-ref row 'id)) (text (assq-ref row 'participant)) (text (assq-ref row 'question))
                      (json-size (list->vector (assq-ref row 'options))) (text (or (assq-ref row 'answer) "")) 48))
      ((renders) (+ (text (assq-ref row 'viewer)) (text (assq-ref row 'zone)) (report-bytes row) 96))
      (else 0))))

(define (stage-semantic-bytes before after)
  "Serialized semantic size change from BEFORE (or #f) to AFTER; image zone PNGs count, render artifact PNGs do not."
  (let ((old (stage-rows before)) (new (stage-rows after)))
    (apply + (map (lambda (table)
                    (let ((o (assq-ref old table)) (n (assq-ref new table)))
                      (+ (apply + (map (lambda (e) (- (row-bytes table (cdr e)))) (filter (lambda (e) (not (assoc (car e) n))) o)))
                         (apply + (map (lambda (e)
                                         (let ((b (assoc (car e) o)))
                                           (if (and b (same-row? (cdr b) (cdr e))) 0
                                               (- (row-bytes table (cdr e)) (if b (row-bytes table (cdr b)) 0)))))
                                       n)))))
                  '(participants zones layout routes inputs decisions renders)))))

(define (stage-save! path before after extra)
  (database-call path (append (stage-change-statements before after) extra) #:transaction? #t))

(define (parse text)
  (if (and (string? text) (<= (string-length text) 524288))
      (restore-order (json-string->scm text))
      (error "Stored stage data is missing or oversized")))

;; guile-json yields object members in reverse; restore written order.
(define (restore-order value)
  (cond ((vector? value) (list->vector (map restore-order (vector->list value))))
        ((and (pair? value) (pair? (car value)))
         (reverse (map (lambda (p) (cons (car p) (restore-order (cdr p)))) value)))
        (else value)))

(define (null->false x) (if (eq? x 'null) #f x))

(define (stage-load path prior fresh?)
  (let* ((results (database-call path
                    (list (sql-query "SELECT id,kind,session,origin,retired FROM stage_participants ORDER BY rowid")
                          (sql-query "SELECT revision,epoch,locked,driver FROM stage_meta WHERE id=1")
                          (sql-query "SELECT id,kind,data,revision,participant,access,outputs FROM stage_zones ORDER BY rowid")
                          (sql-query "SELECT zone,x,y,width,height FROM stage_layout ORDER BY rowid")
                          (sql-query "SELECT id,from_zone,from_port,to_zone,to_port,last,state,reason FROM stage_routes ORDER BY rowid")
                          (sql-query "SELECT id,participant,question,options,state,answer,answered_by FROM stage_decisions ORDER BY rowid")
                          (sql-query "SELECT viewer,zone,revision,state,status,summary,errors,reported_at,art_width,art_height,art_source,art_bytes,art_sha256 FROM stage_renders ORDER BY rowid")
                          (sql-query "SELECT zone,port,route,value FROM stage_inputs ORDER BY rowid"))))
         (rows (lambda (n) (vector->list (list-ref results n))))
         (meta (rows 1)))
    (if (null? meta)
        prior
        (let* ((m (car meta))
               (epoch (+ (vector-ref m 1) (if fresh? 1 0)))
               (driver (and (not fresh?) (null->false (vector-ref m 3))))
               ;; A lease this process did not grant has no known expiry, so it is dropped.
               (same-lease? (and driver (equal? driver (stage-driver prior)) (= epoch (stage-epoch prior)))))
          (make-stage (stage-generation prior) (vector-ref m 0)
            (map (lambda (r)
                   (let ((mine (filter (lambda (i) (equal? (vector-ref r 0) (vector-ref i 0))) (rows 7))))
                     `((id . ,(vector-ref r 0)) (kind . ,(vector-ref r 1)) (data . ,(parse (vector-ref r 2)))
                       (revision . ,(vector-ref r 3)) (participant . ,(vector-ref r 4))
                       (access . ,(string->symbol (vector-ref r 5)))
                       (inputs . ,(map (lambda (i) (cons (vector-ref i 1) (parse (vector-ref i 3)))) mine))
                       (providers . ,(map (lambda (i) (cons (vector-ref i 1) (vector-ref i 2))) mine))
                       (outputs . ,(parse (vector-ref r 6))))))
                 (rows 2))
            (map (lambda (r) (list (vector-ref r 0) (vector-ref r 1) (vector-ref r 2) (vector-ref r 3) (vector-ref r 4))) (rows 3))
            (map (lambda (r)
                   `((id . ,(vector-ref r 0)) (from . ,(list (vector-ref r 1) (vector-ref r 2)))
                     (to . ,(list (vector-ref r 3) (vector-ref r 4)))
                     (state . ,(string->symbol (vector-ref r 6))) (reason . ,(null->false (vector-ref r 7)))
                     (last . ,(and (string? (vector-ref r 5)) (parse (vector-ref r 5))))))
                 (rows 4))
            (= 1 (vector-ref m 2)) (and same-lease? driver) epoch
            (and same-lease? (stage-lease-expires prior))
            (map (lambda (r) `((id . ,(vector-ref r 0)) (kind . ,(string->symbol (vector-ref r 1))) (session . ,(null->false (vector-ref r 2)))
                     (origin . ,(vector-ref r 3)) (retired . ,(= 1 (vector-ref r 4)))))
                 (rows 0))
            (map (lambda (r)
                   `((id . ,(vector-ref r 0)) (participant . ,(vector-ref r 1)) (question . ,(vector-ref r 2))
                     (options . ,(vector->list (parse (vector-ref r 3)))) (state . ,(string->symbol (vector-ref r 4)))
                     (answer . ,(null->false (vector-ref r 5))) (answered-by . ,(null->false (vector-ref r 6)))))
                 (rows 5))
            (map (lambda (r)
                   `((viewer . ,(vector-ref r 0)) (zone . ,(vector-ref r 1)) (revision . ,(vector-ref r 2))
                     (state . ,(vector-ref r 3)) (status . ,(vector-ref r 4)) (summary . ,(vector-ref r 5))
                     (errors . ,(vector->list (parse (vector-ref r 6)))) (reported-at . ,(vector-ref r 7))
                     (artifact . ,(and (integer? (vector-ref r 8))
                                       `((width . ,(vector-ref r 8)) (height . ,(vector-ref r 9))
                                         (source . ,(vector-ref r 10)) (bytes . ,(vector-ref r 11))
                                         (sha256 . ,(vector-ref r 12)))))))
                 (rows 6))
            0
            (and same-lease? (stage-holder prior)))))))

(define-record-type <store>
  (%make-store path stage mutex artifacts bytes) store?
  (path store-path) (stage store-stage set-store-stage!) (mutex store-mutex)
  (artifacts store-artifacts)
  (bytes store-bytes set-store-bytes!))

(define (make-stage-store path)
  "Open the stage at PATH (a Turso database) or memory-only when PATH is #f.
Each open starts a new generation, clears any lease and advances the epoch."
  (let ((store (%make-store path (fresh-stage) (make-recursive-mutex) (make-hash-table) 0)))
    (when path
      (stage-database-init! path)
      (let* ((persisted (stage-load path (store-stage store) #f))
             (fresh (revalidate-all (stage-load path (store-stage store) #t)))
             (existing? (not (eq? persisted (store-stage store)))))
        (set-store-stage! store fresh)
        (set-store-bytes! store (stage-semantic-bytes #f fresh))
        (stage-save! path (if existing? persisted #f) fresh '())))
    store))

(define (current store) (store-stage store))

(define (stage-store-refresh! store)
  "Reload from the database after an external writer changed it."
  (with-mutex (store-mutex store)
    (when (store-path store)
      (set-store-stage! store (stage-load (store-path store) (store-stage store) #f))
      (set-store-bytes! store (stage-semantic-bytes #f (store-stage store))))
    #t))

(define (stage-store-dispatch-expect! store generation actor op . args)
  "Dispatch only if GENERATION is the store's, checked under the store lock."
  (with-mutex (store-mutex store)
    (if (equal? generation (stage-generation (store-stage store)))
        (apply stage-store-dispatch! store actor op args)
        (stage-error-reply 'stale-generation
          (format #f "stage generation is ~a, not ~a" (stage-generation (store-stage store)) generation)))))

(define (stage-error-reply code message)
  `(("ok" . #f) ("code" . ,(if (symbol? code) (symbol->string code) code)) ("message" . ,message)))

(define (artifact-given? x) (and x (not (eq? x 'null))))

(define (artifact-png artifact) (or (key-ref artifact 'png #f) (key-ref artifact 'base64 #f)))

(define (render-artifact-argument op args)
  "The validated artifact accompanying a render report, as (viewer zone png) or #f."
  (match (cons op args)
    (('render-report viewer zone _ _ _ _ _ (? artifact-given? artifact)) (list viewer zone (artifact-png artifact)))
    (('report-render zone _ _ _ _ viewer (? artifact-given? artifact)) (list viewer zone (artifact-png artifact)))
    (('report-render zone _ _ _ _ viewer (? artifact-given? artifact) _) (list viewer zone (artifact-png artifact)))
    (_ #f)))

(define (stage-store-dispatch! store actor op . args)
  "Run one operation under ACTOR. Returns {ok,value,revision} or {ok:false,code,message}."
  (with-mutex (store-mutex store)
    (store-expire! store)
    (catch #t
      (lambda ()
        (let* ((before (current store))
               (growth 0)
               (op (if (string? op) (string->symbol op) op)))
          (call-with-values
            (lambda () (apply apply-stage-op before actor op args))
            (lambda (after value)
              (set! growth (stage-semantic-bytes before after))
              (when (and (> growth 0) (> (+ (store-bytes store) growth) semantic-budget))
                (fail 'limit "stage would exceed its ~a byte semantic budget (~a bytes now); remove zones or decisions first"
                      semantic-budget (store-bytes store)))
              (when (> (+ (store-bytes store) growth) exact-check-floor)
                (let ((size (encoded-snapshot-size after)))
                  (when (and (> size encoded-snapshot-budget)
                             (>= size (encoded-snapshot-size before)))
                    (fail 'limit "stage would exceed its ~a byte encoded snapshot budget; remove zones or decisions first"
                          encoded-snapshot-budget))))
              (let ((artifact (render-artifact-argument op args)))
                (when (store-path store)
                  (catch #t
                    (lambda ()
                      (stage-save! (store-path store) before after
                        (if artifact
                            (list (sql "UPDATE stage_renders SET png=? WHERE viewer=? AND zone=?"
                                       (caddr artifact) (car artifact) (cadr artifact)))
                            '())))
                    (lambda (key . rest)
                      (fail 'persistence "stage change was refused by the database: ~a" (if (pair? rest) (car rest) key)))))
                (unless (store-path store)
                  (let ((live (filter-map (lambda (r) (and (assq-ref r 'artifact)
                                                           (cons (assq-ref r 'viewer) (assq-ref r 'zone))))
                                          (stage-renders after))))
                    (for-each (lambda (key) (unless (member key live) (hash-remove! (store-artifacts store) key)))
                              (hash-map->list (lambda (key _) key) (store-artifacts store)))
                    (when artifact (hash-set! (store-artifacts store) (cons (car artifact) (cadr artifact)) (caddr artifact)))))
                (set-store-stage! store after)
                (set-store-bytes! store (+ (store-bytes store) growth))
                `(("ok" . #t) ("value" . ,(if (vector? value) value (if (list? value) (list->vector value) value)))
                  ("revision" . ,(stage-revision after)) ("epoch" . ,(stage-epoch after))))))))
      (lambda (key . rest)
        (if (eq? key 'stage-error)
            (stage-error-reply (car rest) (cadr rest))
            (stage-error-reply 'internal (format #f "~a ~a" key rest)))))))

(define (store-expire! store)
  "Commit lease expiry once, advancing the revision so unchanged-snapshot readers see it."
  (let* ((before (current store)) (after (expire before)))
    (unless (eq? before after)
      (when (store-path store)
        (catch #t (lambda () (stage-save! (store-path store) before after '())) (lambda _ #f)))
      (set-store-stage! store after))))

(define (stage-store-snapshot store)
  (with-mutex (store-mutex store) (store-expire! store) (stage-snapshot->json (current store))))

(define (stage-store-mirror store)
  (stage-store-snapshot store))

(define (stage-store-look store zone)
  "Zone content with every viewer's render report and age, or #f."
  (let ((snapshot (stage-store-snapshot store)) (zone-id (reference zone)))
    (find (lambda (z) (equal? zone-id (assoc-ref z "id"))) (vector->list (assoc-ref snapshot "zones")))))

(define look-image-limit 4)
(define look-decoded-budget 524288)
(define look-response-limit 1048576)

(define (fetch-png store viewer zone-id)
  "Read one stored PNG. Must not run under the store lock: it may query the database."
  (if (store-path store)
      (let ((rows (vector->list (car (database-call (store-path store)
                    (list (sql-query "SELECT png FROM stage_renders WHERE viewer=? AND zone=?" viewer zone-id)))))))
        (and (pair? rows) (null->false (vector-ref (car rows) 0))))
      (with-mutex (store-mutex store) (hash-ref (store-artifacts store) (cons viewer zone-id) #f))))

(define (report-of stage viewer zone-id)
  (find (lambda (r) (and (equal? viewer (assq-ref r 'viewer)) (equal? zone-id (assq-ref r 'zone)))) (stage-renders stage)))

(define (stage-store-artifact store viewer zone-id)
  "The PNG a VIEWER reported for ZONE-ID: its metadata plus base64 \"png\", or #f."
  (let ((report (with-mutex (store-mutex store) (report-of (current store) viewer zone-id))))
    (and report (assq-ref report 'artifact)
         (let ((png (fetch-png store viewer zone-id))
               (now-report (with-mutex (store-mutex store) (report-of (current store) viewer zone-id))))
           (and (string? png) now-report (assq-ref now-report 'artifact)
                (equal? (assq-ref (assq-ref now-report 'artifact) 'sha256) (assq-ref (assq-ref report 'artifact) 'sha256))
                `(("viewer" . ,viewer) ("zone" . ,zone-id) ("revision" . ,(assq-ref report 'revision))
                  ("age" . ,(max 0 (- (now) (assq-ref report 'reported-at))))
                  ,@(artifact-json (assq-ref report 'artifact))
                  ("png" . ,png)))))))

;; Image bytes live in the in-memory zone, so this read never leaves the store lock.
(define (stage-store-image store generation zone sha)
  "ZONE's PNG while GENERATION and SHA (its sha256) are current, as a standard dispatch reply."
  (with-mutex (store-mutex store)
    (store-expire! store)
    (let ((stage (current store)))
      (catch 'stage-error
        (lambda ()
          (unless (and (string? generation) (string? sha) (= 64 (string-length sha))
                       (string-every (lambda (c) (or (char<=? #\0 c #\9) (char<=? #\a c #\f))) sha))
            (fail 'invalid-data "generation must be a string and sha256 64 lowercase hex digits"))
          (unless (equal? generation (stage-generation stage))
            (fail 'stale-generation "stage generation is ~a, not ~a" (stage-generation stage) generation))
          (let* ((id (reference zone)) (found (require-zone stage id)) (data (assq-ref found 'data)))
            (unless (equal? "image" (assq-ref found 'kind)) (fail 'not-image "zone ~a is not an image" id))
            (unless (equal? sha (assoc-ref data "sha256"))
              (fail 'stale-image "zone ~a now holds image ~a" id (assoc-ref data "sha256")))
            `(("ok" . #t)
              ("value" . (("zone" . ,id) ("revision" . ,(assq-ref found 'revision)) ("sha256" . ,sha)
                          ("mime" . "image/png") ("base64" . ,(assoc-ref data "png"))))
              ("revision" . ,(stage-revision stage)) ("epoch" . ,(stage-epoch stage)))))
        (lambda (key code message) (stage-error-reply code message))))))

(define (clip text limit) (if (> (string-length text) limit) (substring text 0 limit) text))

(define (look-viewer-json report image omitted)
  (let ((a (assq-ref report 'artifact)))
    `(("viewer" . ,(assq-ref report 'viewer)) ("state" . ,(assq-ref report 'state))
      ("status" . ,(assq-ref report 'status)) ("summary" . ,(clip (assq-ref report 'summary) 200))
      ("errors" . ,(list->vector (map (lambda (e) (clip e 200)) (take (assq-ref report 'errors) (min 2 (length (assq-ref report 'errors)))))))
      ("age" . ,(max 0 (- (now) (assq-ref report 'reported-at))))
      ("artifact" . ,(cond ((not a) 'null)
                           (image `(("mime" . "image/png") ("base64" . ,image)
                                    ("width" . ,(assq-ref a 'width)) ("height" . ,(assq-ref a 'height))
                                    ("bytes" . ,(assq-ref a 'bytes)) ("sha256" . ,(assq-ref a 'sha256))
                                    ("source" . ,(assq-ref a 'source))))
                           (else `(("mime" . "image/png")
                                   ("width" . ,(assq-ref a 'width)) ("height" . ,(assq-ref a 'height))
                                   ("bytes" . ,(assq-ref a 'bytes)) ("sha256" . ,(assq-ref a 'sha256))
                                   ("source" . ,(assq-ref a 'source)) ("omitted" . ,omitted))))))))

(define (look-zone-json stage zone images chosen with-images?)
  (let* ((id (assq-ref zone 'id)) (reports (zone-reports stage id))
         (errors (delete-duplicates (append-map (lambda (r) (assq-ref r 'errors)) reports)))
         (latest (and (pair? reports)
                      (fold (lambda (r best) (if (>= (assq-ref r 'reported-at) (assq-ref best 'reported-at)) r best))
                            (car reports) (cdr reports)))))
    (define (omission report)
      (cond ((assoc-ref-pair images report) (if with-images? #f "response"))
            ((memq report chosen) "changed")
            ((>= (length chosen) look-image-limit) "limit")
            (else "budget")))
    `(("id" . ,id) ("kind" . ,(assq-ref zone 'kind)) ("revision" . ,(assq-ref zone 'revision))
      ("render" .
        (("status" . ,(cond ((null? reports) "none")
                            ((any (lambda (r) (equal? "error" (assq-ref r 'status))) reports) "error")
                            (else "ok")))
         ("summary" . ,(if latest (clip (assq-ref latest 'summary) 200) ""))
         ("errors" . ,(list->vector (take errors (min 4 (length errors)))))
         ("revision" . ,(assq-ref zone 'revision))
         ("viewers" . ,(list->vector
                         (map (lambda (r)
                                (look-viewer-json r (and with-images? (assoc-ref-pair images r)) (omission r)))
                              reports))))))))

(define (select-look-images stage zones)
  "Newest reports with images, at most four and within the decoded budget."
  (let ((candidates (sort (filter (lambda (r) (and (assq-ref r 'artifact)
                                                   (find (lambda (z) (equal? (assq-ref z 'id) (assq-ref r 'zone))) zones)))
                                  (stage-renders stage))
                          (lambda (a b) (> (assq-ref a 'reported-at) (assq-ref b 'reported-at))))))
    (let loop ((rest candidates) (count 0) (spent 0) (out '()))
      (if (or (null? rest) (>= count look-image-limit))
          (reverse out)
          (let ((bytes (assq-ref (assq-ref (car rest) 'artifact) 'bytes)))
            (if (<= (+ spent bytes) look-decoded-budget)
                (loop (cdr rest) (+ count 1) (+ spent bytes) (cons (car rest) out))
                (loop (cdr rest) count spent out)))))))

(define (stage-store-look-data store zone-id)
  "Read-only look data for agents, or #f for an unknown ZONE-ID. At most four images
within a 512 KiB decoded budget are attached; the rest carry an \"omitted\" reason.
Database reads happen outside the store lock and are checked against current state."
  (let* ((zone-id (reference zone-id))
         (stage (with-mutex (store-mutex store) (store-expire! store) (current store)))
         (zones (filter (lambda (z) (or (not zone-id) (equal? zone-id (assq-ref z 'id)))) (stage-zones stage))))
    (and (or (not zone-id) (pair? zones))
         (let* ((chosen (select-look-images stage zones))
                (images (filter-map
                          (lambda (r)
                            (let* ((viewer (assq-ref r 'viewer)) (zone (assq-ref r 'zone))
                                   (png (fetch-png store viewer zone))
                                   (live (with-mutex (store-mutex store) (report-of (current store) viewer zone))))
                              (and (string? png) live (assq-ref live 'artifact)
                                   (equal? (assq-ref (assq-ref live 'artifact) 'sha256)
                                           (assq-ref (assq-ref r 'artifact) 'sha256))
                                   (cons (cons viewer zone) png))))
                          chosen))
                (render (lambda (with-images?)
                          `(("generation" . ,(stage-generation stage)) ("revision" . ,(stage-revision stage))
                            ("render_seq" . ,(stage-render-seq stage))
                            ("zones" . ,(list->vector
                                          (map (lambda (z) (look-zone-json stage z images chosen with-images?)) zones))))))
                (full (render #t)))
           (if (<= (json-size full) look-response-limit) full (render #f))))))

(define (assoc-ref-pair images report)
  (let ((entry (assoc (cons (assq-ref report 'viewer) (assq-ref report 'zone)) images)))
    (and entry (cdr entry))))

(define (stage-store-close! store)
  (when (store-path store) ((@ (weft database) database-close!) (store-path store))))

(define (stage-store-session store id)
  "The session credential recorded for participant ID, or #f."
  (with-mutex (store-mutex store)
    (let ((p (participant-ref (store-stage store) id)))
      (and p (not (assq-ref p 'retired)) (assq-ref p 'session)))))
