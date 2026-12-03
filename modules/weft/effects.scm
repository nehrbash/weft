(define-module (weft effects)
  #:use-module (weft database)
  #:use-module (weft state)
  #:use-module (srfi srfi-1)
  #:export (effects-database-init! effects-load effects-statements
            receipt-text receipt-length bounded-receipt))

;; Proposals are owned by a stage participant; legacy rows predating attribution
;; carry legacy=1 and no proposer instead of a fabricated participant.
(define (effects-database-init! path)
  (database-call path
    (list (sql "CREATE TABLE IF NOT EXISTS stage_effects (id INTEGER PRIMARY KEY, proposer TEXT REFERENCES stage_participants(id), legacy INTEGER NOT NULL DEFAULT 0 CHECK(legacy IN (0,1)), session TEXT, type TEXT NOT NULL CHECK(type IN ('notify','write-file','run','session-send')), payload TEXT NOT NULL, state TEXT NOT NULL CHECK(state IN ('pending','executing','completed','failed','rejected','interrupted')), receipt TEXT, receipt_length INTEGER, proposed_at INTEGER, decided_at INTEGER, finished_at INTEGER, CHECK(legacy=1 OR proposer IS NOT NULL))"))
    #:transaction? #t))

(define stored-receipt-limit 65536)

(define (receipt-text receipt)
  (cond ((not receipt) #f) ((string? receipt) receipt) (else (object->string receipt))))

(define (receipt-length receipt)
  (let ((text (receipt-text receipt))) (and text (string-length text))))

(define (bounded-receipt receipt)
  "RECEIPT unchanged when its printed form fits the stored limit, else that form clipped."
  (let ((text (receipt-text receipt)))
    (if (and text (> (string-length text) stored-receipt-limit))
        (substring text 0 stored-receipt-limit)
        receipt)))

(define (null->false value) (if (eq? value 'null) #f value))
(define (false->null value) (if value value 'null))

(define (effects-load path)
  "Retained proposals as (id . record) pairs, newest first."
  (map (lambda (row)
         (let ((field (lambda (index) (null->false (vector-ref row index)))))
           (cons (field 0)
                 `((state . ,(string->symbol (field 6)))
                   (type . ,(string->symbol (field 4)))
                   (payload . ,(decode-data (field 5) 8388608))
                   (receipt . ,(and (field 7) (decode-data (field 7) 8388608)))
                   (receipt-length . ,(field 8))
                   (proposer . ,(field 1))
                   (legacy . ,(eqv? 1 (field 2)))
                   (session . ,(field 3))
                   (proposed . ,(field 9))
                   (decided . ,(field 10))
                   (finished . ,(field 11))))))
       (vector->list
        (car (database-call path
               (list (sql-query "SELECT id,proposer,legacy,session,type,payload,state,receipt,receipt_length,proposed_at,decided_at,finished_at FROM stage_effects ORDER BY id DESC")))))))

(define (upsert id record)
  (let ((receipt (assq-ref record 'receipt)))
    (sql "INSERT INTO stage_effects(id,proposer,legacy,session,type,payload,state,receipt,receipt_length,proposed_at,decided_at,finished_at) VALUES(?,?,?,?,?,?,?,?,?,?,?,?) ON CONFLICT(id) DO UPDATE SET proposer=excluded.proposer,legacy=excluded.legacy,session=excluded.session,type=excluded.type,payload=excluded.payload,state=excluded.state,receipt=excluded.receipt,receipt_length=excluded.receipt_length,proposed_at=excluded.proposed_at,decided_at=excluded.decided_at,finished_at=excluded.finished_at"
         id (false->null (assq-ref record 'proposer)) (if (assq-ref record 'legacy) 1 0)
         (false->null (assq-ref record 'session))
         (symbol->string (assq-ref record 'type)) (encode-data (assq-ref record 'payload))
         (symbol->string (assq-ref record 'state))
         (if receipt (encode-data receipt) 'null)
         (false->null (or (assq-ref record 'receipt-length) (receipt-length receipt)))
         (false->null (assq-ref record 'proposed)) (false->null (assq-ref record 'decided))
         (false->null (assq-ref record 'finished)))))

(define (effects-statements before after)
  "Statements turning persisted BEFORE into AFTER; both are (id . record) lists."
  (append
    (filter-map (lambda (entry)
                  (and (not (assv (car entry) after))
                       (sql "DELETE FROM stage_effects WHERE id=?" (car entry))))
                before)
    (filter-map (lambda (entry)
                  (let ((old (assv (car entry) before)))
                    (and (not (and old (equal? (cdr old) (cdr entry))))
                         (upsert (car entry) (cdr entry)))))
                after)))
