(define-module (weft ownership)
  #:use-module (weft database)
  #:use-module (gcrypt hash)
  #:use-module (gcrypt base16)
  #:use-module (rnrs bytevectors)
  #:use-module (json)
  #:use-module (srfi srfi-1)
  #:export (ownership-init! session-upsert-sql session-cleanup-sql sticky-claim-grace
            canonical-path claims-acquire! claims-release! claims-list claims-import!))

(define (canonical-path path)
  "Resolve PATH's existing prefix so aliases of one file compare equal."
  (unless (and (string? path) (string-prefix? "/" path))
    (error "Expected an absolute path" path))
  (let loop ((head path) (tail '()))
    (cond ((file-exists? head)
           (let ((root (canonicalize-path head)))
             (if (null? tail) root
                 (string-append (if (string=? root "/") "" root) "/" (string-join tail "/")))))
          ((string=? head "/") path)
          (else (loop (dirname head) (cons (basename head) tail))))))

(define (ownership-init! path)
  (database-call path
    (map sql
      '("CREATE TABLE IF NOT EXISTS sessions (id TEXT PRIMARY KEY, owner TEXT UNIQUE, provider TEXT, profile TEXT NOT NULL, cwd TEXT NOT NULL, title TEXT NOT NULL, status TEXT NOT NULL, turn TEXT NOT NULL, generation TEXT NOT NULL, payload TEXT NOT NULL, native TEXT)"
        "CREATE TABLE IF NOT EXISTS broker_profiles (name TEXT PRIMARY KEY, payload TEXT NOT NULL)"
        "CREATE TABLE IF NOT EXISTS broker_operations (id TEXT PRIMARY KEY, payload TEXT NOT NULL)"
        "CREATE TABLE IF NOT EXISTS claims (path TEXT PRIMARY KEY, session TEXT NOT NULL REFERENCES sessions(id) ON DELETE CASCADE, turn TEXT NOT NULL, sticky INTEGER NOT NULL CHECK(sticky IN (0,1)))"
        "CREATE TABLE IF NOT EXISTS claim_quarantine (path TEXT PRIMARY KEY, holder TEXT NOT NULL, sticky INTEGER NOT NULL, reason TEXT NOT NULL)"
        "CREATE TABLE IF NOT EXISTS session_retained (session TEXT PRIMARY KEY REFERENCES sessions(id) ON DELETE CASCADE, since INTEGER NOT NULL)"
        "CREATE TABLE IF NOT EXISTS claim_imports (digest TEXT PRIMARY KEY)"
        "CREATE TABLE IF NOT EXISTS ownership_events (id INTEGER PRIMARY KEY, holder TEXT NOT NULL, path TEXT NOT NULL)"))
    #:transaction? #t))

(define* (session-upsert-sql id owner provider profile cwd title status turn generation payload #:optional native)
  (sql "INSERT INTO sessions VALUES(?,?,?,?,?,?,?,?,?,?,?) ON CONFLICT(id) DO UPDATE SET owner=excluded.owner,provider=excluded.provider,profile=excluded.profile,cwd=excluded.cwd,title=excluded.title,status=excluded.status,turn=excluded.turn,generation=excluded.generation,payload=excluded.payload,native=excluded.native"
       id (or owner 'null) (or provider 'null) profile cwd title status (or turn "") generation payload (or native 'null)))

;; Every session reads as retained after a broker restart until its client
;; reattaches, so sticky claims survive that window and end with the session.
(define sticky-claim-grace (* 15 60))

;; Legacy claims have no session to end with: they last while their holder
;; has a client attached.
(define unheld-quarantine
  "NOT EXISTS(SELECT 1 FROM sessions s WHERE (s.owner=claim_quarantine.holder OR s.id=claim_quarantine.holder) AND s.status<>'retained')")

(define* (session-cleanup-sql #:optional (now (current-time)))
  (list
    (sql "INSERT INTO session_retained(session,since) SELECT id,? FROM sessions WHERE status='retained' ON CONFLICT(session) DO NOTHING" now)
    (sql "DELETE FROM session_retained WHERE session IN (SELECT id FROM sessions WHERE status<>'retained')")
    (sql "INSERT INTO ownership_events(holder,path) SELECT COALESCE(s.owner,s.id),c.path FROM claims c JOIN sessions s ON s.id=c.session WHERE c.sticky=0 AND (s.status<>'active' OR c.turn<>s.turn)")
    (sql "DELETE FROM claims WHERE sticky=0 AND EXISTS(SELECT 1 FROM sessions s WHERE s.id=claims.session AND (s.status<>'active' OR claims.turn<>s.turn))")
    (sql "INSERT INTO ownership_events(holder,path) SELECT COALESCE(s.owner,s.id),c.path FROM claims c JOIN sessions s ON s.id=c.session JOIN session_retained r ON r.session=c.session WHERE c.sticky=1 AND r.since<=?"
         (- now sticky-claim-grace))
    (sql "DELETE FROM claims WHERE sticky=1 AND session IN (SELECT session FROM session_retained WHERE since<=?)"
         (- now sticky-claim-grace))
    (sql (string-append "INSERT INTO ownership_events(holder,path) SELECT holder,path FROM claim_quarantine WHERE "
                        unheld-quarantine))
    (sql (string-append "DELETE FROM claim_quarantine WHERE " unheld-quarantine))))

(define (expect count statement) (acons "expect" count statement))

(define conflict-query
  "SELECT c.path FROM claims c WHERE c.session<>(SELECT id FROM sessions WHERE owner=? OR id=?) AND (c.path=? OR instr(c.path,rtrim(?,'/')||'/')=1 OR instr(?,rtrim(c.path,'/')||'/')=1) UNION ALL SELECT path FROM claim_quarantine WHERE path=? OR instr(path,rtrim(?,'/')||'/')=1 OR instr(?,rtrim(path,'/')||'/')=1")

(define (claims-acquire! database holder paths sticky)
  (unless (and (string? holder) (<= 1 (string-length holder) 256)
               (list? paths) (<= 1 (length paths) 64)
               (every (lambda (path) (and (string? path) (string-prefix? "/" path)
                                          (<= (string-length path) 4096))) paths))
    (error "Expected an owner and 1..64 absolute claim paths"))
  (set! paths (delete-duplicates (map canonical-path paths)))
  (database-call database
    (append
      (list (expect 1 (sql-query "SELECT id FROM sessions WHERE (owner=? OR id=?) AND status='active' AND turn<>''" holder holder)))
      (map (lambda (path) (expect 0 (sql-query conflict-query holder holder path path path path path path))) paths)
      (map (lambda (path)
             (sql "INSERT INTO claims(path,session,turn,sticky) SELECT ?,id,turn,? FROM sessions WHERE owner=? OR id=? ON CONFLICT(path) DO NOTHING"
                  path (if sticky 1 0) holder holder)) paths))
    #:transaction? #t)
  paths)

(define (claims-list database)
  (map (lambda (row)
         `(("path" . ,(vector-ref row 0)) ("holder" . ,(vector-ref row 1))
           ("sticky" . ,(= 1 (vector-ref row 2))) ("status" . ,(vector-ref row 3))
           ("session" . ,(vector-ref row 4))))
       (vector->list
         (car (database-call database
                (list (sql-query "SELECT c.path,COALESCE(s.owner,s.id),c.sticky,'owned',s.id FROM claims c JOIN sessions s ON s.id=c.session UNION ALL SELECT path,holder,sticky,reason,NULL FROM claim_quarantine")))))))

(define (claims-release! database holder paths)
  (when paths (set! paths (map canonical-path paths)))
  (let* ((identity (car (database-call database (list (sql-query "SELECT COALESCE(owner,id) FROM sessions WHERE owner=? OR id=?" holder holder)))))
         (holder (if (zero? (vector-length identity)) holder (vector-ref (vector-ref identity 0) 0)))
         (all (claims-list database))
         (released (filter-map (lambda (claim)
                                (and (equal? holder (assoc-ref claim "holder"))
                                     (or (not paths) (member (assoc-ref claim "path") paths))
                                     (assoc-ref claim "path"))) all)))
    (unless (null? released)
      (database-call database
        (append-map
          (lambda (path)
            (list (sql "INSERT INTO ownership_events(holder,path) VALUES(?,?)" holder path)
                  (sql "DELETE FROM claims WHERE path=? AND session IN (SELECT id FROM sessions WHERE owner=? OR id=?)" path holder holder)
                  (sql "DELETE FROM claim_quarantine WHERE path=? AND holder=?" path holder))) released)
        #:transaction? #t))
    released))

(define (claims-import! database claims)
  (unless (null? claims)
    (let ((digest (bytevector->base16-string (sha256 (string->utf8 (scm->json-string (list->vector claims)))))))
      (database-call database
        (append
          (append-map
            (lambda (claim)
              (let ((holder (assoc-ref claim "holder")) (path (canonical-path (assoc-ref claim "path")))
                    (sticky (if (assoc-ref claim "sticky") 1 0)))
                (list
                  (sql "INSERT INTO claims(path,session,turn,sticky) SELECT ?,id,turn,1 FROM sessions WHERE (owner=? OR id=?) AND ?=1 AND NOT EXISTS(SELECT 1 FROM claim_imports WHERE digest=?) ON CONFLICT(path) DO NOTHING"
                       path holder holder sticky digest)
                  (sql "INSERT INTO claim_quarantine(path,holder,sticky,reason) SELECT ?,?,?,'legacy ownership unverified' WHERE NOT EXISTS(SELECT 1 FROM claim_imports WHERE digest=?) AND (?=0 OR NOT EXISTS(SELECT 1 FROM sessions WHERE owner=? OR id=?)) ON CONFLICT(path) DO NOTHING"
                       path holder sticky digest sticky holder holder)))) claims)
          (list (sql "INSERT INTO claim_imports(digest) VALUES(?) ON CONFLICT(digest) DO NOTHING" digest)))
        #:transaction? #t))))
