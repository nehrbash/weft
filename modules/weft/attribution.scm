(define-module (weft attribution)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:export (%attribution-ref agent-session caller-label current-caller
            commit-id commit-session record-commit! staged-paths))

;; git push sends refs/notes/* only when asked, so attribution stays local to the host
;; whose sessions made the commits.
(define %attribution-ref "refs/notes/agents")

(define session-pattern (make-regexp "^(claude|codex):[A-Za-z0-9._-]+$"))

;; The session a connection says it serves, bound for one evaluation. The label is
;; unauthenticated: use it for attribution and statistics, never for authority.
(define current-caller (make-parameter #f))

(define (caller-label value)
  "VALUE when it names a Claude or Codex session as PROVIDER:ID, else #f."
  (and (string? value) (<= (string-length value) 128)
       (regexp-exec session-pattern value) value))

(define* (agent-session #:optional (lookup getenv))
  "Return the Claude or Codex session running this process as PROVIDER:ID, or #f."
  (define (value name)
    (let ((text (lookup name))) (and text (not (string-null? text)) text)))
  (cond ((value "CLAUDE_CODE_SESSION_ID") => (lambda (id) (string-append "claude:" id)))
        ((value "CODEX_THREAD_ID") => (lambda (id) (string-append "codex:" id)))
        (else #f)))

(define (git repo . args)
  "Return git's output in REPO without the trailing newline, or #f when git fails."
  (let* ((port (apply open-pipe* OPEN_READ "git" "-C" repo args))
         (text (get-string-all port)))
    (and (zero? (status:exit-val (close-pipe port))) (string-trim-right text #\newline))))

(define (commit-id repo rev)
  "Return the full object name of commit REV in REPO, or #f."
  (git repo "rev-parse" "--verify" "--quiet" (string-append rev "^{commit}")))

(define (commit-session repo rev)
  "Return the PROVIDER:ID recorded for commit REV in REPO, or #f."
  (let ((text (and (git repo "rev-parse" "--verify" "--quiet" %attribution-ref)
                   (git repo "log" "-1" "--format=%N" (string-append "--notes=" %attribution-ref) rev "--"))))
    (and text
         (let ((line (string-trim-both (car (string-split text #\newline)))))
           (and (regexp-exec session-pattern line) line)))))

(define (record-commit! repo rev session)
  "Attach SESSION to commit REV in REPO, replacing an earlier note."
  (unless (regexp-exec session-pattern session) (error "Invalid session ID" session))
  (or (git repo "notes" (string-append "--ref=" %attribution-ref) "add" "-f" "-m" session rev)
      (error "git notes add failed" repo rev)))

(define (staged-paths repo)
  "Absolute paths the index changes in REPO; a rename lists both names."
  (let ((top (git repo "rev-parse" "--show-toplevel"))
        (names (git repo "diff" "--cached" "--name-only" "--no-renames" "-z")))
    (if (and top names)
        (map (lambda (name) (string-append top "/" name))
             (remove string-null? (string-split names #\nul)))
        '())))
