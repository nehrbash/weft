(define-module (weft tasks)
  #:use-module (ice-9 match)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-11)
  #:use-module (weft attribution)
  #:export (make-task-manager task-start task-list task-status task-cancel task-forget
            on-evaluator tasks-tick! tasks-close))

;; A task is one evaluation on its own thread, so it may take as long as it likes without holding up the
;; evaluator that every session shares. It runs without a deadline: the process timer belongs to the evaluator.

(define-record-type <manager>
  (%make-manager mutex arrived evaluator next tasks queue closed?)
  manager?
  (mutex manager-mutex)
  (arrived manager-arrived)
  (evaluator manager-evaluator)
  (next manager-next set-manager-next!)
  (tasks manager-tasks set-manager-tasks!)
  (queue manager-queue set-manager-queue!)
  (closed? manager-closed? set-manager-closed!))

(define-record-type <task>
  (make-task id label started thread state value output finished announced?)
  task?
  (id task-id)
  (label task-label)
  (started task-started)
  (thread task-thread set-task-thread!)
  (state task-state set-task-state!)
  (value task-value set-task-value!)
  (output task-output set-task-output!)
  (finished task-finished set-task-finished!)
  (announced? task-announced? set-task-announced!))

(define-record-type <request>
  (make-request thunk done reply abandoned?)
  request?
  (thunk request-thunk)
  (done request-done)
  (reply request-reply set-request-reply!)
  (abandoned? request-abandoned? set-request-abandoned!))

(define running-limit 16)
(define retained-limit 64)
(define evaluator-seconds 50)

;; How long one tick serves tasks, and waits for a task's next call, before other sessions get their turn.
(define tick-seconds 0.1)
(define next-call-seconds 0.002)

;; Threads a task starts inherit this, so their calls hop to the evaluator too.
(define in-task? (make-parameter #f))

(define (make-task-manager)
  "Storage for background evaluations, made on the evaluator thread; call tasks-close before exit."
  ;; IDs start at the time, so one kept from before a restart never names a later task.
  (%make-manager (make-mutex) (make-condition-variable) (current-thread) (current-time) '() '() #f))

(define (running? task) (eq? 'running (task-state task)))

(define (lookup manager id)
  (or (find (lambda (task) (eqv? id (task-id task))) (manager-tasks manager))
      (error "Unknown task ID" id)))

(define (finish! manager task state value)
  (with-mutex (manager-mutex manager)
    (when (running? task)
      (set-task-value! task value)
      (set-task-finished! task (current-time))
      (set-task-state! task state))))

(define (task-start manager label run output-text)
  "Call RUN on a new thread. It returns (values STATE TEXT); OUTPUT-TEXT returns what it has printed."
  (with-mutex (manager-mutex manager)
    (when (manager-closed? manager) (error "Task manager is closed"))
    (when (>= (count running? (manager-tasks manager)) running-limit)
      (error "Too many running tasks; cancel one" running-limit))
    (let* ((id (manager-next manager))
           (task (make-task id label (current-time) #f 'running #f output-text #f #f)))
      (set-manager-next! manager (+ id 1))
      (let-values (((running finished) (partition running? (manager-tasks manager))))
        (set-manager-tasks! manager
          (cons task (append running (take finished (min retained-limit (length finished)))))))
      (set-task-thread! task
        (call-with-new-thread
          (lambda ()
            (dynamic-wind
              (const #t)
              (lambda ()
                (catch #t
                  (lambda ()
                    (parameterize ((in-task? #t))
                      (call-with-values run (lambda (state value) (finish! manager task state value)))))
                  (lambda (key . args) (finish! manager task 'error (object->string (cons key args))))))
              ;; Reached without a result only when the thread was cancelled.
              (lambda () (finish! manager task 'cancelled #f))))))
      id)))

(define (task-status manager id)
  "Return task ID's state, value and printed output so far."
  (let ((task (lookup manager id)))
    `((id . ,id)
      (label . ,(task-label task))
      (state . ,(task-state task))
      (seconds . ,(- (or (task-finished task) (current-time)) (task-started task)))
      (value . ,(task-value task))
      (output . ,((task-output task))))))

(define (task-list manager)
  "Return every retained task's ID, state, age and label, newest first."
  (map (lambda (task)
         (filter (lambda (entry) (memq (car entry) '(id label state seconds)))
                 (task-status manager (task-id task))))
       (sort (manager-tasks manager) (lambda (a b) (> (task-id a) (task-id b))))))

(define (task-cancel manager id)
  "Stop task ID. A blocking system call, such as a subprocess wait, ends first."
  (let ((task (lookup manager id)))
    (when (running? task)
      (finish! manager task 'cancelled #f)
      (cancel-thread (task-thread task)))
    (task-status manager id)))

(define (task-forget manager id)
  "Remove finished task ID."
  (let ((task (lookup manager id)))
    (when (running? task) (error "Cannot forget a running task" id))
    (with-mutex (manager-mutex manager)
      (set-manager-tasks! manager (delq task (manager-tasks manager))))
    #t))

(define (on-evaluator manager thunk)
  "Call THUNK and return its values; from a task, on the evaluator thread, which owns the workspace's state."
  (if (or (not (in-task?)) (eq? (current-thread) (manager-evaluator manager)))
      (thunk)
      (let* ((caller (current-caller))
             (output (current-output-port))
             (request (make-request (lambda ()
                                      (parameterize ((current-caller caller) (current-output-port output))
                                        (thunk)))
                                    (make-condition-variable) #f #f)))
        (dynamic-wind
          (const #t)
          (lambda ()
            (with-mutex (manager-mutex manager)
              (when (manager-closed? manager) (error "Task manager is closed"))
              (set-manager-queue! manager (append (manager-queue manager) (list request)))
              (signal-condition-variable (manager-arrived manager))
              (let loop ()
                (unless (request-reply request)
                  (wait-condition-variable (request-done request) (manager-mutex manager))
                  (loop)))))
          ;; A cancelled task must not have its queued call run after it is gone.
          (lambda () (set-request-abandoned! request #t)))
        (match (request-reply request)
          (('ok . results) (apply values results))
          (('error key . args) (apply throw key args))))))

(define (time-after seconds)
  (let ((now (gettimeofday)))
    (+ (car now) (/ (cdr now) 1000000.0) seconds)))

(define (next-request! manager wait?)
  "Take the next queued request, waiting briefly for one when WAIT?, or return #f."
  (with-mutex (manager-mutex manager)
    (when (and wait? (null? (manager-queue manager)))
      (wait-condition-variable (manager-arrived manager) (manager-mutex manager) (time-after next-call-seconds)))
    (match (manager-queue manager)
      (() #f)
      ((request . rest) (set-manager-queue! manager rest) request))))

(define (tasks-tick! manager bounded announce)
  "On the evaluator thread, run queued requests and ANNOUNCE each newly finished task.
(BOUNDED SECONDS THUNK) must call THUNK with a time limit and return a list of its values."
  (let ((end (time-after tick-seconds)))
    (let loop ((served? #f))
      (let ((request (and (< (time-after 0) end) (next-request! manager served?))))
        (when request
          (unless (request-abandoned? request)
            (let ((reply (catch #t
                           (lambda () (cons 'ok (bounded evaluator-seconds (request-thunk request))))
                           (lambda (key . args) (cons* 'error key args)))))
              (with-mutex (manager-mutex manager)
                (set-request-reply! request reply)
                (broadcast-condition-variable (request-done request)))))
          (loop #t)))))
  (for-each (lambda (task)
              (unless (or (running? task) (task-announced? task))
                (announce (task-id task) (task-state task) (task-label task))
                (set-task-announced! task #t)))
            (manager-tasks manager)))

(define (tasks-close manager)
  "Cancel every running task."
  (with-mutex (manager-mutex manager)
    (set-manager-closed! manager #t))
  (for-each (lambda (task) (when (running? task) (task-cancel manager (task-id task))))
            (manager-tasks manager))
  #t)
