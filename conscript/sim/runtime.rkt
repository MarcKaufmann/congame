#lang racket/base

(require (for-syntax racket/base)
         congame/components/export
         congame/components/struct
         (only-in congame/components/study done? next next?)
         (only-in db sql-null)
         racket/generic
         racket/match
         racket/treelist
         struct-define
         (prefix-in db: "store.rkt"))

;; database ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(provide
 current-participant-id
 current-study-stack
 put get
 put/instance get/instance
 call-with-study-transaction)

(define current-db
  (make-parameter #f))
(define current-participant-id
  (make-parameter #f))
(define current-study-stack
  (make-parameter (treelist '*root*)))

(define (get-db) ;; noqa
  (or (current-db)
      (error 'conscript/sim "no simulation running")))

(define-syntax db
  (make-set!-transformer
   (lambda (stx)
     (syntax-case stx (set!)
       [(set! _ v) #'(current-db v)]
       [id (identifier? #'id) #'(get-db)]))))

;; k: (list participant-id|#f stack id)
(define (put k v)
  (db:put db (list (current-participant-id) (current-study-stack) k) v))

(define (get k default)
  (db:get db (list (current-participant-id) (current-study-stack) k) default))

(define (put/instance k v)
  (db:put db (list #f (current-study-stack) k) v))

(define (get/instance k default)
  (db:get db (list #f (current-study-stack) k) default))

(define (call-with-study-transaction proc)
  (db:call-with-transaction db proc))


;; widgets ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(provide
 button
 skip)

(struct action (id type label handler)
  #:methods gen:jsexprable
  [(define/generic super ->jsexpr)
   (define (->jsexpr a)
     (struct-define action a)
     (define res (hasheq 'id id 'type type))
     (super (if label (hash-set res 'label label) res)))])
(struct page ([actions #:mutable]))

(define current-page
  (make-parameter #f))
(define current-return
  (make-parameter #f))

(define (button #:to-step-id [to-step-id #f]
                #:id [_id #f]
                #:class [_class #f]
                #:up-target [_up-target #f]
                #:up-transition [_up-transition #f]
                action-or-label [maybe-label #f])
  (define proc (if maybe-label action-or-label void))
  (define label (or maybe-label action-or-label))
  (define p (or (current-page) (error 'button "may only be used inside a step")))
  (struct-define page p)
  (define the-action
    (action
     #;id (format "button-~a" (add1 (treelist-length actions)))
     #;type 'button
     #;label label
     #;handler (lambda ()
                 (proc)
                 (or to-step-id next))))
  (set! actions (treelist-add actions the-action))
  `(button () ,label))

(define (skip [to-step-id #f])
  (unless (current-return)
    (error 'skip "may only be used inside a step"))
  ((current-return) (or to-step-id next)))


;; interpreter ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define missing
  (string->uninterned-symbol "missing"))

(define (run-study s agent leave)
  (struct-define study s)
  (define (find-step id)
    (or (findf (λ (st) (eq? (step-id st) id)) steps)
        (error 'run-study "no such step: ~s~n  study: ~a" id name)))
  (let loop ([st (car steps)])
    (define next-st
      (match (run-step st agent leave)
        [(? symbol? id)
         (find-step id)]
        [_
         (match ((step-transition st))
           [(? done?)
            #f]
           [(? next?)
            (define tail (cdr (memq st steps)))
            (and (pair? tail) (car tail))]
           [id
            (find-step id)])]))
    (when next-st
      (loop next-st))))

(define (run-step st agent leave)
  (cond
    [(step/study? st)
     (define s
       (match (step/study-study st)
         [(? procedure? proc) (proc)]
         [s s]))
     (define bindings
       (for/list ([id (in-list (study-requires s))])
         (define v (get id missing))
         (when (eq? v missing)
           (error 'run-study "missing required variable: ~s" id))
         (cons id v)))
     (parameterize ([current-study-stack (treelist-add (current-study-stack) (step-id st))])
       (for ([b (in-list bindings)])
         (put (car b) (cdr b)))
       (run-study s agent leave))
     next]
    [else
     (let/ec return
       (let loop ()
         (define p (page (treelist)))
         (parameterize ([current-page p]
                        [current-return return])
           ((step-handler st)))
         (define wait-action
           (action "wait" 'wait #f (lambda () (sleep 1) (loop))))
         (define leave-action
           (action "leave" 'leave #f (lambda () (leave 'left))))
         (define actions
           (treelist-append
            (page-actions p)
            (treelist wait-action leave-action)))
         ((action-handler (ask agent st actions)))))]))

(define (ask agent st actions)
  (define data
    (->jsexpr
     (hasheq
      'participant (current-participant-id)
      'step (treelist->list (treelist-add (treelist-rest (current-study-stack)) (step-id st)))
      'actions (treelist->list actions))))
  (define res
    (agent data))
  (when (eof-object? res)
    (error 'conscript/sim "the model exited early"))
  (unless (hash? res)
    (error 'conscript/sim "the model returned a non-object value"))
  (define id (hash-ref res 'action #f))
  (or (treelist-find actions (λ (a) (equal? (action-id a) id)))
      (error 'conscript/sim "invalid response from model: ~.s" res)))


;; simulation ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(provide
 run-simulation)

(define (run-simulation s agents)
  (define the-db (db:make-db))
  (define statuses (make-vector (length agents) #f))
  (define (run-participant agent)
    (with-handlers ([exn:fail? (λ (e)
                                 ((error-display-handler) (exn-message e) e)
                                 e)])
      (let/ec leave
        (run-study s agent leave)
        'completed)))
  (for-each
   thread-wait
   (for/list ([(agent idx) (in-indexed agents)])
     (parameterize ([current-db the-db]
                    [current-participant-id (add1 idx)])
       (thread (λ () (vector-set! statuses idx (run-participant agent)))))))
  (export-data s the-db statuses))

(define (export-data s the-db statuses)
  (define objects (db:entries the-db))
  (define (vars pid)
    (define pid-objects
      (for/list ([(k o) (in-hash objects)]
                 #:when (equal? (car k) pid))
        (cons k o)))
    (define sorted-objects
      (sort pid-objects < #:key (compose1 db:object-first-put-at cdr)))
    (for/list ([k&o (in-list sorted-objects)])
      (match-define (cons (list _ stack id) o) k&o)
      (define var
        (hash-set*
         (->jsexpr o)
         'stack (treelist->list stack)
         'id id
         'git-sha sql-null))
      (if pid
          (hash-set* var 'round '("") 'group '(""))
          var)))
  (->jsexpr
   (hasheq
    'study (study-name s)
    'study-id 0
    'instance-id 0
    'instance-vars (vars #f)
    'participants
    (for/list ([(status idx) (in-indexed statuses)])
      (define pid (add1 idx))
      (define participant
        (hasheq
         'participant-id pid
         'study-id 0
         'instance-id 0
         'vars (vars pid)))
      (if (exn? status)
          (hash-set*
           participant
           'status 'error
           'error (hasheq 'message (exn-message status)))
          (hash-set participant 'status status))))))
