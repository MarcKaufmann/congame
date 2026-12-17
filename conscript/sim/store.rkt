#lang racket/base

(require actor
         congame/components/export
         (only-in gregor moment->iso8601 posix->moment)
         racket/generic
         racket/hash
         racket/serialize
         struct-define)

(provide
 (struct-out object)
 make-db
 call-with-transaction
 get put entries)

(struct object (gen value first-put-at last-put-at)
  #:transparent
  #:methods gen:jsexprable
  [(define/generic super ->jsexpr)
   (define (->jsexpr o)
     (struct-define object o)
     (super
      (hasheq
       'value value
       'first-put-at (posix-milliseconds->iso8601 first-put-at)
       'last-put-at (posix-milliseconds->iso8601 last-put-at))))])
(struct state (gen objects)
  #:transparent)
(struct transaction
  (db
   gen
   isolation
   objects
   [reads #:mutable]
   [writes #:mutable]
   [closed? #:mutable]))

(define (posix-milliseconds->iso8601 ms)
  (moment->iso8601 (posix->moment (/ (inexact->exact (floor ms)) 1000))))

(define (make-state)
  (state
   #;gen 0
   #;snapshots (hash)))

(define (make-transaction gen isolation objects)
  (transaction
   #;db #f
   #;gen gen
   #;isolation isolation
   #;objects objects
   #;reads (hash)
   #;writes (hash)
   #;closed? #f))

(define-actor (make-db)
  #:state (make-state)

  (define (entries st)
    (define deserialized-objects
      (for/hash ([(k o) (in-hash (state-objects st))])
        (values k (struct-copy
                   object o
                   [value (deserialize (object-value o))]))))
    (values st deserialized-objects))

  (define/private (have-conflicts? st txn)
    (struct-define transaction txn)
    (define committed-objects
      (state-objects st))
    (for/or ([k (in-sequences
                 (in-hash-keys (transaction-reads txn))
                 (in-hash-keys (transaction-writes txn)))])
      (define o (hash-ref committed-objects k #f))
      (and o (> (object-gen o) gen))))

  (define (begin-transaction* st isolation)
    (struct-define state st)
    (values st (make-transaction gen isolation objects)))

  (define (commit-transaction* st txn)
    (struct-define state st)
    (define isolation (transaction-isolation txn))
    (define writes (transaction-writes txn))
    (cond
      [(hash-empty? writes)
       (values st #t)]
      [(and (eq? isolation 'serializable)
            (not (eqv? gen (transaction-gen txn)))
            (have-conflicts? st txn))
       (values st #f)]
      [else
       (define t (current-inexact-milliseconds))
       (define next-gen
         (add1 gen))
       (define txn-objects
         (for/hash ([(k v) (in-hash writes)])
           (values k (object next-gen v t t))))
       (values
        (struct-copy
         state st
         [gen next-gen]
         [objects (hash-union
                   objects txn-objects
                   #:combine (lambda (v1 v2)
                               (struct-copy
                                object v2
                                [first-put-at (object-first-put-at v1)])))])
        #t)])))

(define current-transaction
  (make-parameter #f))

(define (begin-transaction a-db [isolation 'read-committed])
  (unless (memq isolation '(read-committed serializable))
    (raise-argument-error 'begin-transaction "(or/c 'read-committed 'serializable)" isolation))
  (define txn (begin-transaction* a-db isolation))
  (struct-copy
   transaction txn
   [db a-db]))

(define (transaction-ref txn k [failure-result (lambda () (error 'transaction-ref "no value found for key ~s" k))])
  (struct-define transaction txn)
  (when closed?
    (error 'transaction-ref "transaction closed"))
  (set! reads (hash-set reads k #t))
  (cond
    [(hash-has-key? writes k) (deserialize (hash-ref writes k))]
    [(hash-has-key? objects k) (deserialize (object-value (hash-ref objects k)))]
    [(procedure? failure-result) (failure-result)]
    [else failure-result]))

(define (transaction-set! txn k v)
  (struct-define transaction txn)
  (when closed?
    (error 'transaction-set! "transaction closed"))
  (set! writes (hash-set writes k (serialize v))))

(define (commit-transaction txn)
  (struct-define transaction txn)
  (begin0 (commit-transaction* db txn)
    (set! closed? #t)))

(define (call-with-transaction
          #:isolation [isolation 'serializable]
          db proc)
  (define parent (current-transaction))
  (when parent
    (unless (equal? db (transaction-db parent))
      (error 'call-with-transaction "database mismatch"))
    (unless (eq? isolation (transaction-isolation parent))
      (error 'call-with-transaction "isolation mismatch")))
  (let loop ()
    (define txn
      (if parent
          (struct-copy transaction parent)
          (begin-transaction db isolation)))
    (define res
      (parameterize ([current-transaction txn])
        (dynamic-wind
          void
          (lambda ()
            (proc))
          (lambda ()
            (when parent
              (set-transaction-closed?! txn #t)
              (set-transaction-reads!
               parent
               (hash-union
                (transaction-reads parent)
                (transaction-reads txn)
                #:combine (lambda (_v1 _v2) #t))))))))
    (cond
      [parent
       (set-transaction-writes! parent (transaction-writes txn))
       res]
      [(commit-transaction txn)
       res]
      [else
       (loop)])))

(define (get a-db k [failure-result (λ () (error 'db-ref "no value found for key ~s" k))])
  (cond
    [(current-transaction)
     => (lambda (txn)
          (unless (equal? a-db (transaction-db txn))
            (error 'db-ref "database mismatch"))
          (transaction-ref txn k failure-result))]
    [else
     (transaction-ref (begin-transaction a-db) k failure-result)]))

(define (put a-db k v)
  (cond
    [(current-transaction)
     => (lambda (txn)
          (unless (equal? a-db (transaction-db txn))
            (error 'db-set! "database mismatch"))
          (transaction-set! txn k v))]
    [else
     (define txn (begin-transaction a-db))
     (transaction-set! txn k v)
     (commit-transaction txn)]))

(module+ test
  (require rackunit)

  (test-case "read committed"
    (define a-db (make-db))
    (define t1 (begin-transaction a-db))
    (check-false (transaction-ref t1 "a" #f))
    (transaction-set! t1 "a" 42)
    (check-equal? (transaction-ref t1 "a") 42)
    (check-true (commit-transaction t1))
    (define t2 (begin-transaction a-db))
    (check-equal? (transaction-ref t2 "a") 42))

  (test-case "can't read uncommitted"
    (define a-db (make-db))
    (define t1 (begin-transaction a-db))
    (transaction-set! t1 "a" 42)
    (define t2 (begin-transaction a-db))
    (check-false (transaction-ref t2 "a" #f))
    (check-true (commit-transaction t1))
    (check-false (transaction-ref t2 "a" #f)))

  (test-case "concurrent writes"
    (define a-db (make-db))
    (define t1 (begin-transaction a-db))
    (transaction-set! t1 "a" 1)
    (transaction-set! t1 "b" 2)
    (check-true (commit-transaction t1))
    (define t2 (begin-transaction a-db))
    (define t3 (begin-transaction a-db))
    (transaction-set! t2 "a" 3)
    (transaction-set! t3 "b" 4)
    (check-true (commit-transaction t2))
    (check-true (commit-transaction t3))
    (define t4 (begin-transaction a-db))
    (check-equal? (transaction-ref t4 "a") 3)
    (check-equal? (transaction-ref t4 "b") 4))

  (test-case "overlapping writes, default isolation"
    (define a-db (make-db))
    (define t1 (begin-transaction a-db))
    (transaction-set! t1 "a" 1)
    (define t2 (begin-transaction a-db))
    (transaction-set! t2 "a" 2)
    (check-true (commit-transaction t2))
    (check-true (commit-transaction t1))
    (define t3 (begin-transaction a-db))
    (check-equal? (transaction-ref t3 "a") 1))

  (test-case "overlapping writes, serializable isolation"
    (define a-db (make-db))
    (define t1 (begin-transaction a-db 'serializable))
    (transaction-set! t1 "a" 1)
    (define t2 (begin-transaction a-db 'serializable))
    (transaction-set! t2 "a" 2)
    (check-true (commit-transaction t2))
    (check-false (commit-transaction t1)))

  (test-case "non-overlapping, serializable isolation"
    (define a-db (make-db))
    (define t1 (begin-transaction a-db 'serializable))
    (check-false (transaction-ref t1 "x" #f))
    (transaction-set! t1 "y" 42)
    (define t2 (begin-transaction a-db 'serializable))
    (transaction-set! t2 "a" 1)
    (check-true (commit-transaction t2))
    (check-true (commit-transaction t1))
    (define t3 (begin-transaction a-db))
    (check-equal? (transaction-ref t3 "a") 1)
    (check-equal? (transaction-ref t3 "y") 42))

  (test-case "entries are deserialized"
    (define a-db (make-db))
    (define v (hash 'a (list 1 2) 'b (vector "c")))
    (put a-db "a" v)
    (check-equal? (object-value (hash-ref (entries a-db) "a")) v))

  (define (put/outside a-db k v)
    (parameterize ([current-transaction #f])
      (put a-db k v)))

  (test-case "call-with-transaction commits and returns the result"
    (define a-db (make-db))
    (define res
      (call-with-transaction a-db
        (lambda ()
          (put a-db "a" 1)
          (check-equal? (get a-db "a") 1)
          (check-false (parameterize ([current-transaction #f])
                         (get a-db "a" #f)))
          'done)))
    (check-equal? res 'done)
    (check-equal? (get a-db "a") 1))

  (test-case "call-with-transaction rolls back on non-local exit"
    (define a-db (make-db))
    (put a-db "a" 1)
    (check-exn
     #rx"oops"
     (lambda ()
       (call-with-transaction a-db
         (lambda ()
           (put a-db "a" 2)
           (error "oops")))))
    (check-equal? (get a-db "a") 1)
    (let/ec esc
      (call-with-transaction a-db
        (lambda ()
          (put a-db "a" 2)
          (esc))))
    (check-equal? (get a-db "a") 1))

  (test-case "call-with-transaction retries on conflict"
    (define a-db (make-db))
    (define runs 0)
    (put a-db "a" 1)
    (call-with-transaction a-db
      (lambda ()
        (set! runs (add1 runs))
        (define a (get a-db "a"))
        (when (= runs 1)
          (put/outside a-db "a" 10))
        (put a-db "b" (add1 a))))
    (check-equal? runs 2)
    (check-equal? (get a-db "b") 11))

  (test-case "call-with-transaction doesn't retry when read committed"
    (define a-db (make-db))
    (define runs 0)
    (put a-db "a" 1)
    (call-with-transaction a-db
      #:isolation 'read-committed
      (lambda ()
        (set! runs (add1 runs))
        (define a (get a-db "a"))
        (when (= runs 1)
          (put/outside a-db "a" 10))
        (put a-db "b" (add1 a))))
    (check-equal? runs 1)
    (check-equal? (get a-db "b") 2))

  (test-case "concurrent increments"
    (define a-db (make-db))
    (put a-db "n" 0)
    (for-each
     thread-wait
     (for/list ([_ (in-range 20)])
       (thread
        (lambda ()
          (call-with-transaction a-db
            (lambda ()
              (define n (get a-db "n"))
              (sleep)
              (put a-db "n" (add1 n))))))))
    (check-equal? (get a-db "n") 20))

  (test-case "nested transactions commit with their parent"
    (define a-db (make-db))
    (call-with-transaction a-db
      (lambda ()
        (put a-db "a" 1)
        (call-with-transaction a-db
          (lambda ()
            (put a-db "a" (add1 (get a-db "a")))
            (put a-db "b" 1)))
        (check-equal? (get a-db "a") 2)
        (check-false (parameterize ([current-transaction #f])
                       (get a-db "b" #f)))))
    (check-equal? (get a-db "a") 2)
    (check-equal? (get a-db "b") 1))

  (test-case "aborted nested transactions discard their writes"
    (define a-db (make-db))
    (call-with-transaction a-db
      (lambda ()
        (put a-db "a" 1)
        (with-handlers ([exn:fail? void])
          (call-with-transaction a-db
            (lambda ()
              (put a-db "a" 2)
              (put a-db "b" 2)
              (error "oops"))))
        (check-equal? (get a-db "a") 1)))
    (check-equal? (get a-db "a") 1)
    (check-false (get a-db "b" #f)))

  (test-case "aborted nested transactions keep their reads"
    (define a-db (make-db))
    (define runs 0)
    (put a-db "a" 1)
    (call-with-transaction a-db
      (lambda ()
        (set! runs (add1 runs))
        (define a
          (let/ec esc
            (call-with-transaction a-db
              (lambda ()
                (esc (get a-db "a"))))))
        (when (= runs 1)
          (put/outside a-db "a" 10))
        (put a-db "b" a)))
    (check-equal? runs 2)
    (check-equal? (get a-db "b") 10))

  (test-case "nested transactions must match their parent"
    (define a-db (make-db))
    (check-exn
     #rx"database mismatch"
     (lambda ()
       (call-with-transaction a-db
         (lambda ()
           (call-with-transaction (make-db) void)))))
    (check-exn
     #rx"isolation mismatch"
     (lambda ()
       (call-with-transaction a-db
         (lambda ()
           (call-with-transaction a-db #:isolation 'read-committed void)))))))
