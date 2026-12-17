#lang racket/base

(require json)

(let loop ()
  (define page (read-json))
  (unless (eof-object? page)
    (define buttons
      (for/list ([action (in-list (hash-ref page 'actions))]
                 #:when (equal? (hash-ref action 'type) "button"))
        action))
    (define button
      (list-ref buttons (random (length buttons))))
    (write-json (hasheq 'action (hash-ref button 'id)))
    (newline)
    (flush-output)
    (loop)))
