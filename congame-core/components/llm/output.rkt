#lang racket/base

(require json
         koyo/database
         racket/contract/base
         racket/generic
         racket/serialize
         struct-define
         "../export.rkt"
         "message.rkt")

(provide
 status/c
 (contract-out
  [struct output
    ([data (listof message?)]
     [usage usage?]
     [status status/c])]
  [struct usage
    ([input-tokens (or/c #f exact-nonnegative-integer?)]
     [output-tokens (or/c #f exact-nonnegative-integer?)]
     [total-tokens (or/c #f exact-nonnegative-integer?)])]
  [jsexpr->output
   (-> jsexpr? output?)]))

(define status/c
  (or/c 'queued 'in-progress 'cancelled 'completed 'incomplete 'failed))

(serializable-struct output
  (data usage status)
  #:transparent
  #:methods gen:jsexprable
  [(define/generic ->jsexpr/super ->jsexpr)
   (define (->jsexpr o)
     (struct-define output o)
     (->jsexpr/super
      (hasheq
       'type "output"
       'data data
       'usage usage
       'status status)))])

(serializable-struct usage
  (input-tokens output-tokens total-tokens)
  #:transparent
  #:methods gen:jsexprable
  [(define/generic ->jsexpr/super ->jsexpr)
   (define (->jsexpr u)
     (struct-define usage u)
     (->jsexpr/super
      (hasheq
       'type "usage"
       'input-tokens (null-if input-tokens #f)
       'output-tokens (null-if output-tokens #f)
       'total-tokens (null-if total-tokens #f))))])

(define (jsexpr->output data)
  (output
   #;data (for/list ([message-data (in-list (hash-ref data 'output null))]
                     #:when (equal? (hash-ref message-data 'type) "message"))
            (jsexpr->message message-data))
   #;usage (jsexpr->usage (hash-ref data 'usage))
   #;status (jsexpr->status (hash-ref data 'status))))

(define (jsexpr->usage data)
  (usage
   #;input-tokens (hash-ref data 'input_tokens #f)
   #;output-tokens (hash-ref data 'output_tokens #f)
   #;total-tokens (hash-ref data 'total_tokens #f)))

(define (jsexpr->status data)
  (string->symbol (regexp-replace* #rx"_" data "-")))
