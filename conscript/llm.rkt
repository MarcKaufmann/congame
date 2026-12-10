#lang racket/base

(require component
         congame/components/llm/message
         congame/components/llm/output
         koyo/database
         koyo/job
         racket/class
         racket/contract/base)

(provide
 (all-from-out
  congame/components/llm/message
  congame/components/llm/output)
 (contract-out
  [chat
   (->* [#:model string? (or/c message? (listof message?))]
        [#:system (or/c #f string?)
         #:max-output-tokens exact-nonnegative-integer?]
        output?)]
  [chat/async
   (->* [#:model string? (or/c message? (listof message?))]
        [#:system (or/c #f string?)
         #:max-output-tokens exact-nonnegative-integer?]
        id/c)]
  [poll-chat
   (-> id/c (or/c #f output?))]))

(define (chat #:model model
              #:system [system-prompt #f]
              #:max-output-tokens [max-output-tokens 128000]
              message-or-messages)
  (define provider
    (system-ref 'llm))
  (unless provider
    (error 'chat "no llm provider available"))
  (send provider chat
        #:model model
        #:system system-prompt
        #:max-output-tokens max-output-tokens
        message-or-messages))

(define-job (chat/async #:model model
                        #:system [system-prompt #f]
                        #:max-output-tokens [max-output-tokens 128000]
                        message-or-messages)
  #:store-result? #t
  (chat #:model model
        #:system system-prompt
        #:max-output-tokens max-output-tokens
        message-or-messages))

(define (poll-chat job-id)
  (get-job-result job-id (λ () #f)))
