#lang racket/base

(require component
         congame/components/llm/message
         congame/components/llm/output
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
        output?)]))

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
