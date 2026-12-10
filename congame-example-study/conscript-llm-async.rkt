#lang conscript

(require conscript/form0
         conscript/llm
         conscript/survey-tools
         racket/match)

(provide
 conscript-llm-async-study)

(defvar chat-job-id)
(defvar response)

(define system-prompt
  #<<PROMPT
You are a word counter. Count the number of words in the user's text
and reply with only that number.
PROMPT
  )

(defstep (start)
  (define f
    (form* ([text (ensure binding/text (required))])
      text))
  (define (on-submit text)
    (define id
      (chat/async
       #:model "openai/gpt-5.6-luna"
       #:system system-prompt
       (message 'user text)))
    (set! chat-job-id id))
  (define (render rw)
    @md{Essay:

        @rw["text" (textarea)]
        @|submit-button|})
  @md{# Write an Essay

      @form[f on-submit render]})

(defstep (wait-for-count)
  (cond
    [(poll-chat chat-job-id)
     => (lambda (output)
          (set! response output)
          (skip))]
    [else
     @md{# Counting...

         Please wait while we count the words in your essay.

         @refresh-every[2]}]))

(defstep (count-words)
  (match-define
    (output (list (message _ (list n-words))) _ 'completed)
    response)
  @md{Your essay contained @n-words words!})

(defstudy conscript-llm-async-study
  [start --> wait-for-count --> count-words --> ,(λ () done)])
