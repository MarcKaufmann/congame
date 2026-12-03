#lang conscript

(require conscript/form0
         conscript/llm
         racket/match)

(provide
 conscript-llm-study)

(defvar text)

(defstep (start)
  (define-values (f on-submit)
    (form+submit
     [text (ensure binding/text (required))]))
  (define (render rw)
    @md{Essay:

        @rw["text" (textarea)]
        @|submit-button|})
  @md{# Write an Essay

      @form[f on-submit render]})

(define system-prompt
  #<<PROMPT
You are a word counter. Count the number of words in the user's text
and reply with only that number.
PROMPT
  )

(defstep (count-words)
  (match-define
    (output (list (message _ (list n-words))) _ 'completed)
    (chat #:model "openai/gpt-5.6-luna"
          #:system system-prompt
          (message 'user text)))
  @md{Your essay contained @n-words words!
      @button{Continue}})

(defstep (done)
  @md{# Done})

(defstudy conscript-llm-study
  [start --> count-words --> done]
  [done --> done])
