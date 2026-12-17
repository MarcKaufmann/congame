#lang conscript/sim

(provide
 sim-example)

(defvar choice)
(defvar/instance choices)

(define ((choose c))
  (with-study-transaction
    (set! choice c)
    (set! choices (cons c (if-undefined choices null)))))

(defstep (decide)
  @md{# Make a choice

      @button[(choose "cooperate")]{Cooperate}
      @button[(choose "defect")]{Defect}})

(defstep (results)
  @md{# Results

      You chose to @|choice|.

      @button{Finish}})

(defstudy sim-example
  [decide --> results --> ,(λ () done)])
