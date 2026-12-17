#lang racket/base

;; raco conscript-sim: runs a conscript/sim study with one copy of the
;; model program per participant. For every page, the model gets a line
;; of JSON on stdin:
;;
;;   {"participant": 1, "step": ["intro"],
;;    "actions": [{"id": "button-1", "type": "button", "label": "Continue"},
;;                {"id": "wait", "type": "wait"},
;;                {"id": "leave", "type": "leave"}]}
;;
;; and replies with a line of JSON on stdout, eg.
;;
;;   {"action": "button-1"}
;;   {"action": "leave"}
;;
;; When the simulation ends, the command closes the model's stdin and
;; writes the data to stdout in the same format as "Export JSON" on the
;; web.

(module+ main
  (require (only-in congame/components/study study?)
           json
           racket/cmdline
           racket/match
           racket/system
           raco/command-name
           "runtime.rkt")

  (define n 1)
  (define-values (mod study-id model model-args)
    (command-line
     #:program (short-program+command-name)
     #:once-each
     [("-n" "--participants")
      N "number of participants to run (default: 1)"
      (set! n (string->number N))
      (unless (exact-positive-integer? n)
        (raise-user-error "N must be a positive integer"))]
     #:args (study.rkt study-id model . model-args)
     (values
      (path->complete-path study.rkt)
      (string->symbol study-id)
      model
      model-args)))

  (define model-path
    (or (and (file-exists? model) (path->complete-path model))
        (find-executable-path model)
        (raise-user-error (format "model program not found: ~a" model))))

  ;; Returns the agent and a thunk that stops its process.
  (define (start-model)
    (match-define (list in out _pid _err control)
      (apply process*/ports #f #f (current-error-port) model-path model-args))
    (define (agent page)
      (write-json page out)
      (newline out)
      (flush-output out)
      (read-json in))
    (define (stop)
      (close-output-port out)
      (unless (sync/timeout 5 (thread (λ () (control 'wait))))
        (control 'kill))
      (close-input-port in))
    (values agent stop))

  (define results
    (parameterize ([current-output-port (current-error-port)]
                   [current-subprocess-custodian-mode 'kill])
      (define s
        (dynamic-require mod study-id))
      (unless (study? s)
        (raise-user-error (format "not a study: ~a" study-id)))
      (define-values (agents stops)
        (for/lists (_agents _stops)
                   ([_ (in-range n)])
          (start-model)))
      (begin0 (run-simulation s agents)
        (for ([stop (in-list stops)])
          (stop)))))

  (write-json results)
  (newline))
