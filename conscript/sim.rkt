#lang racket/base

(require (except-in
          "base.rkt"
          require
          button skip
          current-participant-id
          call-with-study-transaction with-study-transaction
          with-namespace defvar defvar* defvar/instance defvar*/instance
          ;; Not yet supported:
          with-root with-bot
          define-job schedule-at
          defstep/study make-step/study
          defview ~current-view-uri current-request
          get/linked/instance
          get-current-group-name put-current-group-name
          current-participant-owner? current-participant-identity-user? put/identity
          send-email send-push-notification request-push-permissions-button
          get-step-timings
          resource-uri add-css-resource
          make-matchmaker get-ready-groups get-current-group reset-current-group
          current-group-members store-my-result-in-group! get-my-result-in-group
          current-group-results-count current-group-member-results)
         "sim/runtime.rkt"
         "sim/var.rkt")

(provide
 (all-from-out "base.rkt" "sim/var.rkt")
 require only-in except-in prefix-in ;; noqa
 button skip ;; noqa
 current-participant-id ;; noqa
 call-with-study-transaction) ;; noqa

(module reader syntax/module-reader
  conscript/sim
  #:read (lambda (in) (do-read-syntax #f in))
  #:read-syntax do-read-syntax
  #:info (lambda (key defval proc)
           ((dynamic-require 'conscript/tool 'get-info) key defval proc))
  (require scribble/reader)
  (define (do-read-syntax src in)
    (parameterize ([current-readtable (make-at-readtable)])
      (read-syntax src in))))
