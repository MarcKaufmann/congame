#lang racket/base

(require (for-syntax racket/base
                     racket/syntax
                     syntax/parse/pre)
         (only-in congame/components/study undefined)
         racket/splicing
         racket/stxparam
         racket/treelist
         "runtime.rkt")

(provide
 with-namespace
 defvar
 defvar*
 defvar/instance
 defvar*/instance
 with-study-transaction)

(define-syntax-rule (with-study-transaction e0 e ...)
  (call-with-study-transaction (λ () e0 e ...)))

(define-syntax-parameter current-var-namespace #'#f)

(define-syntax-rule (with-namespace namespace body ...)
  (splicing-syntax-parameterize ([current-var-namespace #'namespace])
    body ...))

(define-syntax-rule (define-var id get-e put-proc) ;; noqa
  (define-syntax id
    (make-set!-transformer
     (lambda (stx)
       (syntax-case stx (set!)
         [(set! _ v) #'(put-proc v)]
         [ref (identifier? #'ref) #'get-e])))))

(define-syntax-rule (defvar id)
  (define-var id (get 'id undefined) (λ (v) (put 'id v))))

(define-syntax-rule (defvar/instance id)
  (define-var id (get/instance 'id undefined) (λ (v) (put/instance 'id v))))

(define-syntax-rule (with-dynamic-root uid e) ;; noqa
  (parameterize ([current-study-stack (treelist (string->symbol (format "*dynamic:~a*" 'uid)))])
    e))

(define-for-syntax (make-unique-id stx id) ;; noqa
  (define namespace (syntax-parameter-value #'current-var-namespace))
  (unless (syntax->datum namespace)
    (raise-syntax-error #f "must be used inside a with-namespace block when no unique id is given" stx))
  (format-id id "~a:~a" namespace id))

(define-syntax (defvar* stx)
  (syntax-parse stx
    [(_ id:id uid:id)
     #'(define-var id
         (with-dynamic-root uid
           (get 'id undefined))
         (lambda (v)
           (with-dynamic-root uid
             (put 'id v))))]
    [(_ id:id)
     #`(defvar* id #,(make-unique-id stx #'id))]))

(define-syntax (defvar*/instance stx)
  (syntax-parse stx
    [(_ id:id uid:id)
     #'(define-var id
         (with-dynamic-root uid
           (get/instance 'id undefined))
         (lambda (v)
           (with-dynamic-root uid
             (put/instance 'id v))))]
    [(_ id:id)
     #`(defvar*/instance id #,(make-unique-id stx #'id))]))
