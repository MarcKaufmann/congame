#lang info

(define collection "congame")
(define deps '("base"
               "component-lib"
               "conscript"
               "db-lib"
               ["deta-lib" #:version "0.21"]
               ["forms-lib" #:version "0.8"]
               "gregor-lib"
               "http-easy-lib"
               "koyo-lib"
               ["marionette-lib" #:version "1.7"]
               "reprovide-lang-lib"
               "struct-define"
               "threading-lib"
               "web-server-lib"))
(define build-deps '("rackunit-lib"))
