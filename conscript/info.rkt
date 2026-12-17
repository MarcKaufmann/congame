#lang info

(define collection "conscript")
(define deps
  '("actor-lib"
    "at-exp-lib"
    "base"
    "buid-lib"
    "commonmark-lib"
    "component-lib"
    "congame-core"
    "db-lib"
    ["deta-lib" #:version "0.21"]
    ["forms-lib" #:version "0.10"]
    "gregor-lib"
    "hash-view-lib"
    ["koyo-lib" #:version "0.55"]
    "marionette-lib"
    "math-lib"
    "monocle-lib"
    "struct-define"
    "threading-lib"
    "syntax-color-lib"
    "web-server-lib"))
(define build-deps
  '("rackunit-lib"))
(define raco-commands
  '(("conscript-sim" (submod conscript/sim/command main) "run a conscript/sim study" #f)))
