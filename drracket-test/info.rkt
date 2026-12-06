#lang info

(define collection 'multi)

(define deps '("base"
               "htdp"
               "drracket"))
(define build-deps '("racket-index"
                     "scheme-lib"
                     "at-exp-lib"
                     "rackunit-lib"
                     "compatibility-lib"
                     "gui-lib"
                     "htdp"
                     "htdp-test"
                     "compiler-lib"
                     "cext-lib"
                     "string-constants-lib"
                     "drracket-core"))
(define update-implies '("drracket"))

(define pkg-desc "tests for \"drracket\"")

(define pkg-authors '(robby))

(define license
  '(Apache-2.0 OR MIT))
