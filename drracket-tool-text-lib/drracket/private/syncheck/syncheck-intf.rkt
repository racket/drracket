#lang racket/base
(require racket/class
         racket/set
         "syncheck-local-member-names.rkt")

(define syncheck-annotations<%>
  (interface ()
    syncheck:find-source-object
    syncheck:add-text-type
    syncheck:add-background-color
    syncheck:add-require-open-menu
    syncheck:add-docs-menu
    syncheck:add-id-set
    syncheck:add-arrow
    syncheck:add-arrow/name-dup
    syncheck:add-arrow/name-dup/pxpy
    syncheck:add-tail-arrow
    syncheck:add-mouse-over-status
    syncheck:add-jump-to-definition
    syncheck:add-jump-to-definition/phase-level+space
    syncheck:add-definition-target
    syncheck:add-definition-target/phase-level+space
    syncheck:unused-binder
    syncheck:unused-binders
    syncheck:add-prefixed-require-reference
    syncheck:add-unused-require
    syncheck:color-range
    
    syncheck:add-rename-menu))

;; use this to communicate the frame being
;; syntax checked w/out having to add new
;; parameters to all of the functions
(define current-annotations (make-parameter #f))

(define annotations-mixin
  (mixin () (syncheck-annotations<%>)
    (define/public (syncheck:find-source-object stx) #f)
    (define/public (syncheck:add-text-type source start end text-type) (void))
    (define/public (syncheck:add-background-color source start end color) (void))
    (define/public (syncheck:add-require-open-menu source start end key) (void))
    (define/public (syncheck:add-id-set all-ids new-name-intereferes?) (void))
    (define/public (syncheck:add-rename-menu sym all-ids new-name-intereferes?) (void))
    (define/public (syncheck:add-docs-menu text start-pos end-pos
                                           key
                                           the-label
                                           path
                                           definition-tag
                                           tag)
      (void))
    (define/public (syncheck:add-arrow start-text start-pos-left start-pos-right
                                       end-text end-pos-left end-pos-right
                                       actual? level)
      (void))
    (define/public (syncheck:add-arrow/name-dup start-text start-pos-left start-pos-right
                                                end-text end-pos-left end-pos-right
                                                actual? level require-arrow? name-dup?)
      (syncheck:add-arrow start-text start-pos-left start-pos-right
                          end-text end-pos-left end-pos-right
                          actual? level))
    (define/public (syncheck:add-arrow/name-dup/pxpy start-text
                                                     start-pos-left start-pos-right
                                                     start-px start-py
                                                     end-text
                                                     end-pos-left end-pos-right
                                                     end-px end-py
                                                     actual? level require-arrow? name-dup?)
      (syncheck:add-arrow/name-dup start-text start-pos-left start-pos-right
                                   end-text end-pos-left end-pos-right
                                   actual? level require-arrow? name-dup?))
    (define/public (syncheck:add-tail-arrow from-text from-pos to-text to-pos) (void))
    (define/public (syncheck:add-mouse-over-status text pos-left pos-right str) (void))
    
    (define/public (syncheck:add-jump-to-definition text start end id filename submods) (void))
    (define/public (syncheck:add-jump-to-definition/phase-level+space text start end id filename submods phase-level+space)
      (syncheck:add-jump-to-definition text start end id filename submods))
    (define/public (syncheck:add-definition-target source pos-left pos-right id mods) (void))
    (define/public (syncheck:add-definition-target/phase-level+space source pos-left pos-right id mods phase-level+space)
      (syncheck:add-definition-target source pos-left pos-right id mods))
    (define/public (syncheck:unused-binder source pos-left pos-right) (void))
    (define/public (syncheck:unused-binders items)
      (for ([ele (in-set items)])
        (syncheck:unused-binder (list-ref ele 0)
                                (list-ref ele 1)
                                (list-ref ele 2))))
    (define/public (syncheck:color-range source start finish style-name) (void))
    (define/public (syncheck:add-prefixed-require-reference
                    req-src req-pos-left req-pos-right
                    prefix prefix-src prefix-pos-left prefix-pos-right)
      (void))
    (define/public (syncheck:add-unused-require req-src req-pos-left req-pos-right) (void))
    (super-new)))

(provide syncheck-annotations<%>
         current-annotations
         annotations-mixin)
