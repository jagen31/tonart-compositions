#lang racket

;; Strudel realize for the two-peru program.  The program itself
;; (with lyrics + dance + section structure) lives in two-peru.rkt
;; so both this script and two-peru.scrbl share one source of truth.
(require tonart
         "../strudel/program-strudel.rkt"
         "two-peru.rkt")

(display
  (realize (program-strudel-realizer) program))