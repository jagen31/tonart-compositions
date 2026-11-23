#lang racket

;; Realize the bum concert program (bum-program.rkt) into a Strudel
;; + Hydra live-coding document.  Run with `racket
;; bum-program-strudel.rkt`; the output is written alongside this
;; file as `bum-program.strudel`.

(require (except-in tonart transpose-octave)
         (except-in "../scribble/scribble.rkt" insert sa)
         "bum-program.rkt"
         "../strudel/program-strudel.rkt")

(define out
  (build-path (path-only (variable-reference->module-source
                          (#%variable-reference)))
              "bum-program.strudel"))

(call-with-output-file out #:exists 'replace
  (λ (p)
    (display
     (realize (program-strudel-realizer)
              program-score program-colors
              ;; Tag every note with `supersaw` so strudel picks
              ;; some synth voice; swap to a bassoon sample
              ;; (`s("bassoon")`) or another preset in the generated
              ;; .strudel file to taste.
              (rewrite-in-music (instrument "supersaw")))
     p)))

(printf ";; wrote ~a\n" out)
