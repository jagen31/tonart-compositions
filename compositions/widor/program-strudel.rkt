#lang racket

;; Render the widor concert program (compositions/widor/program.rkt)
;; into a Strudel + Hydra live-coding document, one named pattern
;; per art-section.  Run with `racket program-strudel.rkt`; the
;; output is written alongside this file as `program.strudel`.

(require (except-in tonart transpose-octave)
         (except-in "../scribble/scribble.rkt" insert sa)
         "program.rkt"
         "../strudel/program-strudel.rkt")

(define out
  (build-path (path-only (variable-reference->module-source
                          (#%variable-reference)))
              "program.strudel"))

(call-with-output-file out #:exists 'replace
  (λ (p)
    (display
     (realize (program-strudel-realizer)
              program-score program-colors
              ;; Tag every note with `supersaw` so strudel picks a
              ;; reasonable synth voice for the organ part.  Swap to
              ;; `s("triangle")` / `s("sawtooth")` / a custom sample
              ;; in the generated .strudel file to taste.
              (rewrite-in-music (instrument "supersaw")))
     p)))

(printf ";; wrote ~a\n" out)
