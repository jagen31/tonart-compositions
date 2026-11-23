#lang racket

;; Compile quartet-in-g-minor to a Strudel pattern via music-strudel-realizer.

(require tonart
         (except-in "../strudel/strudel.rkt" dynamic crescendo)
         "scores/quartet-in-g-minor.rkt")

;; 100 measures of 2/2 (= 4 quarters per measure) => 400 quarter-note beats.
(define-art quartet-loop
  (loop 296 theme1  (instrument "supersaw") (dilate 1/8)))

(define out
  (build-path (path-only (variable-reference->module-source
                          (#%variable-reference)))
              "quartet-in-g-minor.strudel"))

(call-with-output-file out #:exists 'replace
  (λ (p) (display (realize (music-strudel-realizer) quartet-loop) p)))

(printf ";; wrote ~a\n" out)
