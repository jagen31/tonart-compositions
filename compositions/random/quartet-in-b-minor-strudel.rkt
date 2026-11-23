#lang racket

;; Compile quartet-in-b-minor to a Strudel pattern via music-strudel-realizer.

(require tonart
         (except-in "../strudel/strudel.rkt" dynamic crescendo)
         "scores/quartet-in-b-minor.rkt")

;; Length determined via qr — adjust if the score grows/shrinks.
(define-art quartet-loop
  (loop 625 theme 
    (instrument "moog") 
    (voice@ [one] (instrument "moog"))
    (voice@ [two] (instrument "moog"))
    (voice@ [three] (instrument "supersaw") (volume 3))
    (voice@ [four] (instrument "supersaw") (volume 3))
    (dilate 1/8)))

(define out
  (build-path (path-only (variable-reference->module-source
                          (#%variable-reference)))
              "quartet-in-b-minor.strudel"))

(call-with-output-file out #:exists 'replace
  (λ (p) (display (realize (music-strudel-realizer) quartet-loop) p)))

(printf ";; wrote ~a\n" out)
