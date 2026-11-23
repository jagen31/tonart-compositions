#lang racket

;; Compile allegro to a Strudel pattern via music-strudel-realizer.
;; allegro.musicxml is a four-flute piece in 4/4, divisions=4.

(require tonart
         (except-in "../strudel/strudel.rkt" dynamic crescendo)
         "scores/allegro.rkt")

(define-art allegro-loop
  (loop 190 theme
    (voice@ [one] (instrument "moog"))
    (voice@ [two] (instrument "moog"))
    (voice@ [three] (instrument "supersaw") (volume 2))
    (voice@ [four] (instrument "supersaw") (volume 2))
    (dilate 1/8)))

(define out
  (build-path (path-only (variable-reference->module-source
                          (#%variable-reference)))
              "allegro.strudel"))

(call-with-output-file out #:exists 'replace
  (λ (p) (display (realize (music-strudel-realizer) allegro-loop) p)))

(printf ";; wrote ~a\n" out)
