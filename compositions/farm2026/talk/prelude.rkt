#lang racket
(require tonart)
(provide theme)

(define-art theme
  (load-musicxml "scores/prelude.musicxml" [one two three four])
  (musicxml->tonart)
  ;; Staff text in the score is tonart s-exprs (e.g. `(voice@ [three]
  ;; (set (channel 2)))`).  `musicxml->tonart` detaches those directions
  ;; but stops there, so on their own they sit inert.  `interpret-directions`
  ;; reads each one into art; `do-set` turns every `set` into an interval
  ;; running from where it sits to the next reset (or the end), so a note
  ;; picks up whichever channel was last set before it.
  (interpret-directions)
  (do-set))
