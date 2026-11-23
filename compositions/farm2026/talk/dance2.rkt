#lang racket

;; Second dance of the concert.  Four parts, in score order: four flutes.
;;
;; Same load chain as dance1.rkt: `musicxml->tonart` detaches the staff
;; text as `direction`s but stops there, so `interpret-directions` reads
;; each one into art and `do-set` expands any `set`s in the score.

(require tonart)
(provide dance2)

(define-art dance2
  (load-musicxml "scores/dance2.musicxml" [flute1 flute2 flute3 flute4])
  (musicxml->tonart)
  (interpret-directions)
  (do-set))
