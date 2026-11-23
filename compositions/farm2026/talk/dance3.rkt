#lang racket

;; Third dance -- two flutes and a bassoon.
;;
;; Same load chain as the others: `musicxml->tonart` detaches the staff
;; text as `direction`s, `interpret-directions` reads each into art, and
;; `do-set` expands any `set`s in the score.

(require tonart)
(provide dance3)

(define-art dance3
  (load-musicxml "scores/dance3.musicxml" [flute1 flute2 bassoon])
  (musicxml->tonart)
  (interpret-directions)
  (do-set))
