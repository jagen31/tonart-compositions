#lang racket

;; Fourth dance -- three flutes and a bassoon.
;;
;; `load-musicxml` binds voices to parts BY POSITION, and MuseScore's part
;; names are unreliable here (it kept "Flute 3" on the 2nd staff and
;; "Flute 2" on the 3rd after a reorder), so we name by position: staff 2
;; is flute2, staff 3 is flute3.
;;
;; Same load chain as the others: `musicxml->tonart` detaches the staff
;; text as `direction`s, `interpret-directions` reads each into art, and
;; `do-set` expands any `set`s in the score.

(require tonart)
(provide dance4)

(define-art dance4
  (load-musicxml "scores/dance4.musicxml" [flute1 flute2 flute3 bassoon])
  (musicxml->tonart)
  (interpret-directions)
  (do-set))
