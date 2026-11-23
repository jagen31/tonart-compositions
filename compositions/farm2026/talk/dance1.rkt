#lang racket

;; First dance -- melody (flute) + bass (bassoon), loaded from musicxml.
;;
;; Same load chain as the others: `musicxml->tonart` detaches the staff
;; text as `direction`s, `interpret-directions` reads each into art, and
;; `do-set` expands the `set`s (the score names a region `theme`).

(require tonart)
(provide dance1)

(define-art dance1
  (load-musicxml "scores/dance1.musicxml" [flute1 bassoon])
  (musicxml->tonart)
  (interpret-directions)
  (do-set))
