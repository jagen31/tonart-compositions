#lang racket
(require tonart)
(provide (all-defined-out))

(define-art widor-1 
  (load-musicxml "compositions/widor/five-one.musicxml" [right left pedal right-2 left-2])
  (musicxml->tonart))
