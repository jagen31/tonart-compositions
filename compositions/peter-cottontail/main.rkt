#lang racket
(require tonart)

(define-art mr-pc
  (load-musicxml "compositions/peter-cottontail/peter-cottontail.musicxml" [soprano])
  (musicxml->tonart))
