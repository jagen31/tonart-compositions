#lang racket
(require tonart (prefix-in a: "vivaldi.rkt") (prefix-in e: "vivaldi-e.rkt"))

(define-art vivaldi
  (seq (ix-- (music a:part-a) (music a:part-b))) 
  (inline-music-seq))

(define-art vivaldi-e
  (seq (ix-- (music e:theme)))
  (inline-music-seq))