#lang racket

;; Widor's 5th Symphony, mvt V (excerpt) — strudel concert program.
;; One section (`widor`) carrying the organ score from
;; `compositions/widor/five-one.musicxml` together with the 33-frame
;; dance from `render-widor-with-dance.rkt`, ready for the
;; program-strudel realizer.

(require (except-in tonart direction transpose-octave)
         "main.rkt"                          ; widor-1
         "../dance/dance-art.rkt"            ; facings, arm-diagrams (plural macros)
         "../lilypond/arm-diagram.rkt"       ; arm-diagram->full-arm-diagram
         "../lilypond/voice-ops.rkt"         ; merge-voices
         (except-in "../scribble/scribble.rkt" insert))

(provide (all-defined-out))

;; Same 33-frame dance used in `render-widor-with-dance.rkt`.  Each
;; entry is one quarter beat; in lilypond/strudel below the seq is
;; spread over 66 musicxml units (= 33 quarters, since the widor
;; musicxml uses divisions=2).
(define-art dance-2
  (seq
   (facings t t t t a a
            l t r t t
            t r r r t t
            l l t t r
            a l t t
            l l r r r 
            t)
   (arm-diagrams
    [3 9] [7 7] [3 9] [3 12] [9 12] [9 3]
    [8 7] [4 9] [7 8] [6 4]  [5 7]
    [7 5] [3 6] [3.5 2.5] [2 1]  [10 11]  [12 3] 
    [5 8] [12 6] [3 9] [6 12] [7.5 3]  
    [8 4] [10.5 3] [1.5 7.5] [3 9] 
    [6 12]  [10.5 7.5] [3 6] [6 3] [3 6] 
    [5 7])))

;; The widor music plus the dance, assembled the same way as
;; `widor-with-dance` in render-widor-with-dance.rkt: collapse
;; musicxml's split stems, strip rests, then drop the dance into
;; the pedal voice (rewritten so each pose is a full-arm-diagram
;; tagged with its facing).
(define-art widor-program-music
  widor-1

  (merge-voices right-2 right)
  (merge-voices left-2 left)

  (delete music-rest)

  ;; 33 frames × 2 musicxml units (= 1 quarter at divisions=2)
  ;; = 66 units of dance riding on top of the pedal voice.
  (voice@ (pedal)
    (i@ [0 64]
      dance-2
      (rewrite-in-seq (arm-diagram->full-arm-diagram) (delete facing))
      (uniform-rhythm 2)
      (apply-rhythm))))

;; Single-section concert program.  Wrap the assembled music + dance
;; in a `(music …)` block so the program-strudel realizer recognizes
;; it as a section to render.
(define-art program-score
  (@ [(art-section widor)]
    (art-title "Widor's 5th Symphony, V")
    (script
      (stage-direction
        "Cat plays the toccata on the organ; the rest of the troupe dances along."))
    (music widor-program-music)))

;; Background color for the strudel scene — a deep cathedral blue.
(define-art program-colors
  (@ [(art-section widor)]
    (bg "midnightblue")))
