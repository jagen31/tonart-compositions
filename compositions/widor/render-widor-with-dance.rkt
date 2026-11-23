#lang racket

;; Render widor-1 with dance-2 frames hung above the `right` voice.
;;
;; widor-1's musicxml uses divisions=2, so 1 tonart unit = 1 eighth and
;; 2 tonart units = 1 quarter.  We give every dance frame a duration
;; of 2 tonart units via apply-rhythm so figures land on quarter beats.

(require tonart "main.rkt"
         "../dance/dance-art.rkt"
         "../lilypond/lilypond.rkt"
         "../lilypond/arm-diagram.rkt"
         "../lilypond/voice-ops.rkt")

(define-art dance-2
  (seq
   (facings t t t t a a
            l t r t t
            t l l l t t t
            l l t t l
            t l t t t
            l l l l l)
   (arm-diagrams
    [3 9] [7 7] [3 9] [3 12] [9 12] [9 3]
    [8 7] [4 9] [7 8] [6 4]  [5 7]
    [7 5] [3 6] [6 6] [6 6]  [3 9]  [3 9] [3 9]
    [3 3] [3 6] [9 9] [3 3]  [6 6]
    [6 6] [6 6] [3 9] [3 9]  [12 3]
    [6 6] [6 6] [6 6] [6 6]  [3 9])))

(define-art widor-with-dance
  widor-1

  ;; collapse musicxml's split stems
  (merge-voices right-2 right)
  (merge-voices left-2 left)

  (delete music-rest)

  ;; left + pedal are bass clef; right defaults to treble.
  (voice@ (pedal) (i@ 0 (clef bass)))

  ;; 33 frames * 2 tonart units = 66 units = 33 quarter notes.
  ;; merge facing into arm-diagram first so apply-rhythm sees one item
  ;; per frame (otherwise it'd see 33 facings + 33 arm-diagrams = 66
  ;; items and only the first 33 would get a slot).
  (voice@ (pedal)
    (i@ [0 66]
      dance-2
      (rewrite-in-seq (arm-diagram->full-arm-diagram) (delete facing))
      (uniform-rhythm 2)
      (apply-rhythm)))

  (arm-diagrams->images "compositions/widor/resources" "resources"))

(define out
  (build-path (path-only (variable-reference->module-source
                          (#%variable-reference)))
              "widor-with-dance.ly"))

(call-with-output-file out #:exists 'replace
  (λ (p) (display (realize (music-lilypond-realizer #:title "Widor with Dance"
                                                    #:beat 2)
                           widor-with-dance
                           (pickup 1)
                           (voice-order [right left pedal])
                           (i@ [10 10] (line-break))
                           (i@ [66 66] (line-break))
                           (i@ [0 64] (zoom))) p)))

(printf ";; wrote ~a\n" out)
