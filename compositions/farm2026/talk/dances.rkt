#lang racket

;; A concert of dances -- part of the talk.  Starts with one; add a
;; `(require "danceN.rkt")` and another `(@ [(art-section dance-N)] …)`
;; section per dance.
;;
;; Preview it like the rest of the talk: open in DrRacket, Show Realizer
;; Preview.  Scribble draws the score with the dancer's poses over it;
;; Play uses `program-chuck` (the dance itself is silent -- arm diagrams
;; make no sound).

(require (except-in tonart direction transpose-octave)
         ;; art-title / art-section / bg and the scribble rendering
         (except-in "../../scribble/scribble.rkt" insert)
         ;; dance vocabulary: facing, arm-diagram, arm-diagrams->images.
         "../../lilypond/arm-diagram.rkt"
         ;; `(strudel "…")` — raw strudel dropped into a section's scene.
         (only-in "../../strudel/program-strudel.rkt" strudel)
         "dance1.rkt"
         "dance2.rkt"
         "dance3.rkt"
         "dance4.rkt")

(provide program program-scribble program-strudel program-chuck program-title)

(define program-title "4 Dances for FARM")

(define-art program
  (ix--
  ;; Dance I (was Dance IV): melody + bass, a looped hop, and the beats.
  (@ [(art-section dance-1)]
     (ix--
      (art-title "Check Check")
      (music
       dance1
       (dilate 1/4)
       ;; lyrics ride the flute1 melody, one syllable per note (20 = 20).
       (voice@ [flute1]
         (lyrics "check" "check" "check" "one" "two" "three" "check" "check" "one" "two"
                 "check" "check" "check" "one" "two" "three" "check" "check" "one" "two"))
       (voice@ [flute1]
         (i@ [0 16]
             (loop 4
                   (-- [1 (arm-diagram 7.5 7.5) (facing towards)]
                       [1  (arm-diagram 4.5 4.5) (facing towards)]
                       [1 (arm-diagram 7.5 4.5) (facing towards)]
                       [1  (arm-diagram 4.5 7.5) (facing towards)]))))
       (expand-loop))
      (strudel #<<STRUDEL
stack(
  "bd:3 bd:3 bd:3 [bd:3 bd:3]".s().shape(0.7).room(0.4).slow(4).clip(0.3).gain(3),
  "hh:2 hh:2 hh:2 hh:2".s())
STRUDEL
)))

  (@ [(art-section dance-2)]
     (ix--
      (art-title "Back Home Again")
      (music
       dance2
       (dilate 1/2)
       ;; "Back Home Again in Indiana" (1917, public domain), through
       ;; "for me" -- 33 syllables, one per flute1 note (33 = 33).
       (voice@ [flute1]
         (lyrics "gain" "in" "In" "di" "an" "a"
                 "and" "it" "seems" "that" "I" "can" "see"
                 "the" "gleam" "ing" "can" "dle" "light"
                 "still" "shin" "ing" "bright"
                 "through" "the" "syc" "a" "mores" "for" "me"
                 "Back" "home" "a"))
       (voice@ [flute1]
         (i@ 0 (arm-diagram 6 6) (facing towards))    
         (i@ 3 (arm-diagram 6 10.5) (facing towards))   
         (i@ 4 (arm-diagram 1.5 10.5) (facing towards))
         (i@ 8 (arm-diagram 6 6) (facing towards))
         (i@ 10 (arm-diagram 9 6) (facing left))
         (i@ 12 (arm-diagram 3 6) (facing towards))
         (i@ 15 (arm-diagram 3.25 3) (facing right))
         (i@ 16 (arm-diagram 2 3) (facing right))
         (i@ 17 (arm-diagram 2 12) (facing right))
         (i@ 20 (arm-diagram 10 12) (facing left))
         (i@ 21 (arm-diagram 10 9) (facing left))
         (i@ 24 (arm-diagram 9 8.75) (facing left))
         (i@ 25 (arm-diagram 3 9) (facing towards))
         (i@ 27 (arm-diagram 6 9) (facing towards))
         (i@ 28 (arm-diagram 6 6) (facing towards))
         (i@ 31 (arm-diagram 7.5 4.5) (facing towards))))))

  (@ [(art-section dance-3)]
     (ix--
      (art-title "Boston Shuffle")
      (music
       dance3
       (dilate 1/4)
       (voice@ [flute1]
         (-- [1 (arm-diagram 8 10) (facing left)]
             [1 (arm-diagram 10 8) (facing left)]
             [1 (arm-diagram 8 10) (facing left)]
             [1 (arm-diagram 10 8) (facing left)]
             [1 (arm-diagram 4 2) (facing right)]
             [1 (arm-diagram 2 4) (facing right)]
             [1 (arm-diagram 4 2) (facing right)]
             [1 (arm-diagram 2 4) (facing right)]
             [3/2 (arm-diagram 6 6) (facing towards)]
             [3/2 (arm-diagram 4 8) (facing towards)]
             [1 (arm-diagram 2 10) (facing towards)]
             [3/2 (arm-diagram 12 12) (facing towards)]
             [3/2 (arm-diagram 10 2) (facing towards)]
             [1 (arm-diagram 8 4) (facing towards)]
             [2 (arm-diagram 6 6) (facing towards)]
             [2 (arm-diagram 4.5 7.5) (facing towards)]
             [2 (arm-diagram 3 9) (facing towards)]
             [2 (arm-diagram 1.5 10.5) (facing towards)]
             [4 (arm-diagram 12 12) (facing towards)]
             [1 (arm-diagram 12 12) (facing left)]
             [1 (arm-diagram 12 12) (facing away)]
             [1 (arm-diagram 12 12) (facing right)]
             [1 (arm-diagram 12 12) (facing towards)]
             ))
      (strudel #<<STRUDEL
       stack("bd:3 ~ bd:2 ~".s().bank("TR909").slow(2).shape(0.2).gain(0.6),
         "~ sd:3 sd:2 sd:1".s().bank("TR909").slow(2).shape(0.2).gain(0.7)
STRUDEL
               ))))

  (@ [(art-section dance-4)]
     (ix--
      (art-title "Fleeting Feelings")
      (music
       dance4
       (dilate 1/4)
       ;; Dancer A, over the flute1 staff.
       (voice@ [flute1]
         (-- [3 (arm-diagram 6 6) (facing towards)]
             [3  (arm-diagram 12 12) (facing towards)]
             [3 (arm-diagram 3 9) (facing towards)]
             [6  (arm-diagram 6 6) (facing towards)]
             [6  (arm-diagram 1 4) (facing right)]
             [6 (arm-diagram 3 12) (facing right)]
             [6 (arm-diagram 7 3) (facing right)]
             [6 (arm-diagram 6 6) (facing right)]))
       (voice@ [flute2]
         (-- [3 (arm-diagram 6 6) (facing towards)]
             [3 (arm-diagram 6 6) (facing towards)]
             [3 (arm-diagram 12 12) (facing towards)]
             [3 (arm-diagram 3 9) (facing towards)]
             [6 (arm-diagram 6 6) (facing towards)]
             [6 (arm-diagram 8 11) (facing left)]
             [6 (arm-diagram 12 9) (facing left)]
             [6 (arm-diagram 9 5) (facing left)])))))))

;; Scribble-only: turn the dancer's arm diagrams into EPS figures the
;; lilypond realizer hangs above the staff.  Written to ./resources with
;; absolute refs (cwd is this file's dir), same as the talk's finale.
(define-art program-scribble
  program
  (rewrite-in-music
   ;; staves top-to-bottom, score order: flutes first, bassoon last.
   ;; Lists every voice across both dances; a dance just omits the ones
   ;; it doesn't use.
   (voice-order [flute1 flute2 flute3 flute4 bassoon])
   (voice@ [bassoon] (clef bass))
   (voice@ [flute4] (clef bass))
   (arm-diagrams->images "resources")))

;; Strudel-only: play every part on a saw oscillator instead of the
;; realizer's default square.
(define-art program-strudel
  program

  ;; NOTE jagen31 sigh -- per-dance synths, following the content to its
  ;; new number after the reorder.
  (@ [(art-section dance-1)]
     (rewrite-in-music
      (dilate 4)
      (voice@ [flute1] (instrument "supersaw"))
      (voice@ [bassoon] (instrument "supersaw"))))

  (@ [(art-section dance-2)]
     (rewrite-in-music
      (dilate 2)
      (instrument "supersaw")))

  (@ [(art-section dance-3)]
     (rewrite-in-music
      (dilate 4)
      (instrument "supersaw")))

  (@ [(art-section dance-4)]
     (rewrite-in-music
      (dilate 4)
      (voice@ [flute1] (instrument "triangle"))
      (voice@ [flute2] (instrument "sine"))
      (instrument "sine"))))

;; ChucK-only: give each part a channel so the player has something to
;; route.  Covers both dances -- dance1 (two flutes + bassoon) and dance2
;; (four flutes); a voice a given dance doesn't have is simply a no-op
;; there.  Without a channel a note drops silently on the MIDI path.
(define-art program-chuck
  program
  (rewrite-in-music
   (voice@ [flute1]  (channel 1))
   (voice@ [flute2]  (channel 2))
   (voice@ [flute3]  (channel 3))
   (voice@ [flute4]  (channel 9))
   (voice@ [bassoon] (channel 9)))

  ;; NOTE jagen31 sigh
  (@ [(art-section dance-1)]
     (rewrite-in-music
      (dilate 4)))
  
  (@ [(art-section dance-2)]
     (rewrite-in-music
      (dilate 2)))

  (@ [(art-section dance-3)]
     (rewrite-in-music
      (dilate 4)))

  (@ [(art-section dance-4)]
     (rewrite-in-music
      (dilate 4))))
