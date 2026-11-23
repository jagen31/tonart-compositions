#lang racket

;; Baroque Beats Master — dance source.
;;
;; Just the dance choreography; the rest of the strudel file
;; (wavetable presets, hydra scenes, etc.) is hand-written in
;; `main.strudel`.  `gen-dance.rkt` realizes this to strudel
;; and we splice the resulting `bbm_dance` fn (+ its guitarHero
;; scaffolding) into main.strudel between AUTOGEN markers.
;;
;; Choreography rides the damned.jpg vibe — 14 poses of
;; anguish / supplication / falling / grasping over 21 beats.
;; Arm positions are clock hours [L R]:  12=up, 6=down, 3=out-
;; right, 9=out-left; fractional values (e.g. 10.5) give in-
;; between hours.  Facings: t=towards, a=away, l=left, r=right.

(require tonart
         (except-in "../scribble/scribble.rkt" transpose-octave sa)
         "../dance/dance-art.rkt"
         "../lilypond/arm-diagram.rkt")
(provide (all-defined-out))

(define-art bbm-dance
  (seq
    (facings l t r   r t l    a   r a l  l a r  t)
    (arm-diagrams
      ;; group 1
      [7.5 10.5] [10.5 1.5] [4.5 1.5]
      [1.5 4.5]  [10.5 1.5] [10.5 7.5]
      [4.5 7.5]

      ;; group 2
      [4.5 1.5]  [1.5 10.5] [7.5 10.5]
      [10.5 7.5]  [1.5 10.5] [1.5 4.5]
      [7.5 4.5])))

;; Minimal music block: no notes, just the dance riding a
;; 16-beat / 192-raw-unit timeline.  `uniform-rhythm 12` slots
;; one pose per 12 raw units (= one pose per beat), and
;; `arm-diagrams->images` writes each unique (L R facing)
;; triple to disk as an .eps + the pipeline picks them up as
;; `(image …)` art objects for the strudel realizer.
(define-art program
  (@ [(art-section bbm)]
    (ix--
      (music
        ;; divisions=12 means "1 quarter = 12 raw units", so the
        ;; 252-unit interval below is 21 beats (252 ÷ 12).  Without
        ;; this the strudel realizer would default divisions to 1
        ;; and blow the dance-strip PNG up to 70k+ pixels wide
        ;; (one pixel per raw unit) which crashes save-image.
        ;;
        ;; NOTE: we intentionally avoid `(dilate N)` — it rewrites
        ;; everything inside its scope, including the `(divisions 12)`
        ;; sibling, silently reverting the section's divisions to 1
        ;; and re-triggering the 70k-pixel strip crash.  Instead we
        ;; author the rhythm directly in raw units (beat-count × 12).
        (divisions 12)
        (voice@ (one)
          ;; Two variants of the SAME choreography (bbm-dance) —
          ;; each `name@` re-applies bbm-dance with a different
          ;; rhythm.  No copy-paste of poses, just the rhythm
          ;; differs.  Callers pick with `bbm_dance({variant:'…'})`;
          ;; the FIRST variant listed is the default (used by
          ;; `bbm_dance()` with no opts).
          ;;
          ;; Both variants live in the SAME music block so they
          ;; share `divisions=12` and the pose-image side-effects
          ;; from `arm-diagrams->images` below.
          ;;
          ;; Rhythm values are in raw units (beat-count × 12).
          ;; Sum must equal the enclosing interval length,
          ;; otherwise the last pose gets a negative dur.
          (i@ [0 252]
            (name@ default
              bbm-dance
              (rewrite-in-seq (arm-diagram->full-arm-diagram) (delete facing))
              ;; 14 poses over 21 beats:
              ;;   group 1: 1 1 2 | 1 1 2 | 2      (10 beats)
              ;;   group 2: 1 1 2 | 1 1 2 | 3      (11 beats)
              (rhythm 12 12 24 12 12 24 24 12 12 24 12 12 24 36)
              (apply-rhythm)))
          (i@ [0 252]
            (name@ wide
              bbm-dance
              (rewrite-in-seq (arm-diagram->full-arm-diagram) (delete facing))
              ;; Same 14 poses, same 21-beat total — but shift 2
              ;; beats from the final pose into the group-1 tail:
              ;; the 7th pose (`[4.5 7.5]`) holds for 4 beats
              ;; instead of 2 (inserting a pause between groups),
              ;; and the last pose (`[7.5 4.5]`) shortens from 3
              ;; beats to 1 to compensate.
              ;;   group 1: 1 1 2 | 1 1 2 | 4      (12 beats)
              ;;   group 2: 1 1 2 | 1 1 2 | 1      ( 9 beats)
              (rhythm 12 12 24 12 12 24 48 12 12 24 12 12 24 12)
              (apply-rhythm))))
        (arm-diagrams->images "resources")))))
