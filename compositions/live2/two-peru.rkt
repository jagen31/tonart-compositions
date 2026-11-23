#lang racket

;; The `two-peru` concert program.  Lifted out of `main.rkt` so it
;; can be required from both the strudel realize path (main.rkt) and
;; the scribble PDF (two-peru.scrbl) without duplicating the score.

(require tonart
         (except-in "../scribble/scribble.rkt" transpose-octave sa)
         "../dance/dance-art.rkt"
         "../lilypond/arm-diagram.rkt"
         "fast.rkt"
         "hard.rkt")
(provide (all-defined-out))

;; 16-pose dances for the `fast` section's `drop` score.  Two
;; variants: `peru-dance-a` (the original) and `peru-dance-b` (a
;; later remix with consistent forward facing).  Both are 16 poses
;; over 4 measures of 4/4 (= 16 beats), one per beat.  Arms are
;; clock-hour positions [L R] (12 = up, 6 = at side, 3 = out right,
;; 9 = out left).  facings: t/a/l/r = towards/away/left/right (the
;; audience).
;;
;; In the live-coding strudel pattern they're addressable via
;; `two_peru_fast_dance({ variant: 'a' })` (or `'b'`), so the
;; performer can flip choreography between cycles without re-realizing
;; the racket source.  Both dance variants are tagged in the music
;; block with `name@`; the strudel realizer reads the `name`
;; coordinate on each pose and renders one playback strip PNG per
;; variant.
;;
;; choreographic arc roughly tracks the lyric phrases:
;;   beats  1- 4: "one two one two" — bouncy counting
;;   beats  5- 8: "one two peru" + intro
;;   beats  9-12: "higher than machu picchu" — peak gestures
;;   beats 13-16: chorus + finale bow
(define-art peru-dance-a
  (seq
    (facings t t t t  t t t t  l l t t  t t t t)
    (arm-diagrams
      [9 3]     [1 7]    [9 3]    [5 11]      ; one two one two
      [6 4.5]   [7.5 6]  [12 1.5] [10.5 12]   ; (rest) peru — settle
      [5 11]    [9 6]    [3 6]    [6 12]      ; higher machu picchu
      [10.5 12] [12 1.5] [7.5 6]  [6 4.5])))  ; come-on / bow

(define-art peru-dance-b
  (seq
   (facings t t t t  t t t t  t t t t  t t t t)
   (arm-diagrams
    [3 9]     [1 7]      [3 9]      [5 11]       ; one two one two
    [7.5 4.5] [4.5 7.5]  [10.5 1.5] [1.5 10.5]   ; (rest) peru — settle
    [5 11]    [6 9]      [3 6]      [6 12]       ; higher machu picchu
    [10.5 1.5] [1.5 10.5]   [7.5 4.5] [4.5 7.5]))) ; come-on / bow

(define-art program
  (@ [(art-section two-peru)]
    (@ [(art-section middle)]
      (ix-- (music middle)
            (image "graphics/peru.jpg")))
    (@ [(art-section fast)]
      (ix--
        (music drop
          ;; lyrics get attached one-per-note to voice `one` in
          ;; source order; ~40 syllables cover the first 40 notes
          ;; of `drop`, the rest play instrumental.  "higher" stays
          ;; one syllable, "magic" stretches to three (ma-gi-ic) per
          ;; the user's melodic intent.
          (voice@ (one)
            (lyrics
              "one" "two" "one" "two" "one" "two" "pe" "ru"
              "got" "me" "higher" "than" "ma" "chu" "pic" "chu"
              "come" "on" "ba" "by" "come" "on" "ba" "by"
              "come" "on" "let's" "dance"
              "I'll" "bring" "the" "mu" "sic" "if" "you" "bring"
              "the" "ma" "gi" "ic"))
          ;; spread the 16 dance poses uniformly over the first 4
          ;; measures of `drop` (= 16 beats × 12 raw units / beat =
          ;; 192 raw units, matching fast.musicxml's divisions=12).
          ;; `uniform-rhythm 12` slots one pose per 12 raw units =
          ;; one pose per quarter-note beat.  `arm-diagram->full-arm-
          ;; diagram` folds each pose's surrounding `(facing …)` into
          ;; the pose itself so the lilypond renderer knows how to
          ;; orient the dancer; then `arm-diagrams->images` writes
          ;; each unique (L R facing) triple to an .eps on disk and
          ;; rewrites the dance into `(image …)` overlays that hang
          ;; above the score's notes.
          ;;
          ;; Each variant gets its own `name@` scope so the per-
          ;; variant `rewrite-in-seq` / `apply-rhythm` see only their
          ;; own seq+rhythm (mapping rewriters in art match on
          ;; surrounding ctxt, so an `(name@ a …)`-scoped apply-rhythm
          ;; only fires on the `(name a)`-tagged seq).  The
          ;; arm-diagrams emitted by each variant carry the
          ;; `(name a)` / `(name b)` coord through `arm-diagrams->
          ;; images`, so the strudel realizer can group the resulting
          ;; `(image …)` exprs back into per-variant playback strips.
          (voice@ (one)
            (i@ [0 192]
              (name@ a
                peru-dance-a
                (rewrite-in-seq (arm-diagram->full-arm-diagram) (delete facing))
                (uniform-rhythm 12)
                (apply-rhythm))
              (name@ b
                peru-dance-b
                (rewrite-in-seq (arm-diagram->full-arm-diagram) (delete facing))
                (uniform-rhythm 12)
                (apply-rhythm))))
          ;; The last three notes of `drop` (B/Bb/A at raw musicxml
          ;; positions 180–192 = the final beat of m. 4) are a 3:2
          ;; triplet in the source.  Tonart's musicxml loader drops
          ;; `<time-modification>` info, so by the time the lilypond
          ;; realizer sees them they're just three 1/3-quarter
          ;; durations — and absent a hint `duration->lily` resolves
          ;; them to `16~64~64` tied subdivisions instead of three
          ;; clean eighth notes.  Pinning a `(triplet)` over the run
          ;; tells the lilypond realizer to wrap them in
          ;; `\tuplet 3/2 { … }` (which scales each note's rendered
          ;; duration up by 3/2 so it lands on `8`), restoring the
          ;; "3"-bracketed eighth-note look on the page.
          (i@ [180 192] (triplet))
          (arm-diagrams->images "resources"))
        (image "graphics/porque.jpeg")))
    ;; `hard` section: 5-voice flute quartet+1 imported straight
    ;; from hard.musicxml's `theme` block.  No image, no dance —
    ;; the strudel realizer happily renders sections with just
    ;; music (each part becomes `two_peru_hard_<flutei>` and the
    ;; scene falls back to a plain solid background).
    (@ [(art-section hard)]
      (ix-- (music theme)))))
