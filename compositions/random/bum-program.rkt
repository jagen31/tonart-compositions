#lang racket

;; bum.musicxml as a single-section strudel concert program.
;; Bassoon line plus a short looping arm-diagram dance dropped into
;; the bassoon voice.  Wrapped in an `art-section` so the
;; program-strudel realizer's section/gain/scene scaffolding lights
;; up around it.

(require (except-in tonart direction transpose-octave)
         "scores/bum.rkt"                    ; provides `theme`
         "../dance/dance-art.rkt"            ; facings, arm-diagrams (plural)
         "../lilypond/arm-diagram.rkt"       ; arm-diagram->full-arm-diagram
         (except-in "../scribble/scribble.rkt" insert)
         racket/runtime-path
         (only-in racket/list add-between)
         (prefix-in im: 2htdp/image))

(provide (all-defined-out))

;; ──────────────────────────────────────────────────────────────────
;; Brick wall — procedurally drawn with 2htdp/image and dropped into
;; the printed program as a stage-set graphic alongside the bassoon
;; score.  Two row templates (full bricks, then half-brick + full
;; bricks + half-brick offset) get stacked with thin mortar lines
;; between, and the result is persisted once to resources/brick-
;; wall.png so the scribble realizer's `(image …)` art-object can
;; pick it up at render time.  `define-runtime-path` resolves the
;; on-disk location relative to *this file*, not whatever cwd
;; racket was invoked from, which keeps it working from the
;; project root and from inside an editor's "run this file"
;; equally well.
;; ──────────────────────────────────────────────────────────────────
(define-runtime-path brick-wall-png "resources/brick-wall.png")

(define brick-wall
  (let* ([cols      5]
         [rows      5]
         [bw        120]
         [bh        40]
         [brick-col (im:color 178 34 34)]
         [mortar    'white]
         [brick     (im:rectangle bw bh 'solid brick-col)]
         [half      (im:rectangle (/ bw 2) bh 'solid brick-col)]
         [v-mortar  (im:rectangle 4 bh 'solid mortar)]
         [even-row  (apply im:beside
                           (add-between (build-list cols (λ _ brick))
                                        v-mortar))]
         ;; offset row: half-brick at each edge so the staggered
         ;; pattern reads as a normal running-bond wall rather than
         ;; a misaligned overhang.  quasiquote+splice instead of
         ;; `append` because tonart shadows `append` with its own
         ;; art-rewriter (for appending art-sections).
         [odd-row   (apply im:beside
                           `(,half ,v-mortar
                             ,@(add-between (build-list (- cols 1)
                                                        (λ _ brick))
                                            v-mortar)
                             ,v-mortar ,half))]
         [h-mortar  (im:rectangle (im:image-width even-row) 4
                                  'solid mortar)])
    (apply im:above
           (add-between
            (for/list ([i (in-range rows)])
              (if (even? i) even-row odd-row))
            h-mortar))))

;; Repaint on every module load: the wall is a pure function of the
;; `let*` above, so any tweak (brick size, mortar color, row count)
;; should naturally surface in the printed program without a manual
;; cache-bust.  PNG write is cheap (~ms).
(make-directory* (path-only brick-wall-png))
(im:save-image brick-wall (path->string brick-wall-png))

;; 8-pose sample dance.  `facings` parallels `arm-diagrams`: each
;; pose is tagged with the direction the dancer faces (t=towards,
;; a=away, l=left, r=right) and an [L R] arm-clock position (clock
;; numbers 1..12, 6=arm at side).  The two sequences zip in source
;; order; both are length 8 so every arm pose has a facing.
(define-art dance
  (seq
   (facings t t t r t t l t)
   (arm-diagrams
    [6 6] [9 3] [3 9] [10 4] [6 6] [4 8] [8 4] [12 12])))

(define-art program-score
  (@ [(art-section bum)]
    (art-title "Bum")
    ;; ix-- assigns sequential indices to its children so the
    ;; scribble realizer lays them out in source order (without it
    ;; the items in this @ block come out in whatever order the
    ;; context happens to enumerate them — which is how we ended up
    ;; with the brick wall printed ABOVE the score).
    (ix--
      (music
        theme
        ;; bum.musicxml is divisions=4 (1 raw unit = 16th), so an
        ;; 8-pose dance with `uniform-rhythm 4` covers 8 × 4 = 32
        ;; raw units = 8 quarters = 2 measures.  The strudel realizer
        ;; reads the dance frames straight through and derives `cycle`
        ;; from their span, so this 8-pose dance loops every 8 beats
        ;; while the song cycles through it ~4×.  Extend the dance
        ;; here (or unroll a longer one with `loop` / inline copies)
        ;; if you want a longer parade — the realizer will derive a
        ;; larger `cycle` to match.
        (voice@ (bassoon)
          (i@ [0 32]
            dance
            (rewrite-in-seq (arm-diagram->full-arm-diagram) (delete facing))
            (uniform-rhythm 4)
            (apply-rhythm)))
        (arm-diagrams->images "compositions/random/resources"))
      (image "resources/brick-wall.png"))))

(define-art program-colors
  (@ [(art-section bum)]
    (bg "rosybrown")))
