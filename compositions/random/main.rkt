#lang racket

(require tonart
         "../lilypond/lilypond.rkt"
         "../lilypond/arm-diagram.rkt"
         "../dance/dance-art.rkt"
         "induction.rkt")

(define-art induction-dance
  (seq
   ;; facings: rotate clockwise through t→r→a→l, then snap back to
   ;; front for the closing pose.
   (facings t   t   r   a   l   t)
   (arm-diagrams
    [1 7]
    [5 11]
    [1 7]
    [11 5]
    [11 5]
    [1 11])))

(define out
  (build-path (path-only (variable-reference->module-source
                          (#%variable-reference)))
              "induction.ly"))

(call-with-output-file out #:exists 'replace
  (λ (p) (display (realize (music-lilypond-realizer #:title "In'duction")
                           theme
                           (dilate 1/4)
                           (i@ 0 (key d 0 major))
                           ;; attach the dance to voice [one] (the
                           ;; soprano/melody).  after dilate 1/4 the
                           ;; piece is in tonart-units where 1 quarter
                           ;; = 1 unit, so [0 8] covers the first 8
                           ;; quarters (= m1 + m2).  uniform-rhythm 1
                           ;; gives every frame a single quarter slot.
                           (voice@ [one]
                             (i@ [0 8]
                               induction-dance
                               (rewrite-in-seq (arm-diagram->full-arm-diagram)
                                               (delete facing))
                               (rhythm 2 2 1 1 1 1)
                               (apply-rhythm)))
                           (arm-diagrams->images "compositions/random/resources")
                           (voice-order [one two])
                           (voice@ [two] (i@ 0 (clef bass)))
                           (voice@ [one]
                             (lyrics "I" "like"
                                     "in" "--" "duc" "--" "tion,"
                                     "so" "please" "ac" "--" "cept"
                                     "this"
                                     "in" "--" "tro" "--" "duc" "--" "tion!"))
                           ;; figured bass for voice two — one figure
                           ;; per bass note, in order.  use "" for a
                           ;; blank slot, "6" for a single figure,
                           ;; "6 4" for stacked figures.
                           ;;
                           ;; m1: B3   G#3  A3    G3
                           ;; m2: F#3  G3   A3    A2  D3
                           (voice@ [two]
                             (figured-bass ""    "6"  "6 4" "4 2"
                                           "6"   ""   "6 4" "7"
                                           ""))) p)))

(printf ";; wrote ~a\n" out)
