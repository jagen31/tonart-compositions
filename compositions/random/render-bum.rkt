#lang racket

;; Render bum.musicxml + sample dance to lilypond and run lilypond
;; to produce bum.pdf.  The dance art object and pipeline are kept
;; in sync with bum-program.rkt's (so the printed score matches
;; what the strudel realizer emits): 8 arm-diagrams over 32
;; musicxml units (= 8 quarters, since bum's musicxml uses
;; divisions=4).
;;
;; Run with `racket compositions/random/render-bum.rkt`; outputs
;; `bum.ly`, then `lilypond` emits `bum.pdf` alongside it.

(require tonart
         "scores/bum.rkt"                    ; provides `theme`
         "../dance/dance-art.rkt"
         "../lilypond/lilypond.rkt"
         "../lilypond/arm-diagram.rkt")

(define-art dance
  (seq
   (facings t t t r
            a a l t)
   (arm-diagrams
    [6 6] [9 3] [3 9] [10 4]
    [6 6] [4 8] [8 4] [12 12])))

(define-art bum-with-dance
  theme

  ;; 8 frames * 4 musicxml units (= 1 quarter at divisions=4)
  ;; = 32 units of dance riding on top of the bassoon voice's
  ;; first 8 quarters.  Merge facing into arm-diagram first so
  ;; apply-rhythm sees one item per frame.
  (voice@ (bassoon)
    (i@ [0 32]
      dance
      (rewrite-in-seq (arm-diagram->full-arm-diagram) (delete facing))
      (uniform-rhythm 4)
      (apply-rhythm)))

  ;; Renders each unique pose PNG into `<dir>` on disk and
  ;; rewrites every `(full-arm-diagram …)` to a lilypond
  ;; `(image "<dir>/<file>")` so the .ly engraves the figure
  ;; above the note.
  (arm-diagrams->images "compositions/random/resources"))

(define here
  (path-only (variable-reference->module-source (#%variable-reference))))

(define out (build-path here "bum.ly"))

(call-with-output-file out #:exists 'replace
  (λ (p) (display (realize (music-lilypond-realizer #:title "Bum"
                                                    #:beat 4)
                           bum-with-dance) p)))

(printf ";; wrote ~a\n" out)

;; Invoke lilypond on the freshly-written .ly so the user gets a
;; PDF directly.  Use `-o` to keep the output basename and let
;; lilypond pick the .pdf suffix.  `parameterize` cwd to `here`
;; so the resources/ relative paths resolve from the
;; compositions/random/ dir.
(parameterize ([current-directory here])
  (define exit-code
    (system*/exit-code (find-executable-path "lilypond")
                       "-o" "bum"
                       "bum.ly"))
  (cond [(zero? exit-code) (printf ";; wrote ~a\n" (build-path here "bum.pdf"))]
        [else (eprintf ";; lilypond failed (exit ~a) — see output above\n" exit-code)
              (exit exit-code)]))
