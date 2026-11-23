#lang racket

;; Renders the talk deck's score snippets from the talk's own Opening
;; Song -- "Come to FARM and hear our music" (hymn 2 / NETTLETON) -- via
;; the hymnal, so the slides show the program's own material rather than
;; an outside program.
;;
;; Each `realize` writes one lilypond PNG into slides-resources/<name>/
;; as a side effect; talk-deck.rkt embeds those via `slide-image`.  Re-run
;;   raco make render-slides.rkt      (from this directory)
;; to regenerate them after editing.

(require (except-in tonart direction transpose-octave)
         (except-in "../../scribble/scribble.rkt" insert)
         "hymnal.rkt")

;; One single-column, untitled Opening-Song score into
;; slides-resources/<dir>, with `body ...` applied after the score is
;; built (e.g. a clef, or a zoom onto one phrase).  `#:music-dir` wants a
;; literal, so the path is built at expansion.
(define-syntax (snippet stx)
  (syntax-case stx ()
    [(_ dir body ...)
     (with-syntax ([md (string-append "slides-resources/" (syntax-e #'dir))])
       #'(void
          (realize (scribble-realizer #:emit-title? #f #:numbered? #f
                                      #:section-depth 1 #:columns 1
                                      #:music-dir md)
                   hymnal
                   (@ [(art-section os)] (voice@ [one] (hymn-number 2)))
                   (hymn-number->score)
                   body ...)))]))

;; The Opening Song, engraved for each of the three clefs the players
;; read -- the "one source, many versions" demo.
(snippet "ostreble" (rewrite-in-music (clef treble)))
(snippet "osalto"   (rewrite-in-music (clef alto)))
(snippet "osbass"   (rewrite-in-music (clef bass)))

;; The plain treble score, for the "what does a section look like" slide.
(snippet "os" (rewrite-in-music (clef treble)))
