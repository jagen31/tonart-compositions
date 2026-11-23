#lang racket

;; The talk deck: how Programmart works, illustrated with the talk's own
;; Opening Song -- "Come to FARM and hear our music" (hymn 2 / NETTLETON)
;; -- rendered by render-slides.rkt into slides-resources/.  Kept in its
;; own module -- preview-demo.rkt is about the concert program; this is
;; the slides.
;;
;; The body is raw `#lang slideshow` code (art-slideshow passes it
;; through).  `(slide-image "rel")` is resolved at build time to an
;; absolute image path against this file's directory, so both the
;; Scribble pane and the playback deck find the pictures.

(require (except-in tonart direction transpose-octave)
         (except-in "../../scribble/scribble.rkt" insert))

(provide talk-deck)

(define-art talk-deck
  (art-slideshow
   ;; module-level helpers in the generated slideshow
   (define (code . ls)
     (colorize (apply vl-append 6 (map (lambda (s) (scale (tt s) 0.85)) ls))
               "navy"))
   (define (fit p) (scale-to-fit p 840 430))
   ;; a score sitting on a section's background tint
   (define (tinted label p color)
     (define body (vc-append 4 (scale (bt label) 0.6)
                                (scale-to-fit p 700 120)))
     (cc-superimpose
      (colorize (filled-rectangle 760 (+ (pict-height body) 16)) color)
      body))
   ;; a titled tinted section with its score and, appended, a graphic
   (define (section+graphic label score graphic color)
     (define body (vc-append 6 (scale (bt label) 0.6)
                                (scale-to-fit score 640 130)
                                (scale-to-fit graphic 300 90)))
     (cc-superimpose
      (colorize (filled-rectangle 720 (+ (pict-height body) 16)) color)
      body))
   ;; a tinted section titled like the others, whose body is a resource's
   ;; title line (italic) rather than an engraved score
   (define (resource-band label sub color)
     (define body (vc-append 6 (scale (bt label) 0.6)
                               (scale-to-fit (it sub) 700 40)))
     (cc-superimpose
      (colorize (filled-rectangle 760 (+ (pict-height body) 28)) color)
      body))
   ;; a tinted section that shows only a line of text (e.g. a resource's
   ;; title line) rather than a score
   (define (text-band text color)
     (define body (scale-to-fit (bt text) 720 44))
     (cc-superimpose
      (colorize (filled-rectangle 760 (+ (pict-height body) 34)) color)
      body))

   (slide
    (vc-append 30
               (titlet "The Tasteful Embedded Slideshow")
               (t "part of The Art of Concert Programming")))

   (slide #:title "The problem"
     (item "Concert programs are built with Word Processors or Publishing software")
     (item "Every variant means another full, hand-maintained copy")
     (item "Scores/other resources are rendered images, can't be changed easily"))

   (slide #:title "The Programmart Language"
     (item "A specification language for writing concert programs")
     (item "One of a family of extensible “Art languages”")
     (item "Four kinds of forms: coordinates, objects, rewriters, embeddings"))

   (slide #:title "Art language grammar"
     (code "<art-form> ::= <coordinate>"
           "             | <object>"
           "             | <rewriter>"
           "             | <embedding>"
           "             | (@ (<coordinate> ...) <art-form> ...)"))

   (slide #:title "Tonart"
     (code "<coordinate> ::= (interval <number> <number>)"
           "             |   (voice <id> ...)"
           "<object>     ::= (note <pitch> <acc> <octave>)"
           "             |   (key <pitch> <acc> <mode>)"
           "<rewriter>   ::= (dilate <number>)"
           "             |   (note->midi)"))

   (slide #:title "Programmart"
     (code "<coordinate> ::= (section <id> ...)"
           "             |   (index <number> ...)"
           "<object>     ::= (art-title <string>)"
           "             |   (hymn-number <number>)"
           "<rewriter>   ::= (hymn-number->title)"
           "             |   (hymn-number->score)"))
   
   (slide #:title "Embedding "
     (item "An embedding holds a Art language")
     (subitem "(music ...) - Tonart, for scores")
     (subitem "(script ...) - Spielart, for stage directions"))

   (slide #:title "Sample Code"
          (code "(define-art prelude"
                "  (@ [(section prelude)]"
                "     (art-title \"Prelude\")                     "
                "     (resource prelude)))")
          (code "(define-art opening"
                "  (@ [(section opening-song)]"
                "     (art-title \"Opening Song\")"
                "     (script (stage-direction"
                "        \"Please rise and join us in singing.\"))"
                "     (music nettleton)))"))
   
   (slide #:title "Sample Rendering"
     (vc-append 24
                (vc-append 4
                           (bt "Prelude")
                           (scale (it "Herzlich Willkommen zu meiner Art-demo - Jared Gentner")
                                  0.75))
                (vc-append 6
                           (bt "Opening Song")
                           (it "Please rise and join us in singing.")
                           (scale-to-fit
                            (slide-image "slides-resources/os/music-0.cropped.png")
                            720 120))))


   (slide #:title "Multiple versions"
     (para "A real situation- need the music materials in multiple clefs.")
     (code "(define-art alto-part  opening (clef alto))"
           "(define-art bass-part  opening (clef bass))")
     (para "Edit opening once and all versions follow"))

   (slide #:title "Come to FARM in three clefs"
     (fit (vc-append 16
                     (slide-image "slides-resources/ostreble/music-0.cropped.png")
                     (slide-image "slides-resources/osalto/music-0.cropped.png")
                     (slide-image "slides-resources/osbass/music-0.cropped.png"))))

   (slide #:title "Composing sub-programs"
          (para "A bg per section — different coordinates, different colors:")
          (code "(define-art color-program"
                "  (@ [(section prelude)]      (bg \"goldenrod\"))"
                "  (@ [(section opening-song)] (bg \"lightblue\")))")
          (para "Overlay a color program on the whole program — no edit to either:")
          (code "program color-program"))

   (slide #:title "Now colored"
     (vc-append 14
                (resource-band "Prelude"
                               "Herzlich Willkommen zu meiner Art-demo - Jared Gentner"
                               "goldenrod")
                (tinted "Opening Song"
                        (slide-image "slides-resources/os/music-0.cropped.png")
                        "lightblue"))
     (para "Each color lands on its section because bg shares its coordinate"))

   (slide #:title "Add graphics at the end"
     (para "Another sub-program of just images, keyed to the same section:")
     (code "(define-art graphics-program"
           "  (@ [(section opening-song)]"
           "     (image \"stars.png\")))"))
   
   (slide #:title "Combine with multi-dimensional indices"
     (para "Compose without touching either program — give each an index dimension:")
     (code "(ix@ 0 opening)"
           "(ix@ 1 graphics-program)")
     (para "index merges by appending a dimension, so the graphic (1.x)")
     (para "sorts strictly after the section's music (0.x) — at the very end"))

   (slide #:title "graphic at the end of the section"
     (section+graphic "Come to FARM and hear our music"
                      (slide-image "slides-resources/os/music-0.cropped.png")
                      (slide-image "slides-resources/stars.png") "goldenrod"))

   (slide #:title "Questions?"
          (para "(N.B. please don't let me ramble too much- there is more presentation after the questions !)"))))



   
