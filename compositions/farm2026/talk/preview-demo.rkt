#lang racket

(require (except-in tonart direction transpose-octave)
         datenart
         "hymnal.rkt"
         "resources.rkt"
         (except-in "../../scribble/scribble.rkt" insert)
         "../../lilypond/arm-diagram.rkt"
         (for-syntax syntax/parse racket/list
                     (only-in art/private/core get-id-ctxt context-ref current-ctxt)))

(provide program program-scribble program-strudel program-chuck
         program-title)


(define-art-rewriter repeat-content
  (λ (stx)
    (syntax-parse stx
      [(_ n:number)
       (define count (syntax-e #'n))
       (define spans
         (filter values
           (for/list ([e (in-list (current-ctxt))])
             (define iv (context-ref (get-id-ctxt e) #'interval))
             (and iv (syntax-parse iv
                       [(_ [s e]) (cons (syntax-e #'s) (syntax-e #'e))] [_ #f])))))
       (cond
         [(null? spans) (qq-art stx (context))]
         [else
          (define s (apply min (map car spans)))
          (define e (apply max (map cdr spans)))
          (define span (- e s))
          (qq-art stx
            (context
             (i@ [#,s #,(+ s (* count span))] (repeat #,span))
             (expand-repeat)))])])))



(define-art farm-bass
  (voice@ [bass]
    (seq (ix--
     (music (i@ [0 6] (music-rest)))
     (music
      (seq (^s 5 -2 1 1 5 -2 0 0 3 1 4 2 5 -2 1))
      nettleton-a-rhythm (apply-rhythm))
     (music
      (seq (^s 5 -2 1 1 5 -2 0 0 3 1 4 2 5 -2 1))
      nettleton-a-rhythm (apply-rhythm))
     (music
      (seq (^s 3 2 1 1 3 4 1 1 1 1 3 2 1 1 3 4 1 1 1))
      nettleton-b-rhythm (apply-rhythm))
     (music
      (seq (^s 5 -2 1 1 5 -2 0 0 3 1 4 2 5 -2 1))
      nettleton-a-rhythm (apply-rhythm))))
    (inline-music-seq)
    (key d 0 major)
    (octave 4)
    (^->note)
    (dilate 1/2)))

(define-art program-prelude
  (@ [(art-section prelude)]
     (ix--
      (bg "goldenrod")
      (art-title "Prelude")
      (script
       (line Presenter "Welcome to my Art demo!"))
      (resource prelude))))

(define-art program-opening-hymn
  (@ [(art-section opening-hymn)]
     (ix--
      (art-title "Opening Song")
      (script
       (line Presenter "Hello everyone.")
       (line Audience "Hello <Presenter>.")
       (line Presenter
             "Please rise and join us in singing, in full voice, song number 2, `Come to FARM and hear our music'.")
       (stage-direction "the audience rises"))
      (voice@ [main] (hymn-number 2)))))

(define-art program-talk
  (@ [(art-section slides)]
     (ix--
      (art-title "Talk")
      (bg "goldenrod")
      (script
       (line Presenter
             "Please be seated for the talk.")
       (stage-direction "the audience sits"))
      (resource slides))))

(define-art program-fellowship
  (@ [(art-section fellowship)]
     (ix--
      (art-title "Fellowship")

      (script
       (line Presenter "Please rise, and greet your neighbor!")
       (stage-direction "the audience rises, and says hello to one another")
       (line Presenter "Let us repeat the mantra, so that we will not forget it yet again.")
       (line All "FARM stands for 'Functional Art, Music, Modeling and Design.'")
       (line Presenter "Now we may proceed with the Fellowship activity."))
      (resource dances)
      )))

(define-art program-dismissal
  (@ [(art-section dismissal)]
     (ix--
      (art-title "Dismissal")
      (bg "goldenrod")
      (script
       (line Presenter "Thank you for coming to my demo.  Go forth, grow your own art, and be sure to attend tonight's evening of performances.")
       (line Audience "On our FARM, our Art will grow!")))))

(define program-title "The Art of Concert Programming")

(define-art program
  hymnal
  resources
  (ix--
   program-prelude
   program-opening-hymn
   program-talk
   program-fellowship
   program-dismissal)
)

(define-art program-scribble
  program
  
  (hymn-number->score)
  (resource->contents)
  
  (rewrite-in-music
   (arm-diagrams->images "resources"))
  
  (@ [(art-section prelude)]
     (rewrite-in-music
      (voice-order [one two three four])
      
      (voice@ [four] (clef bass))
      (dilate 1/4)))
)

(define-art program-chuck
  program
  
  (hymn-number->score)
  (resource->contents)
  
  (rewrite-in-music
   (voice@ [bass] (clef bass)))
  (@ [(art-section opening-hymn)]
     (rewrite-in-music
      farm-bass
      (voice@ [main] (channel 1))
      (voice@ [bass] (channel 9))
      (dilate 3/2)))

  (@ [(art-section prelude)]
     (rewrite-in-music
      (voice@ [one] (channel 1))
      (voice@ [two] (channel 2))
      (voice@ [four] (channel 9))))
  
  (@ [(art-section opening-hymn)]
     (rewrite-in-music
      (repeat-content 2))))


(define-art program-strudel
  program
  (hymn-number->score)
  (resource->contents)
  (rewrite-in-music
   (instrument "supersaw")))