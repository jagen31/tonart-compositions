#lang scribble/manual

@(require (except-in tonart transpose-octave) "scribble.rkt")

@(define-art the-doc
   (text "Welcome.  Here is a C-major scale, ascending then descending:")

   (music
     (voice@ (s)
       (i@ [0 8]
         (seq (note c 0 4) (note d 0 4) (note e 0 4) (note f 0 4)
              (note g 0 4) (note f 0 4) (note e 0 4) (note d 0 4))
         (uniform-rhythm 1) (apply-rhythm))))

   (text "And here is a simple two-voice cadence:")

   (music
     (voice@ (s)
       (i@ [0 4]
         (seq (note c 0 5) (note d 0 5) (note e 0 5) (note c 0 5))
         (uniform-rhythm 1) (apply-rhythm)))
     (voice@ (b)
       (i@ [0 4]
         (seq (note c 0 3) (note g 0 2) (note c 0 3) (note g 0 2))
         (uniform-rhythm 1) (apply-rhythm))))

   (text "Done."))

@(realize (scribble-realizer #:title "Tonart + Scribble Demo")
          the-doc)
