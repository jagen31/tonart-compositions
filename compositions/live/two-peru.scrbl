#lang scribble/manual

@(require (except-in tonart direction transpose-octave)
          (except-in "../scribble/scribble.rkt" transpose-octave sa)
          "../dance/dance-art.rkt"
          "two-peru.rkt")

@title{two-peru}

@; The score ships TWO `name@`-tagged choreographies (see
@; `peru-dance-a` / `peru-dance-b` in `two-peru.rkt`) so the
@; live coder can `two_peru_fast_dance({ variant: 'a' | 'b' })`
@; between cycles in strudel.  The lilypond pipeline only has
@; room to hang ONE choreography above the staff, so we pick
@; one here — swap `a` for `b` to render the other.  `pick-variant`
@; deletes everything in the music context tagged with the
@; non-chosen variant (arm-diagrams, facings, the resulting
@; `(image …)` overlays) before the realizer runs.
@(realize (scribble-realizer #:emit-title? #f #:numbered? #f
                              #:image-width-px 432
                              #:image-height-px 324)
  program
  (clef bass)
  (rewrite-in-music (pick-variant a))
  (rewrite-in-music (dilate 1/12)))
