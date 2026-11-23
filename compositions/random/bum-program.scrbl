#lang scribble/manual

@(require (except-in tonart direction transpose-octave)
          "../scribble/scribble.rkt" "bum-program.rkt"
          scribble/example
          ;; scribble.rkt provides `image` as the tonart art-object
          ;; (used by program-score), so we have to rename
          ;; scribble's block-level image form to embed PNGs.
          (only-in scribble/base [image inline-image])
          racket/runtime-path)

@; Screenshots of the rendered Strudel program at three intensities
@; (mild → just the bassoon; medium → bassoon + the guitarHero
@; parade; hot → all of the above plus a drum loop layered in
@; live).  Stored alongside this file under strudel-images/ so the
@; PDF builds offline; `define-runtime-path` keeps them
@; addressable regardless of where scribble is invoked from.
@(define-runtime-path mild-png   "strudel-images/mild.png")
@(define-runtime-path medium-png "strudel-images/medium.png")
@(define-runtime-path hot-png    "strudel-images/hot.png")

@; Live evaluator for drawing dudes.  Brings in tonart (for `dr` /
@; `draw-realizer`) and dance-art.rkt with the art-object
@; `full-arm-diagram` renamed to `dude`.  The drawer registered for
@; `full-arm-diagram` matches by binding identity (`~literal`), so
@; the renamed `dude` still resolves to the same drawer and
@; `(dr [w h] (dude L R facing))` draws the figure.  Scribble's
@; example renderer auto-embeds the 2htdp/image value `dr`
@; returns, so each `@examples` block below doubles as the figure.
@(define dude-eval (make-base-eval))
@examples[#:eval dude-eval #:hidden
  (require (except-in tonart direction transpose-octave)
           (rename-in "../dance/dance-art.rkt"
                      [full-arm-diagram dude]))]

@title{Here come the dudes!}

"Here come the dudes!" is a party dance, with accompanying notation.  "Dudes"
are small figures which can be drawn above a score to indicate choreography.  
They only specify the position of dancers' arms, and the facing of dancers'
bodies.  The arms are always held as straight as possible.  Everything
unspecified by the notation may be improvised freely.

The first ever "Here come the dudes!" dance can be found at this link. 
@url{https://www.instagram.com/p/DIq0WVFuI6T/} This is not in party dance style-
this is a more complex soloistic style, making use of the full complexity of the
notation and requiring significant memorization capabilities.  However, it
illustrates the mechanics of the notation.  To understand how the notation
relates to the dancer, compare the arms of the dancer to the green and blue arms
of the dudes.  Furthermore, compare the facing of the dancer to the facing of
the dudes (note that the dudes have a yellow front and a purple back!).

To write the notations textually or describe them verbally, one must describe
the position of each arm, and the facing of the dancer.  Arm positions are read
off a clock face- 12 is straight up, 3 is straight out to the dancer's right, 6
is at the dancer's side, 9 is straight out to the dancer's left.  Facings are
@code{towards}, @code{away}, @code{left}, or @code{right}.  The text notation is
typically written @code{(dude L R facing)} where @code{L} and @code{R} are
clock-hours for the left and right arms and @code{facing} is a valid facing.  

@examples[#:eval dude-eval #:label #f #:no-prompt
  (dr [400 200]
    (seq (ix-- (dude 6 6 towards) (dude 12 12 towards)
               (dude 9 3 towards) (dude 3 9 towards))))]

Here are the same arm positions rotated through each of the four facings:

@examples[#:eval dude-eval #:label #f #:no-prompt
  (dr [400 200]
    (seq (ix-- (dude 10 4 towards) (dude 10 4 away)
               (dude 10 4 left)    (dude 10 4 right))))]

Here is a catchy dance:

@examples[#:eval dude-eval #:label #f #:no-prompt
  (dr [400 200]
    (seq (|ix@| [0 0] (dude 6 6  towards)) (|ix@| [0 1] (dude 9 3  towards))
         (|ix@| [0 2] (dude 3 9  towards)) (|ix@| [0 3] (dude 10 4 right))
         (|ix@| [1 0] (dude 6 6  away))    (|ix@| [1 1] (dude 4 8  away))
         (|ix@| [1 2] (dude 8 4  left))    (|ix@| [1 3] (dude 12 12 towards))))]

Below is minimal concert program featuring a funky song, and the dance from above:

@; #:emit-title? #f keeps the realizer from emitting a `(title …)`
@; that would conflict with the `@title{…}` above.
@(realize (scribble-realizer #:emit-title? #f
                             #:numbered? #f
                             #:columns 1.5)
  program-score
  program-colors
  (clef bass)
  (rewrite-in-music (dilate 1/4)))

Now, a fun feature of these dance-containing concert programs is that, not only
do they compile to Scribble (the Racket documentation language this document is
written in), they also compile to @hyperlink["https://strudel.cc/"]{Strudel},
the music livecoding language, with embedded
@hyperlink["https://hydra.ojack.xyz/"]{Hydra}, the graphics livecoding language.

Dances are rendered via Hydra as a "scrolling score", where dudes scroll from
right to left across the screen, crossing a bar when it is time to perform the
move.  Images in the program, such as the brick wall above, are rendered as a
background image in Hydra.  Music in the program is rendered as Strudel
snippets.

Here is an example:
@centered{@inline-image[mild-png #:scale 0.2]}
The dudes are moving towards the left side of the screen, where there is a yellow vertical bar to denote
the current beat.

Of course, this is Strudel and Hydra, so we can get funky with the livecoding:
@centered{@inline-image[medium-png #:scale 0.2]}

And once everyone knows the dance we can get really funky, even incorporating
the dance visuals into the livecoding:
@centered{@inline-image[hot-png    #:scale 0.2]}

What I am proposing is @bold{a "Here come the dudes!" concert at the FARM 2026
evening of performances- a program of 3-4 songs with simple dances which are
engineered to be performed from the comfort of one's chair}.  The code will be
the concert program compiled into a Strudel program and performed by me.  I will
teach the dances and make sure they are looking good, then do some livecoding to
showcase how the concert program materials can be developed, while everyone
enjoys the miracle of dancing together.

If the reader would like to try, here is a simple early dance I tested out
on many of my friends and acquaintances:
@url{https://gist.github.com/jagen31/bc7a8236f1874ff6394d5000b40afcea}
To run it, navigate to @url{https://strudel.cc/}, paste the source in,
and click "Run".
This early dance has no dependencies and therefore runs from the web REPL
quite easily.  The modern version is more complex and does not run in the web
REPL, that is why it is not featured here.

I hope you will consider this proposal!