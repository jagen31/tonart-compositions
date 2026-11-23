#lang scribble/acmart
@require{references.rkt}
@require[(except-in scriblib/footnote note)]
@require[(except-in scribble/manual index image)
         scribble-math
         scribble-abbrevs/manual (for-label tonart)
         (except-in scribble/eval examples)
         scribble/example
         scribble/bnf
         redex/pict
         "art-semantics.rkt"
         (only-in tonart realize rewrite-in-music clef music zoom |@|
                  number string ix@ ix-- quote-realizer define-art
                  key note seq rhythm apply-rhythm voice@ i@)
         ;; For the demo we relabel the two upstream canon helpers
         ;; to read more plainly in the prose / racketblocks:
         ;;   canon-from-cursor → expand-canon
         ;;   cursor            → sign  (the staff marking)
         ;; the renames are local to this file; the rest of the
         ;; codebase (program.rkt, strudel realizer, …) keeps the
         ;; original tonart names.
         (rename-in (only-in tonart/private/common-practice/cool
                             canon-from-cursor cursor)
                    [canon-from-cursor expand-canon]
                    [cursor sign])
         (only-in "../../scribble/scribble.rkt"
                  scribble-realizer voice-order art-section art-title
                  image append-section bg script stage-direction
                  lyrics transpose-octave)
         ;; the file also re-exports `lyrics` (via scribble.rkt's
         ;; all-from-out of lilypond.rkt); we import it above so the
         ;; little-lamb music block here can attach syllables to its
         ;; voice without depending on the pf: prefix path.
         (prefix-in pf: "../../porchfest2026/program.rkt")
         (for-syntax racket/base syntax/parse)]

@; Render Redex picts at a paper-friendly size and only show
@; extensions (not the full re-merged language) when typesetting
@; tonart / spielart / programmart.
@(default-font-size 9)
@(label-font-size 9)
@(metafunction-font-size 9)
@(metafunction-pict-style 'up-down)
@(reduction-relation-rule-line-separation 8)

@define-footnote[musescore-note make-musescore-note]
@define-footnote[rights-note make-rights-note]

@title{Demo}

@(define helper-eval (make-base-eval))
@interaction-eval[#:eval helper-eval
                  (require art/sequence/ravel (except-in tonart staff-realizer) 2htdp/image #;"demo.rkt" #;(except-in "../demo.rkt" room-conf-1)
                           #;(only-in "demo.rkt" room-conf-1)
                           (for-syntax racket/math racket/base syntax/parse))

       ]

@(define-syntax (my-bnf stx)
   (syntax-parse stx
     [(_ bnf ...)
      #`(begin
      @para{}
        (let ([#,(datum->syntax stx 'open) @litchar{(}]
                [#,(datum->syntax stx 'close) @litchar{)}])
          @BNF[bnf ...]))]))

@section{Introduction}

The demonstration will begin with a complete but barebones concert program
written in Programmart.  The program will be explored. Parts of the program will
be played aloud and parts will be compiled to Racket's Scribble, allowing them
to be viewed as PDF or HTML.  Then, the program will be improved using various
techniques, without touching the original program source. This demo proposal is
conveniently written in Scribble, so examples have been rendered into this
document exactly as they would be seen in the live demo.

@section{Demo Example: the Porchfest 2026 Program}

This proposal document will use a program from a real performance given at
Somerville Porchfest 2026.  Despite being rather eclectic, the performance
well-received.  It calls for Violin, Viola, Cello, and Theremin.  It begins with
a section called "Look mom, I can play a string instrument", because two of the
performers were not trained on the instruments they were playing.  This section
consists of a trio of nursery rhymes.  That is followed by a dramatic dream
sequence consisting of some dialogue and a ritualistic dance accompanied by
Theremin which goes on until the death of the Violist, concluding with a
celebration of life via a Traditional Irish Jig.

This proposal will mainly focus on the "Look mom, I can play a string
instrument" section.

@linebreak[]
@(realize (scribble-realizer #:emit-title? #f
                             #:numbered? #f
                             #:compact? #f
                             #:section-depth 1
                             ;; the paper itself is two-column (acmart
                             ;; sigplan); we just need each music PNG
                             ;; to fit one of those columns, not for
                             ;; the program body to be wrapped in its
                             ;; own multicols (which would give 4
                             ;; columns total).
                             #:columns 2
                             #:music-dir "porchfest-resources")
   pf:program-score
   (rewrite-in-music (clef treble)))

@linebreak[]

@subsection{Programmart Syntax}

Programmart, like all Art languages, is an extensible language.  The language
we will use for the demo is as follows:

@linebreak[]
@(my-bnf
  (list @nonterm{coord}
        @BNF-seq[open @code{art-section} @kleenestar[@nonterm{id}] close]
        @BNF-seq[open @code{index} @kleenestar[@nonterm{number}] close]))
@linebreak[]

A Programmart program is divided up into hierarchical subsections, using the
@code{art-section} coordinate.  Within those subsections, elements are ordered
using an @code{index} coordinate.

@linebreak[]
@(my-bnf 
  (list @nonterm{object}
        @BNF-seq[open @code{layout} @kleenestar[@nonterm{id}] close]
        @BNF-seq[open @code{art-title} @kleenestar[@nonterm{id}] close]))
@linebreak[]

The order of sections is specified in a @code{layout} object.  The @code{layout}
form for this demo consists of an ordered list of identifiers that correspond
to section names.  The sections will be ordered following left-to-right ordering
of the @code{layout}'s identifiers

@linebreak[]
@(my-bnf 
  (list @nonterm{embedding}
        @BNF-seq[open @code{music} @kleenestar[@nonterm{tonart-form}] close]
        @BNF-seq[open @code{script} @kleenestar[@nonterm{spielart-form}] close]))
@linebreak[]

Finally, our demo Programmart embeds two other Art languages.  The @code{music}
form contains a Tonart program.  Tonart is an abstract syntax for music scores.
See "Look mom, I can play a string instrument" to see realized Tonart programs.
The @code{script} form contains a Spielart program.  Spielart is an abstract
syntax for play scripts.  See "Dream Sequence" for a realized Spielart program.

@linebreak[]
@(my-bnf
  (list @nonterm{art-form}
        @nonterm{object}
        @nonterm{coord}
        @nonterm{rewriter}
        @BNF-seq-lines[
          (list @BNF-seq[open @code{@"@"} @BNF-seq[open @kleenestar[@nonterm{coord}] close]
                @BNF-seq[@kleenestar[@nonterm{art-form}] close]])]))
@linebreak[]

All Art languages share this form, including Programmart, Tonart, and Spielart.
The @"@" form attaches coordinates to objects.  Attached coordinates are
generally used to determine if one object relates to another.  Rewriters are
forms that do not go into the concert program, but rather perform
transformations on the concert program.  Rewriters can be applied within regions
of the program using the @"@" form.  To summarize, the @"@" form attaches its
coordinates to objects, and limits the scope of rewriters to within its
coordinates. For now we'll define a couple rewriters that are used across all
Arts.  We will encounter domain specific rewriters as the demo progresses.  
@linebreak[]

@(my-bnf
  (list @nonterm{rewriter}
        @BNF-seq[open @code{zoom}]
        @BNF-seq[open @code{rewrite-in-music} @kleenestar[@nonterm{art-form}] close]
        @BNF-seq[open @code{rewrite-in-script} @kleenestar[@nonterm{art-form}] close]))

These rewriters are important tools.  The @code{zoom} rewriter filters out
all objects which are not within its coordinates.  The @code{rewrite-in-music}
and @code{rewrite-in-script} rewriters evaluate their subterms as art programs
inside each music or script, respectively, that is written in the concert program.

@subsection{Exploring and Transforming a Concert Program}

We will use the defined rewriters to perform a useful transformation
on the program.

First, we zoom in on the @code{row-row-row} section of the score.

@linebreak[]
@racketblock[
  (realize (scribble-realizer ....)
    pf:program-score
    (|@| [(art-section look-mom row-row-row)] (zoom)))
]

@(realize (scribble-realizer #:emit-title? #f
                             #:numbered? #f
                             #:compact? #f
                             #:columns 2
                             #:music-dir "porchfest-zoom-resources")
   pf:program-score
   (|@| [(art-section look-mom row-row-row)] (zoom))
   (rewrite-in-music (clef treble)))

@linebreak[]

Observe the condensed score.  This score actually specifies 3 parts.
The signs, a marking traditionally called the @italic{Segno}, which is Italian for
sign, are indicating that the piece is a canon.  A performer is to begin
playing, and whenever a sign is reached, a new performer is to come in from the
beginning with the same melody.

When performing the piece from sheet music, it is often helpful to have the canon
written out fully for each part.  It becomes easier to play in sync, because a
performer can always see where the other performers are supposed to be in the music.

Tonart has a rewriter called @code{expand-canon} to automatically perform this conversion.
We can apply @code{expand-canon} to this section via a combination of @code{zoom} and 
@code{rewrite-in-music}.  The subforms of @code{expand-canon} are the names of the
new voices that will be created by the expansion, and the @code{voice-order} object
tells the realizer what order the voices should be displayed in.

@racketblock[
  (realize (scribble-realizer ....)
    pf:program-score
    (|@| [(art-section look-mom row-row-row)] (zoom))
    (rewrite-in-music
      (expand-canon two three)
      (voice-order [one two three])))
]

@(realize (scribble-realizer #:emit-title? #f
                             #:numbered? #f
                             #:compact? #f
                             #:columns 2
                             #:music-dir "porchfest-zoom-canon-resources")
   pf:program-score
   (|@| [(art-section look-mom row-row-row)] (zoom))
   (rewrite-in-music
     (expand-canon two three)
     (voice-order [one two three])
     (clef treble)))

@linebreak[]

This is of course a small Programmart program, which could be independently printed and
handed to a performer as a performance aid.

@subsection{Changing every clef at once}

Tonart's core evaluator threads two parallel contexts through
every realize: a @italic{current} context (the immediate scope
the realizer is rendering) and a @italic{lookup} context (every
art object visible from here, including those above the current
@code{music} embedding).  Realizers are expected to consult the
lookup context — not just the current context — when deciding
on defaults.  The lilypond realizer follows that protocol for
clefs, keys, and time signatures: if a @code{music} block lacks
its own, the outermost matching art object wins.

Concretely, dropping a single @code{(clef bass)} at the
outermost @code{realize} call lands it in the lookup context of
every piece, regardless of how deeply nested they are.  The
nursery rhymes have no clef of their own, so the bass clef
becomes their clef — no @code{rewrite-in-music} required.  To
keep the pitches singable on a bass voice we use a one-stop
@code{(transpose-octave -1)} rewriter that bundles the four
standard-library pieces (@code{note->^o} to move into a
pitch-class + octave intermediate form, the original
@code{transpose-octave} art object to declare the intent,
@code{run-transpose-octave} to perform the shift, and
@code{^o->note} to convert back).  Inside
@code{rewrite-in-music}, that one call rewrites every note in
every piece:

@racketblock[
  (realize (scribble-realizer ....)
    pf:program-score
    (|@| [(art-section look-mom)] (zoom))
    (clef bass)
    (rewrite-in-music (transpose-octave -1)))
]

@(realize (scribble-realizer #:emit-title? #f
                             #:numbered? #f
                             #:compact? #f
                             #:columns 2
                             #:music-dir "porchfest-bass-resources")
   pf:program-score
   (|@| [(art-section look-mom)] (zoom))
   (clef bass)
   (rewrite-in-music (transpose-octave -1)))

@linebreak[]

Notice how the bass clef applies uniformly even though it
appears once, at the outermost scope, and never directly
inside any @code{music} block.  That's the lookup-context
protocol at work: every staff is reachable from the outermost
scope without us having to inject anything into the pieces
themselves.

@subsection{Composing Programs}

An enjoyable property of Tonart is the ability to compose two scores by simply
referencing them both.  Programmart has similar properties.  We will use them
to improve our demo program.

@racketblock[
  (define-art program-colors
    (|@| [(art-section look-mom)]
      (bg "mistyrose")
      (|@| [(art-section twinkle)]
        (bg "yellow"))
      (|@| [(art-section hot-cross)]
        (bg "tan"))
      (|@| [(art-section row-row-row)]
        (bg "lightblue"))))
]

Here we define a rather abstract concert program which consists of 
only background colors.  We compose it with 
the Porch Fest score and zoom on the relevant section:

@racketblock[
  (realize (scribble-realizer ....)
    pf:program-score
    pf:program-colors
    (|@| [(art-section look-mom)] (zoom)))
]

@(realize (scribble-realizer #:emit-title? #f
                             #:numbered? #f
                             #:compact? #f
                             #:columns 2
                             #:music-dir "porchfest-colors-resources")
   pf:program-score
   pf:program-colors
   (|@| [(art-section look-mom)] (zoom))
   (rewrite-in-music (clef treble)))

@linebreak[]

This particular case is made simple by the fact that the order of the
composition doesn't matter.  Suppose we wanted to add small graphics at 
the end of each subsection, to illuminate each nursery rhyme.
If we use the prior method, the ordering is not guaranteed and the graphic
could end up anywhere within the subsection.

To get the intended ordering, we rely on a property of the @code{index} coordinate:

@racketblock[
  (define-art graphics-score
    (|@| [(art-section look-mom twinkle)]
         (image "graphics/stars-row.png"))
    (|@| [(art-section look-mom hot-cross)]
         (image "graphics/buns-grid.png"))
    (|@| [(art-section look-mom row-row-row)]
         (image "graphics/boat.png")))

  (realize (scribble-realizer ....)
    (ix@ 0 pf:program-score)
    (ix@ 1 pf:program-colors)
    (ix@ 2 graphics-score)
    (|@| [(art-section look-mom)] (zoom)))
]

@code{index} is a multi-dimensional index.  This trick composes the scores by
adding a dimension to every index.  It is not unlike adding a tag to produce a
disjoint union.  In doing so we guarantee that the elements of the
@code{graphics-score} come strictly after the elements of the program score in
each section.
@linebreak[]

@; The bitmaps embedded below are produced by ./render-graphics.rkt
@; into ./graphics/, so the realized doc can be built without
@; running any of the 2htdp/image helpers here.

@(define-art graphics-score
  (|@| [(art-section look-mom twinkle)]
       (image "graphics/stars-row.png"))
  (|@| [(art-section look-mom hot-cross)]
       (image "graphics/buns-grid.png"))
  (|@| [(art-section look-mom row-row-row)]
       (image "graphics/boat.png")))

@(realize (scribble-realizer #:emit-title? #f
                             #:numbered? #f
                             #:compact? #f
                             #:columns 2
                             #:music-dir "porchfest-stars-resources")
   (ix@ 0 pf:program-score)
   (ix@ 1 pf:program-colors)
   (ix@ 2 graphics-score)
   (|@| [(art-section look-mom)] (zoom))
   (rewrite-in-music (clef treble)))

@linebreak[]

Finally, we will add a new nursery rhyme to the concert program.
To do this we'll write a separate concert program containing only "Mary had a Little Lamb".

@racketblock[
  (define-art little-lamb-section
    (|@| [(art-section little-lamb)]
      (bg "lavender")
      (ix--
        (art-title "Mary Had a Little Lamb")
        (script (stage-direction "Mariette gives an introduction."))
        (image "graphics/lamb.png")
        (music (key d 0 major) mary-had-a-little-lamb))))]

We can't just drop little-lamb-section into the look-mom section.
The sections that get displayed are ordered by the @code{layout} object.  A section that is not
in the layout is not going to be displayed.
To correctly add this section to the program we introduce a rewriter, @code{append-section}.
This rewriter expects an identifier and an @code{#:after} anchor identifier as
subforms.  It targets the contextual @code{layout} of the section it is applied
to, appending the identifier to that layout after the anchor.

@racketblock[
  (realize (scribble-realizer ....)
    (ix@ 0 pf:program-score)
    (ix@ 1 graphics-score)
    pf:program-colors
    (|@| [(art-section look-mom)]
      little-lamb-section
      (append-section little-lamb #:after hot-cross))
    (|@| [(art-section look-mom)] (zoom)))
]

@(define-art mary-had-a-little-lamb
   (voice@ (one)
     (i@ [0 16]
       (seq (note f 1 4) (note e 0 4) (note d 0 4) (note e 0 4)
            (note f 1 4) (note f 1 4) (note f 1 4)
            (note e 0 4) (note e 0 4) (note e 0 4)
            (note f 1 4) (note a 0 4) (note a 0 4))
       (rhythm 1 1 1 1 1 1 2  1 1 2  1 1 2)
       (apply-rhythm))))

@(define-art little-lamb-section
   (|@| [(art-section little-lamb)]
     (bg "lavender")
     (ix--
       (art-title "Mary Had a Little Lamb")
       (script (stage-direction "Mariette gives an introduction."))
       (image "graphics/lamb.png")
       (music (key d 0 major) mary-had-a-little-lamb
              ;; lyrics travel inside the music block so they share
              ;; its inner context with the notes (see the same
              ;; pattern in pf:program-score).  `voice@ (one)` tags
              ;; each syllable with the voice the lilypond realizer
              ;; should attach it to, and `(lyrics …)` expands to
              ;; (ix-- (lyric …) …) so source order survives any
              ;; downstream rewrites.
              (voice@ (one)
                (lyrics
                  "Ma" "ry" "had" "a" "lit" "tle" "lamb"
                  "lit" "tle" "lamb" "lit" "tle" "lamb"))))))

@(realize (scribble-realizer #:emit-title? #f
                             #:numbered? #f
                             #:compact? #f
                             #:columns 2
                             #:music-dir "porchfest-little-lamb-resources")
   (ix@ 0 pf:program-score)
   (ix@ 1 pf:program-colors)
   (ix@ 2 graphics-score)
   (ix@ 3 (|@| [(art-section look-mom)] little-lamb-section))
   (|@| [(art-section look-mom)]
     (append-section little-lamb #:after hot-cross))
   (|@| [(art-section look-mom)] (zoom))
   (rewrite-in-music (clef treble)))

@linebreak[]
