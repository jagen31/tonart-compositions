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
         (only-in tonart realize rewrite-in-music rewrite-in-seq clef music zoom |@|
                  number string ix@ ix-- quote-realizer define-art
                  key note seq rhythm apply-rhythm voice@ i@)
         ;; APL-style sequence operators (reverse, replicate, enclose,
         ;; lit, run-apl, …) used in the Related Work example.  Locally
         ;; rename `apl:reverse` to plain `reverse` so the example
         ;; reads more like prose APL.
         (rename-in art/sequence/ravel [apl:reverse reverse])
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
         (rename-in (prefix-in pf: "../../porchfest2026/program.rkt")
                    [pf:program-score  porchfest-program]
                    [pf:program-colors color-program])
         ;; Re-import scribble's heading forms under fresh names so we
         ;; can keep using them after the `section` rename below.
         ;; Also re-import scribble's inline `image` under a fresh name,
         ;; since scribble.rkt's `image` art-object shadowed it above.
         (only-in scribble/base
                  [section    heading]
                  [subsection subheading]
                  [image      inline-image])
         racket/runtime-path
         (for-syntax racket/base syntax/parse)]

@; Paper-local rename: `art-section` is our concert-program "name
@; coordinate" (`(define-name-coordinate art-section)` in
@; compositions/scribble/scribble.rkt).  In the paper we just want it
@; spelled `section`, but Scribble already binds `section` to the
@; heading function.  A module-level `define-syntax` that makes the
@; new `section` a rename transformer for `art-section` shadows the
@; language binding (Racket allows this even though `rename-in` of
@; the same name would clash), and remains `free-identifier=?` to
@; `art-section`, so `realize` and the @|@| rewriter still recognize
@; it.  The Scribble heading function is reachable via @code{heading}
@; / @code{subheading}, imported under those names above.
@(define-syntax section (make-rename-transformer #'art-section))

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
@define-footnote[porchfest-note make-porchfest-note]
@define-footnote[look-mom-note make-look-mom-note]

@; Inline Segno glyph.  Rendered once by lilypond into
@; graphics/segno.cropped.png (regenerate via
@;   `lilypond -dcrop --png graphics/segno.ly`).  Use as `@|segno|`
@; in prose.  We resolve the path against this file's directory so
@; scribble can find it no matter where it was invoked from.
@; Scale is tuned to roughly match the surrounding 10pt text
@; x-height; adjust if it looks off in the rendered PDF.
@(define-runtime-path segno-png "graphics/segno.cropped.png")
@(define segno
   (inline-image segno-png #:scale 0.14))

@title{Demo}

@(define helper-eval (make-base-eval))
@interaction-eval[#:eval helper-eval
                  (require art/sequence/ravel (except-in tonart staff-realizer) 2htdp/image #;"demo.rkt" #;(except-in "../demo.rkt" room-conf-1)
                           #;(only-in "demo.rkt" room-conf-1)
                           (for-syntax racket/math racket/base syntax/parse))

       ]

@; `@litchar` adds a gray "input background" (the RktInBG style from
@; scribble/racket.rkt).  In a BNF the parens are just punctuation,
@; not user input, so we use `racketparenfont` to match the look of
@; parens in `racketblock` without the background tint.
@(define-syntax (my-bnf stx)
   (syntax-parse stx
     [(_ bnf ...)
      #`(begin
      @para{}
        (let ([#,(datum->syntax stx 'open) @racketparenfont{(}]
                [#,(datum->syntax stx 'close) @racketparenfont{)}])
          @BNF[bnf ...]))]))

@heading{Introduction}

Concert programs are used across all sorts of events, ranging from recitals to
musicals to religious services.  Traditional workflows for constructing concert
programs involve importing rendered media into word processing or publishing
software.  If the program contains music, rendered score snippets come either
from score editors or from scans or screenshots of published scores.  Generating multiple
variants of one program usually involves maintaining full copies of the program.
If the music varies, copies of the scores also have to be maintained.

The Programmart language is designed to alleviate the aforementioned pain points
of traditional workflows.  More ambitiously, it enables a new way of thinking
about the relationship between performance and notation of performance.  It does
this by facilitating the creation of modular, extensible performance
specifications.
We will demonstrate this by completing the following tasks in Programmart:
@itemlist[#:style 'ordered
  @item{Zooming in on and playing back parts of a concert program.}
  @item{Producing multiple different renderings of the same concert program in a maintainable way.}
  @item{Composing concert programs from sub-programs.}
]


@heading{Exemplar: PorchFest 2026 Concert Program}

Rather than starting with a computer program, we will work backwards from a
rendered concert program whose source is in Programmart.  
This program was performed as an opening ceremony for Somerville PorchFest
2026@porchfest-note{@hyperlink["https://www.somervilleporchfest.org/"]{https://www.somervilleporchfest.org/}}.
The score calls for violin, viola, cello, and theremin.  It begins with a
section called "Look mom, I can play a string instrument"@look-mom-note{The
section is called this because two of the performers were playing string instruments despite
not being trained on them.}, consisting of a trio
of nursery rhymes.  Next is the surreal "Dream Sequence" section featuring
some stageplay and a dance around a theremin.  The performance concludes
with the "Celebration" section, featuring a Traditional Irish Jig.

The concert program is rendered in full, as follows:

@racketblock[
  (realize (scribble-realizer) 
    porchfest-program)
]

@(realize (scribble-realizer #:emit-title? #f
                             #:numbered? #f
                             #:compact? #f
                             #:section-depth 1
                             #:columns 2
                             #:music-dir "porchfest-resources")
   porchfest-program)

The PorchFest program's Programmart source is compiled into
Scribble@~cite[scribble-icfp-2009], the Racket documentation language, by
Programmart's Scribble realizer, which is invoked by the @code{realize} form.
During this process, the score snippets are compiled to
Lilypond@~cite[lilypond-icmc-2003], a music engraving domain specific language.
The Lilypond is rendered into images to be loaded in the output Scribble.
Finally, the output Scribble is embedded into this document, which is also
written in Scribble.  Scribble compiles into PDF, HTML, or LaTeX, which are all
viable targets for concert programs.

@linebreak[]

@heading{The Programmart Language}

@subheading{Programmart Syntax}

We introduce the syntax for Programmart. We will use a fixed syntax; however, it
is important to note that Programmart is an extensible language.  In fact,
Programmart is one of a family of extensible languages called Art languages.
Art languages share four core classes of forms: @italic{coordinates}, @italic{objects}, @italic{rewriters},
and @italic{embeddings}.

@italic{Coordinates} denote locations within a program.  Programmart programs
have two coordinates:

@linebreak[]
@(my-bnf
  (list @nonterm{coord}
        @BNF-seq[open @code{section} @kleenestar[@nonterm{id}] close]
        @BNF-seq[open @code{index} @kleenestar[@nonterm{number}] close]))
@linebreak[]

The @code{section} coordinate divides the program into hierarchical sections.
Within those sections, elements are ordered using the @code{index} coordinate.

@italic{Objects} represent the various elements of the program.  Some objects are
rendered.  Some objects provide context for other objects.  Our Programmart is
rather sparse in objects:

@linebreak[]
@(my-bnf 
  (list @nonterm{object}
        @BNF-seq[open @code{layout} @kleenestar[@nonterm{id}] close]
        @BNF-seq[open @code{art-title} @kleenestar[@nonterm{id}] close]))
@linebreak[]

The @code{layout} object contains section names and specifies the order of
the program's sections.  The @code{art-title} object declares a title for 
a program section.

@italic{Rewriters} are forms that do not get written into the concert program at all.  
Rather their purpose is to, when evaluated, transform the program in some way.  
Our Programmart has these rewriters:

@linebreak[]
@(my-bnf 
  (list @nonterm{rewriter}
        @BNF-seq-lines[(list open @code{append-section} @nonterm{id})
                       (list @elem{@hspace[16]@code{#:after}}  @nonterm{id} close)]
        @BNF-seq-lines[(list open @code{insert-section} @nonterm{id})
                       (list @elem{@hspace[16]@code{#:before}} @nonterm{id} close)]))
@linebreak[]

This pair of rewriters is used to compose one concert program into another.  They will
be exercised in a later section.

@italic{Embeddings} are forms that act as boundaries between a host Art language and an
embedded Art language.  Programmart features embeddings prominently.  It
achieves multi-media composition by embedding Art language representations of
the media, rather than a rendered output @italic{à la} traditional workflows.  Our demo
Programmart hosts two embedded Art languages:

@linebreak[]
@(my-bnf 
  (list @nonterm{embedding}
        @BNF-seq[open @code{music} @kleenestar[@nonterm{tonart-form}] close]
        @BNF-seq[open @code{script} @kleenestar[@nonterm{spielart-form}] close]))
@linebreak[]

The @code{music} form contains a Tonart@~cite[tonart-farm-2024] program.  Tonart
is a language for composing music scores.  See "Look mom, I can play a string
instrument" for an example of rendered Tonart.  The @code{script} form contains
a Spielart program.  Spielart is a language for writing play scripts.  See
"Dream Sequence" for rendered Spielart.

All Art languages share this form:

@linebreak[]
@(my-bnf
  (list @nonterm{art-form}
        @nonterm{coord}
        @nonterm{object}
        @nonterm{rewriter}
        @nonterm{embedding}
        @BNF-seq-lines[
          (list @BNF-seq[open @code{@"@"} @BNF-seq[open @kleenestar[@nonterm{coord}] close]
                @BNF-seq[@kleenestar[@nonterm{art-form}] close]])]))
@linebreak[]

The @"@"-form does two things.  An @"@"-form surrounding an object attaches its
coordinates to the object.  Objects' attached coordinates are used to figure
out whether two objects relate to each other or not.  For example, an object in
@code{(section foo)} would not be related to an object in @code{(section
bar)}.  An @"@"-form surrounding a rewriter limits the scope of the rewriter to
within its coordinates.  For example, a rewriter applied at @code{(index 1)}
would transform an object at @code{(index 1)}, but not at @code{(index 2)}.

If an object is surrounded by multiple @"@"-forms, the coordinates of the two
@"@"-forms are @italic{merged}.  A different merge rule can be defined for each
pair of coordinates.  Merge rules are a key part of the semantics of Art
languages, though no formal semantics has yet been published.  Without getting
too caught up in details, the following reduction rules show how merges are
performed for @code{section} @${\times} @code{section} and @code{index} @${\times} @code{index}.

@centered[(reduction-relation->pict merge-rules)]

The two rules have essentially the same form — @code{section} appends the section
names to create a more nested section, while @code{index} appends the indices to
create a higher dimension index.  Other merge rules exist, but they will not be
discussed here.  These are the only two rules required to understand this document.

Below are a few administrative rewriters we will make use of
which handle coordinates and embeddings.

@linebreak[]
@(my-bnf
  (list @nonterm{rewriter}
        @BNF-seq[open @code{zoom} close]
        @BNF-seq[open @code{rewrite-in-music} @kleenestar[@nonterm{rewriter}] close]
        @BNF-seq[open @code{rewrite-in-script} @kleenestar[@nonterm{rewriter}] close]))
@linebreak[]

The @code{zoom} rewriter filters out all objects not within its coordinates.  A
@code{rewrite-in-music} or @code{rewrite-in-script} rewriter is a higher-order
rewriter that applies its contained rewriters inside each @code{music} or
@code{script} embedding, respectively, that appears within its coordinates.

@subheading{Zooming in on a Concert Program}

We will use the defined rewriters to zoom in on and play back part
of the PorchFest program.

First, we zoom in on the @code{row-row-row} section of the program.

@linebreak[]
@racketblock[
  (realize (scribble-realizer)
    porchfest-program
    (|@| [(section look-mom row-row-row)] (zoom)))
]

@(realize (scribble-realizer #:emit-title? #f
                             #:numbered? #f
                             #:compact? #f
                             #:section-depth 1
                             #:columns 2
                             #:music-dir "porchfest-zoom-resources")
   porchfest-program
   (|@| [(section look-mom row-row-row)] (zoom))
   (rewrite-in-music (clef treble)))

@linebreak[]

Observe the score.  This score actually specifies 3 parts.  Each @|segno|,
called a @italic{Segno} (Italian for "sign"), indicates an entrance of a new
part.  One performer is to begin playing, and whenever a @|segno| is reached, a
new performer is to come in from the beginning with the same melody.  This is
known in music as a "simple canon" or a "round".  The nursery rhyme "Row Row
Row Your Boat" is carefully crafted in order to work in this manner.

Having successfully zoomed in on this snippet, the goal is to play it back
digitally.  In traditional workflows, this snippet would be a rendered image and
therefore surely could not be played back.  However, even supposing one pasted
this into a score editor or developed an editor for concert programs that
embeds a traditional score editor, playing this back would require the score
editor's playback engine to have knowledge of the meaning of the @|segno| in
this context (it can have a handful of meanings in music).  It is not desirable
to hard-wire this behavior into the playback engine, so we find ourselves
effectively two steps removed from the desired outcome.

In our Programmart program, this music snippet is written in embedded Tonart.
Now, Tonart's standard facilities for playback do not understand the meaning of
the @segno, either.  However, Art languages come equipped with a rewriting
system designed for exactly this scenario.  Tonart in particular has a rewriter
called @code{expand-canon} which expands the condensed score expressed via
@segno into the full three-voice version.  We can apply
@code{expand-canon} to this section by using @code{zoom} and
@code{rewrite-in-music}.  The subforms of @code{expand-canon} are the names of
the new voices that will be introduced by the expansion:

@racketblock[
  (realize (scribble-realizer)
    porchfest-program
    (|@| [(section look-mom row-row-row)] (zoom))
    (rewrite-in-music (expand-canon two three)))
]

@(realize (scribble-realizer #:emit-title? #f
                             #:numbered? #f
                             #:compact? #f
                             #:section-depth 1
                             #:columns 2
                             #:music-dir "porchfest-zoom-canon-resources")
   porchfest-program
   (|@| [(section look-mom row-row-row)] (zoom))
   (rewrite-in-music
     (expand-canon two three)
     (voice-order [one two three])
     (clef treble)))

@linebreak[]

The transformed score can be played back in Tonart using any stock realizer that
can interpret music notes as digital audio.  Moreover, the transformed score
could be realized into Scribble, printed, and handed out as a performance aid.

@subheading{Maintaining Multiple Versions of a Concert Program}

In many cases it is desirable to have multiple different versions of the same
concert materials.  Different versions of the same concert might be given on
different days.  The choir may receive a different version of the program than
the congregation in a church service.  One version may have the music listed
with only title and composer, while another version will have the music printed
directly in the program.

For the PorchFest concert, the program was used as a practice aid, which
naturally gave rise to a multi-version scenario.  This is because a violinist
typically reads music in treble clef, a violist typically reads music in alto
clef, and a cellist typically reads music in bass clef.  Doing this with a
traditional workflow would involve maintaining three parallel copies of all
materials in each clef, which will have to be kept in sync if any edits are
made to the program content.

In Programmart, the desired clef can be composed at the top-level with the score,
and all examples will assume that clef.  Multiple definitions can reference
@code{porchfest-program}, permitting the following configuration:

@racketblock[
    (define-art porchfest-program-violin
      porchfest-program (clef treble))
    (define-art porchfest-program-viola
      porchfest-program (clef alto))
    (define-art porchfest-program-cello
      porchfest-program (clef bass))
]

Here is @italic{Hot Cross Buns} rendered in each of the three clefs:

@(realize (scribble-realizer #:emit-title? #f
                             #:numbered? #f
                             #:compact? #f
                             #:section-depth 1
                             #:columns 2
                             #:music-dir "porchfest-hot-cross-treble-resources")
   porchfest-program
   (|@| [(section look-mom hot-cross)] (zoom))
   (clef treble))
@(realize (scribble-realizer #:emit-title? #f
                             #:numbered? #f
                             #:compact? #f
                             #:section-depth 1
                             #:columns 2
                             #:music-dir "porchfest-hot-cross-alto-resources")
   porchfest-program
   (|@| [(section look-mom hot-cross)] (zoom))
   (clef alto))
@(realize (scribble-realizer #:emit-title? #f
                             #:numbered? #f
                             #:compact? #f
                             #:section-depth 1
                             #:columns 2
                             #:music-dir "porchfest-hot-cross-bass-resources")
   porchfest-program
   (|@| [(section look-mom hot-cross)] (zoom))
   (clef bass)
   (rewrite-in-music (transpose-octave -1)))

@linebreak[]

Any changes to @code{porchfest-program} propagate to all three versions
automatically.

@subheading{Composing Programs}

An enjoyable property of Art languages is their composability.  In Tonart,
scores are composed simply by listing them one after the other.  The beats and
voices are overlayed naturally and consequent rewrites can touch elements
from both scores without any additional structural information.  Programmart has
similar properties.  We will leverage them to improve the look of the PorchFest
program without touching the original program source.

@subsubsection{New Content, Unordered}

First, we will endeavor to add a background color to each section.  A new
object, @code{bg}, will be used to represent a background color.  The concert
program to compose is rather abstract, consisting purely of background colors:

@racketblock[
  (define-art color-program
    (|@| [(section look-mom)]
      (bg "mistyrose")
      (|@| [(section twinkle)]
        (bg "yellow"))
      (|@| [(section hot-cross)]
        (bg "tan"))
      (|@| [(section row-row-row)]
        (bg "lightblue"))))
]

We compose it with the PorchFest program and zoom in on the relevant section:

@racketblock[
  (realize (scribble-realizer)
    porchfest-program
    color-program
    (|@| [(section look-mom)] (zoom)))
]

@(realize (scribble-realizer #:emit-title? #f
                             #:numbered? #f
                             #:compact? #f
                             #:section-depth 1
                             #:columns 2
                             #:music-dir "color-program-resources")
   porchfest-program
   color-program
   (|@| [(section look-mom)] (zoom))
   (rewrite-in-music (clef treble)))
@linebreak[]

The two overlap naturally to produce a colored program.  Note that this
particular case is made simpler by the fact that a background color is not
positional content and therefore does not need an index.

@subsubsection{New Content, Ordered}

Suppose then that we wanted to add a small graphic at the end of each subsection,
to illuminate the nursery rhymes.  If we use the prior method, no ordering is
guaranteed, and the graphic could end up anywhere within the subsection.  Each 
respective graphic therefore needs to be ascribed an index that is greater than
the existing greatest index in each respective section.

We start with this standalone concert program, made up only of graphics.  This
introduces a new object called @code{image}, which contains a path to an image.

@racketblock[
  (define-art graphics-program
    (|@| [(section look-mom twinkle)]
         (image "graphics/stars-row.png"))
    (|@| [(section look-mom hot-cross)]
         (image "graphics/buns-grid.png"))
    (|@| [(section look-mom row-row-row)]
         (image "graphics/boat.png")))

]

One might naively like to ascribe each image its own index which is sufficiently
large to put it at the end of the section, when composed with the
PorchFest program.  However, this is not very composable or modular.  The goal
will be to correctly compose @code{graphics-program} with
@code{porchfest-program} without changing the source of either.

There are multiple ways to accomplish this.  One is to define a new
rewriter that performs a merge of the two programs, which is perhaps the most
customizable solution.  Another interesting solution is detailed below:
@racketblock[
  (realize (scribble-realizer)
    (ix@ 0 porchfest-program)
    (ix@ 1 graphics-program)
    (|@| [(section look-mom)] (zoom)))
]
This solution uses the merge behavior of the @code{index} coordinate — it
composes the programs by adding a dimension to every @code{index}.  In doing so
we guarantee that the elements of @code{graphics-program} come strictly after
the elements of @code{porchfest-program} in each section.
@linebreak[]

@; The bitmaps embedded below are produced by ./render-graphics.rkt
@; into ./graphics/, so the realized doc can be built without
@; running any of the 2htdp/image helpers here.

@(define-art graphics-program
  (|@| [(section look-mom twinkle)]
       (image "graphics/stars-row.png"))
  (|@| [(section look-mom hot-cross)]
       (image "graphics/buns-grid.png"))
  (|@| [(section look-mom row-row-row)]
       (image "graphics/boat.png")))

@(realize (scribble-realizer #:emit-title? #f
                             #:numbered? #f
                             #:compact? #f
                             #:section-depth 1
                             #:columns 2
                             #:music-dir "porchfest-stars-resources")
   (ix@ 0 porchfest-program)
   (ix@ 1 graphics-program)
   color-program
   (|@| [(section look-mom)] (zoom))
   (rewrite-in-music (clef treble)))

@linebreak[]

A graphic has been added to each section, giving the program a more wholesome
feel.

@subsubsection{New Section}

Finally, we will add a new nursery rhyme to the concert program.  To do this
we'll write a separate concert program containing only "Mary had a Little Lamb".

@racketblock[
  (define-art little-lamb-section
    (|@| [(section little-lamb)]
      (ix--
        (art-title "Mary Had a Little Lamb")
        (bg "lavender")
        (script (stage-direction "Mariette gives an introduction."))
        (image "graphics/lamb.png")
        (music mary-had-a-little-lamb))))]

Sadly we cannot just drop @code{little-lamb-section} into the look-mom section.
The sections that get displayed are controlled by a contextual @code{layout}
object.  A section that is not in the layout is not going to be displayed.

@racketblock[
  (define-art porchfest-program
    (layout look-mom dream-sequence celebration)
    (|@| [(section look-mom)]
      (layout twinkle hot-cross row-row-row)
      ...)
    (|@| [(section dream-sequence)] ...)
    (|@| [(section celebration)] ...))
]

To correctly add this section to the program layout, we use the rewriter
@code{append-section}.  This rewriter expects an identifier and an
@code{#:after} anchor identifier as subforms.  It then looks up the
@code{layout} of the section it is applied to, and appends the identifier to
the layout after the anchor.

@racketblock[
  (realize (scribble-realizer)
    (ix@ 0 porchfest-program)
    (ix@ 1 graphics-program)
    color-program
    (|@| [(section look-mom)]
      little-lamb-section
      (append-section little-lamb
                      #:after hot-cross)
      (zoom)))
]

After the rewrite, look-mom's layout is:

@racketblock[
  (layout twinkle hot-cross #,(bold (racket little-lamb)) row-row-row)
]

The final rendered section looks as follows:
@linebreak[]

@(define-art mary-had-a-little-lamb
   (key d 0 major)
   (voice@ (one)
     (i@ [0 16]
       (seq (note f 1 4) (note e 0 4) (note d 0 4) (note e 0 4)
            (note f 1 4) (note f 1 4) (note f 1 4)
            (note e 0 4) (note e 0 4) (note e 0 4)
            (note f 1 4) (note a 0 4) (note a 0 4))
       (rhythm 1 1 1 1 1 1 2  1 1 2  1 1 2)
       (apply-rhythm))))

@(define-art little-lamb-section
   (|@| [(section little-lamb)]
     (ix--
       (art-title "Mary Had a Little Lamb")
       (bg "lavender")
       (script (stage-direction "Mariette gives an introduction."))
       (image "graphics/lamb.png")
       (music mary-had-a-little-lamb
              ;; lyrics travel inside the music block so they share
              ;; its inner context with the notes (see the same
              ;; pattern in porchfest-program).  `voice@ (one)` tags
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
                             #:section-depth 1
                             #:columns 2
                             #:music-dir "porchfest-little-lamb-resources")
   (ix@ 0 porchfest-program)
   (ix@ 1 graphics-program)
   color-program
   (|@| [(section look-mom)]
     little-lamb-section
     (append-section little-lamb #:after hot-cross)
     (zoom)))

The new song now fits snugly into the program.

@heading{Conclusion and Discussion}

Programmart enables modes of composition and modularity to the area of concert
program construction.  By embedding Tonart and other Arts, it also assumes the
pleasant properties of those languages for itself.  It remains open to further
embeddings which can coordinate dance, lighting, or other performance
disciplines.

To the best of the author's knowledge, no prior system has given such a
treatment to concert programs — word processors and publishing software have
seemed to be enough, cross-industry, for concert-program-like documents.
Whether this indicates a lack of need, or a potential space for development, is
unclear at present.

One non-obvious inspiration for Programmart is APL@~cite[apl-notation-1980],
specifically with respect to multi-dimensional indices.  Art in fact embeds
a small scheme-syntax APL for dealing with multi-dimensional indices, called
@code{ravel} (it takes its name from both the APL operator and the French
composer Maurice Ravel).

Here is a basic example using our inserted section:

@racketblock[
  (realize (scribble-realizer ....)
    little-lamb-section
    (run-apl
      (replicate 
        (lit 2 3 2 1 1) 
        (reverse *ctxt*))))
]

@(realize (scribble-realizer #:emit-title? #f
                             #:numbered? #f
                             #:compact? #f
                             #:section-depth 1
                             #:columns 2
                             #:music-dir "porchfest-hot-cross-apl-resources")
    little-lamb-section
    (run-apl
      (replicate 
        (lit 2 3 2 1 1) 
        (reverse *ctxt*))))

Those who know APL will recognize the forms of @code{run-apl} immediately.
@code{reverse} reverses the order of the elements.  @code{replicate} copies each
element of the section based on the numbers in the @code{lit} array literal.
The only novelty is @code{*ctxt*}, which is a reference to the concert program.

An important future direction for this work is the building of a graphical
editor that can be used to construct concert programs.  Prior work on Tonart
moved from a textual representation to an embedding into existing score
editors@~cite[tonart-farm-2025], which has proven to be a far more efficient
workflow.  The issue for Programmart is: there are no genuine extant concert
program editors to embed into.  This hypothetical editor should be easy to use,
yet still take advantage of the modularity and composability of Programmart.
There is a possibility of making the editor embeddable into DrRacket, using
DrRacket's traditional embedded editors, or the more modern Visual Interactive
Syntax@~cite[visual-2020].  This idea was brought up in a prior publication in
the context of an embeddable score editor but was rejected, not for any other
reason than the sophistication and widespread use of existing score editors, and
the maintenance burden of such an implementation.  A concert program editor, on
the other hand, has fewer needs, suffers from fewer expectations, and can be far
less elaborate, while still being acceptable to professionals.

@linebreak[]

@make-porchfest-note[]
@make-look-mom-note[]

@linebreak[]
