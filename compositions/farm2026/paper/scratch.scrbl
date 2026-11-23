@section{Appendix: Formalization}

The remainder of the paper formalizes, in PLT Redex, the family of
Art languages used throughout the demo: the parametric core
@code{art}, and the three concrete extensions @code{tonart} (music),
@code{spielart} (scripts), and @code{programmart} (concert programmes).

@subsection{Art}

In Tonart, in Spielart, and in all Art languages, coordinates are attached to notations using the @code{@"@"} form:

Let the following parametric definition define nonterminals @code{tonart-form} and @code{spielart-form} with
their associated objects and coordinates.

@linebreak[]
@(my-bnf
  (list @nonterm{art-form}
        @nonterm{object}
        @nonterm{coord}
        @BNF-seq-lines[
          (list @BNF-seq[open @code{@"@"} @BNF-seq[open @kleenestar[@nonterm{coord}] close]
                @BNF-seq[@kleenestar[@nonterm{art-form}] close]])]))

@linebreak[]

Formalized in PLT Redex@~cite[redex-pldi-2002], the parametric core is

@centered[(language->pict art)]

where machine states @math{(ρ Γ W)} pair a name environment ρ, the
context Γ (a list of committed coordinate-tagged objects), and a work
list W of expressions yet to be evaluated.

@code{commit} just appends a coord-tagged object to Γ:

@centered[(metafunction->pict commit)]

and the small-step reduction relation factors coordinate
composition (@code{@"@"}-merge) into three rules: @code{@"@"}-shadow
(default head-shadow), @code{@"@"}-prepend (no head clash), and
@code{@"@"}-done (outer coords exhausted).  Each language extension
that introduces a new coord head with non-default composition adds
its own clash rule alongside these three.

@centered[(reduction-relation->pict art->)]

The @code{head-of} and @code{has-head?} helpers used by
@code{@"@"}-prepend let it check that outer's first coordinate has no
head-clash in inner without committing to a particular coord
production:

@centered[(metafunction->pict head-of)]
@centered[(metafunction->pict has-head?)]

@linebreak[]


@subsection{Tonart}

Tonart is an extensible language.  For the demonstration we will use a fixed
Tonart language.

@linebreak[]
@(my-bnf 
  (list @nonterm{object}
        @BNF-seq[open @code{note} @nonterm{pitch} @nonterm{accidental} @nonterm{octave} close]
        @BNF-seq-lines[
           (list @BNF-seq[open @code{key} @nonterm{pitch} @nonterm{accidental}])
           (list @hspace[1] @BNF-seq[open @nonterm{quality} close] close)]))
  
@linebreak[]
@(my-bnf 
  (list @nonterm{coord}
        @BNF-seq-lines[
         (list @BNF-seq[open @code{interval}])
         (list @hspace[1] @BNF-seq[open @nonterm{number} @nonterm{number} close] close)]
        @BNF-seq[open @code{voice} @kleenestar[@nonterm{id}] close]
        ))

@linebreak[]

@code{interval} denotes a range of beats.

@code{voice} denotes a musical voice.

@linebreak[]

Formally, Tonart extends Art with the productions

@centered[(language->pict tonart)]

and adds two clash rules to @code{@"@"}-merge — @code{@"@"}-translate for
interval composition (the only non-default merge in Tonart) and
@code{@"@"}-shadow-voice (head-shadow for the voice coord, needed because
listing @code{voice} in the grammar removes it from the generic
@code{ch} pool):

@centered[(reduction-relation->pict tonart->)]

@linebreak[]

@subsection{Spielart}

Spielart is a new language for writing scripts for dramatic works.  It is likewise extensible but for the
demo the following syntax will be observed:

@(my-bnf 
  (list @nonterm{object}
        @BNF-seq[open @code{line} @nonterm{character} @nonterm{text} close]
        @BNF-seq[open @code{stage-direction} @nonterm{text} close]))

@code{line} denotes a line spoken by a character.

@code{stage-direction} denotes an action taken by a character or characters.

@linebreak[]

@(my-bnf 
  (list @nonterm{coord}
        @BNF-seq[open @code{index} @kleenestar[@nonterm{number}] close]
        ))

@code{index} denotes the order in which the lines are delivered.  Like
@code{section} below, @code{index} is a name coordinate: nesting two
of them concatenates their values into a 2-D / 3-D / … index path.

@linebreak[]

Formally, Spielart extends Art with

@centered[(language->pict spielart)]

and adds one clash rule to @code{@"@"}-merge:

@centered[(reduction-relation->pict spielart->)]

@linebreak[]


@subsection{Programmart}

Programmart is the final Art language of the demo, and is used for combining other Arts into a 
concert program.

For the purposes of the demo, our Programmart does not possess any objects.  Instead, it uses
@code{context}s.  A context is an embedding of one Art into another.  The difference between a
context and an object is when an object is evaluated, it simply evaluates to itself, whereas a 
context's sub-forms are evaluated as Art.  The two contexts for today's demo are @code{music}
and @code{script}:

@(my-bnf 
  (list @nonterm{context}
        @BNF-seq[open @code{music} @kleenestar[@nonterm{tonart-form}] close]
        @BNF-seq[open @code{script} @kleenestar[@nonterm{spielart-form}] close]))
@linebreak[]

        
@(my-bnf 
  (list @nonterm{coord}
        @BNF-seq[open @code{index} @kleenestar[@nonterm{number}] close]
        ))
@linebreak[]

Formally, Programmart extends Art with

@centered[(language->pict programmart)]

The @code{section} coordinate is a @emph{name} coordinate: a nested
section concatenates its label onto the outer path rather than
shadowing, so an item nested under one section named @litchar{Outer}
inside another named @litchar{Inner} lands in Γ tagged
@litchar{(section "Outer" "Inner")}.  This is what lets us collapse
the original Porchfest script's @code{art-section} /
@code{art-subsection} object hierarchy into a single name coordinate.

Programmart adds four reduction rules: clash rules for @code{index}
and @code{section} (both name coordinates, both composing by path
concatenation), plus the @code{music} and @code{script} context rules.  Each context sub-evaluates its body
with the appropriate embedded reducer (@code{tonart->} for
@code{music}, @code{spielart->} for @code{script}) and commits the
resulting objects as the context's fields:

@centered[(reduction-relation->pict programmart->)]

@linebreak[]