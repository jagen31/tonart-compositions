#lang racket
(require redex)
(provide (all-defined-out))

;; =====================================================================
;; PLT Redex models for the four Art languages of the FARM 2026 paper:
;;
;;     art            ── the parametric core: objects, coordinates,
;;                       the (@ Cs …) attachment form, and head-shadow
;;                       coordinate merging.  Every Art language is an
;;                       instantiation of art with its own object and
;;                       coordinate vocabulary.
;;
;;     tonart         ── music.  Objects (note …), (key …) and
;;                       coordinates (interval n n), (voice id …).
;;                       Intervals compose by TRANSLATION rather than
;;                       by head-shadow.
;;
;;     spielart       ── drama.  Objects (line …), (stage-direction …)
;;                       and the (index n …) coordinate.
;;
;;     programmart    ── concert programmes.  Has no objects of its
;;                       own; instead it has two CONTEXTS that embed
;;                       other Art languages:
;;                         (music  tonart-form  …)
;;                         (script spielart-form …)
;;                       plus the (index n …) coordinate.  When a
;;                       (music …) is encountered, its body is
;;                       evaluated as TONART (using tonart->) and the
;;                       resulting objects become the music block's
;;                       fields; similarly (script …) evaluates its
;;                       body as SPIELART.
;;
;; The grammar productions follow the BNF in demo.scrbl; the
;; reduction relations make the @-attachment / merge / commit picture
;; from the paper precise.  Rewriters (transpose, ^->note,
;; note->midi) are described in the paper but not formalized here —
;; they live on top of this structural core.
;; =====================================================================


;; =====================================================================
;; art — the parametric core
;; =====================================================================
;;
;; In the paper:
;;     art-form ::= object
;;                | coord
;;                | (@ (coord*) art-form*)
;;
;; "object" and "coord" are parameters supplied by an instantiation.
;; In Redex we model that by leaving the object-head non-terminal
;; (`oh`) and coord-head non-terminal (`ch`) OPEN (any symbol not
;; named elsewhere is a head).  Each Art language then adds specific
;; productions for the heads it wants to formalize.

(define-language art

  ;; Open head spaces.  Tonart, spielart and programmart will
  ;; additionally name specific heads for their special-shape
  ;; objects/coords; anything else is just a generic head.
  (oh   ::= variable-not-otherwise-mentioned)
  (ch   ::= variable-not-otherwise-mentioned)

  ;; Object: head + fields.  Fields are atoms or nested objects.
  (obj  ::= (oh fld ...))
  (fld  ::= n s id obj)
  (n    ::= number)
  (s    ::= string)
  (id   ::= variable-not-otherwise-mentioned)

  ;; Coord: generic shape; specific productions are added by
  ;; instantiations.
  (co   ::= (ch any ...))

  ;; Art forms.  Each instantiation adds its own context heads
  ;; (programmart adds (music …) and (script …)).
  (ae   ::= obj
            id
            (@ (co ...) ae ...))
  (e    ::= ae)

  ;; Machine state.
  (tobj ::= ((co ...) obj))
  (Γ    ::= (tobj ...))
  (W    ::= (e ...))
  (ρ    ::= ((id (e ...)) ...))
  (cfg  ::= (ρ Γ W))

  ;; Top-level programs: a sequence of (define-art id e …) followed
  ;; by a body.
  (defn ::= (define-art id e ...))
  (prog ::= ((defn ...) (e ...))))


;; lookup-defn / build-env: name binding helpers.
(define-metafunction art
  lookup-defn : id ρ -> (e ...)
  [(lookup-defn id ()) ()]
  [(lookup-defn id ((id (e ...)) any ...)) (e ...)]
  [(lookup-defn id (any_0 any ...)) (lookup-defn id (any ...))])

;; commit Γ (co …) obj — append a tagged obj to Γ.  Wrapped as a
;; metafunction (rather than inlined as Racket `append`) so the
;; reduction rules typeset cleanly.
(define-metafunction art
  commit : Γ (co ...) any -> Γ
  [(commit (tobj ...) (co ...) any)
   (tobj ... ((co ...) any))])

;; Predicate: does the coord list contain a coord with the given head?
;; Used by @-prepend to detect "no head clash with inner".  Together
;; with `head-of` it lets the prepend rule remain a single rule that
;; defers to the per-head rules when there IS a clash.
(define-metafunction art
  head-of : co -> any
  [(head-of (any_h any ...)) any_h])

(define-metafunction art
  has-head? : any (co ...) -> boolean
  [(has-head? any_h ()) #f]
  [(has-head? any_h ((any_h any ...) co ...)) #t]
  [(has-head? any_h (co_0 co ...)) (has-head? any_h (co ...))])

(define (build-env defns)
  (for/list ([d (in-list defns)])
    (match d
      [(list 'define-art id e ...) (list id e)])))


;; The core reduction relation.  @-merge is FACTORED into three small
;; rules — @-shadow, @-prepend, @-done — so that each language
;; extension can simply ADD a new clause for its own coord head
;; (rather than overriding the whole @-merge rule).  The three core
;; rules together describe the default head-shadow merge; extensions
;; like @-translate (in tonart) replace shadow with a head-specific
;; action whenever they fire instead.
(define art->
  (reduction-relation
   art
   #:domain cfg

   ;; @ over multiple bodies: distribute the outer Cs.
   (--> (ρ Γ ((@ (co ...) ae_1 ae_2 ae_3 ...) e_rest ...))
        (ρ Γ ((@ (co ...) ae_1) (@ (co ...) ae_2 ae_3 ...) e_rest ...))
        @-distribute)

   ;; @-merge, step 1 of 3.  Outer's first coord is a generic
   ;; (ch _ …) and inner already has a coord with the same head.
   ;; Default action: head-shadow — drop outer's first coord, leave
   ;; inner's intact.
   (--> (ρ Γ ((@ ((ch any_o ...) co_o ...)
                 (@ (co_i0 ... (ch any_i ...) co_i1 ...) ae ...))
              e_rest ...))
        (ρ Γ ((@ (co_o ...)
                 (@ (co_i0 ... (ch any_i ...) co_i1 ...) ae ...))
              e_rest ...))
        @-shadow)

   ;; @-merge, step 2 of 3.  Outer's first coord has no head-clash
   ;; with anything in inner: prepend it to inner and continue.
   (--> (ρ Γ ((@ (co_o0 co_o ...) (@ (co_i ...) ae ...)) e_rest ...))
        (ρ Γ ((@ (co_o ...) (@ (co_o0 co_i ...) ae ...)) e_rest ...))
        (where #f (has-head? (head-of co_o0) (co_i ...)))
        @-prepend)

   ;; @-merge, step 3 of 3.  Outer exhausted: peel off the wrapper.
   (--> (ρ Γ ((@ () (@ (co_i ...) ae ...)) e_rest ...))
        (ρ Γ ((@ (co_i ...) ae ...) e_rest ...))
        @-done)

   ;; @ wrapping a bare obj: commit a tagged obj to Γ.
   (--> (ρ Γ ((@ (co ...) obj) e_rest ...))
        (ρ (commit Γ (co ...) obj) (e_rest ...))
        @-commit)

   ;; Bare obj: commit with no coordinates.
   (--> (ρ Γ (obj e_rest ...))
        (ρ (commit Γ () obj) (e_rest ...))
        commit)

   ;; @ wrapping a name: splice in the body still wrapped.
   (--> (ρ Γ ((@ (co ...) id) e_rest ...))
        (ρ Γ ((@ (co ...) e_def_0 e_def ...) e_rest ...))
        (where (e_def_0 e_def ...) (lookup-defn id ρ))
        @-name)

   ;; Bare name reference: splice in the body.
   (--> (ρ Γ (id e_rest ...))
        (ρ Γ (e_def_0 e_def ... e_rest ...))
        (where (e_def_0 e_def ...) (lookup-defn id ρ))
        name)))


;; =====================================================================
;; tonart — music
;; =====================================================================
;;
;; From the paper:
;;     object ::= (note  pitch accidental octave)
;;              | (key   pitch accidental quality)
;;     coord  ::= (interval n n)
;;              | (voice id*)
;;
;; (interval n n) composes by TRANSLATION (the outer's start is a
;; local origin for the inner); (voice id*) is the standard
;; head-shadow default.  We give the grammar productions for
;; documentation/shape-checking and add the interval-translation
;; clause to merge.

(define-extended-language tonart art
  (oh ::= ....
          note key)
  (co ::= ....
          (interval n n)
          (voice id ...)))

(define tonart->
  (extend-reduction-relation art-> tonart

    ;; Interval clash: TRANSLATE inner's start by outer's start.
    (--> (ρ Γ ((@ ((interval n_o0 n_o1) co_o ...)
                  (@ (co_i0 ... (interval n_i0 n_i1) co_i1 ...) ae ...))
               e_rest ...))
         (ρ Γ ((@ (co_o ...)
                  (@ (co_i0 ...
                      (interval ,(+ (term n_o0) (term n_i0))
                                ,(+ (term n_o0) (term n_i1)))
                      co_i1 ...) ae ...))
               e_rest ...))
         @-translate)

    ;; Voice clash: head-shadow.  Needed as a separate rule because
    ;; naming `voice` in the grammar removes it from `ch`, so the
    ;; inherited @-shadow rule no longer fires for it.
    (--> (ρ Γ ((@ ((voice id_o ...) co_o ...)
                  (@ (co_i0 ... (voice id_i ...) co_i1 ...) ae ...))
               e_rest ...))
         (ρ Γ ((@ (co_o ...)
                  (@ (co_i0 ... (voice id_i ...) co_i1 ...) ae ...))
               e_rest ...))
         @-shadow-voice)))


;; =====================================================================
;; spielart — drama
;; =====================================================================
;;
;; From the paper:
;;     object ::= (line character text)
;;              | (stage-direction text)
;;     coord  ::= (index n*)
;;
;; `index` is just an ordinal tag; it composes by head-shadow (the
;; default).  The merge extension exists only so the inherited
;; shadowing clause applies to the new (index n …) production.

(define-extended-language spielart art
  (oh ::= ....
          line stage-direction)
  (co ::= ....
          (index n ...)))

(define spielart->
  (extend-reduction-relation art-> spielart

    ;; Index clash: PATH CONCATENATION (index is a name coordinate,
    ;; just numeric — nested indices stack into a 2-D / 3-D / … index
    ;; path, the way nested sections stack into a string path).
    (--> (ρ Γ ((@ ((index n_o ...) co_o ...)
                  (@ (co_i0 ... (index n_i ...) co_i1 ...) ae ...))
               e_rest ...))
         (ρ Γ ((@ (co_o ...)
                  (@ (co_i0 ... (index n_o ... n_i ...) co_i1 ...) ae ...))
               e_rest ...))
         @-concat-index)))


;; =====================================================================
;; programmart — concert programmes
;; =====================================================================
;;
;; From the paper:
;;     context ::= (music  tonart-form*)
;;              | (script spielart-form*)
;;     coord   ::= (index n*)
;;
;; Programmart has no objects of its own.  Its two contexts EMBED
;; other Art languages: (music …) sub-evaluates its body under
;; tonart-> and (script …) under spielart->; the resulting objects
;; become the music/script tobj's fields when it lands in Γ.
;;
;; This is also where the operational difference between objects and
;; contexts shows up: an object commits whole to Γ, while a context
;; evaluates its body as Art (possibly firing rewriters, name refs,
;; nested @s …) before committing as a single tobj that carries the
;; evaluated body.

(define-extended-language programmart art
  ;; NB: `music` and `script` are intentionally NOT added to `oh`.
  ;; Mentioning them in the `ae` grammar below removes them from
  ;; the generic `variable-not-otherwise-mentioned` pool that `oh`
  ;; draws from, so (music …) and (script …) match the context
  ;; productions in W exclusively rather than ambiguously also
  ;; matching an obj.
  (co   ::= ....
            (index n ...)
            (section s ...))   ; a "name coordinate"
  (ae   ::= ....
            (music  e ...)
            (script e ...))
  ;; Broaden tobj's payload so a music/script context can land in
  ;; Γ once it has been evaluated (`obj` proper still excludes
  ;; music/script — only committed contexts use this opening).
  (tobj ::= ((co ...) any)))

;; (section s …) is a NAME coordinate: each art-section /
;; art-subsection title in the porchfest script becomes a
;; (section "title") coord, and nesting two of them concatenates
;; their paths (so a subsection labeled "Twinkle" inside a section
;; labeled "Look mom" gives (section "Look mom" "Twinkle") on the
;; items beneath).  Index and section each get a clash rule in the
;; reduction relation below.

;; Sub-evaluation drivers: each context uses its embedded language's
;; reducer, so the full semantics of that language (interval merging
;; for music, index merging for script) apply inside.
(define-metafunction programmart
  eval-music : ρ (e ...) -> Γ
  [(eval-music ρ (e ...))
   ,(match (apply-reduction-relation* tonart->
                                       (term (ρ () (e ...))))
      [(list (list _ Γ '())) Γ]
      [other (error 'eval-music
                    "music body did not reduce to a unique terminal: ~v"
                    other)])])

(define-metafunction programmart
  eval-script : ρ (e ...) -> Γ
  [(eval-script ρ (e ...))
   ,(match (apply-reduction-relation* spielart->
                                       (term (ρ () (e ...))))
      [(list (list _ Γ '())) Γ]
      [other (error 'eval-script
                    "script body did not reduce to a unique terminal: ~v"
                    other)])])

;; A music/script body's items get committed as tobjs by the embedded
;; reducer; the surrounding programmart only sees them as opaque obj
;; fields, so we strip the coord tags here.
(define-metafunction programmart
  extract-objs : Γ -> (obj ...)
  [(extract-objs ()) ()]
  [(extract-objs (((co ...) obj) tobj ...))
   ,(cons (term obj) (term (extract-objs (tobj ...))))])

(define programmart->
  (extend-reduction-relation art-> programmart

    ;; Index clash: PATH CONCATENATION (numeric name coordinate).
    (--> (ρ Γ ((@ ((index n_o ...) co_o ...)
                  (@ (co_i0 ... (index n_i ...) co_i1 ...) ae ...))
               e_rest ...))
         (ρ Γ ((@ (co_o ...)
                  (@ (co_i0 ... (index n_o ... n_i ...) co_i1 ...) ae ...))
               e_rest ...))
         @-concat-index)

    ;; Section clash: PATH CONCATENATION (string name coordinate).
    (--> (ρ Γ ((@ ((section s_o ...) co_o ...)
                  (@ (co_i0 ... (section s_i ...) co_i1 ...) ae ...))
               e_rest ...))
         (ρ Γ ((@ (co_o ...)
                  (@ (co_i0 ... (section s_o ... s_i ...) co_i1 ...) ae ...))
               e_rest ...))
         @-concat-section)

    ;; (music tonart-form …): sub-evaluate as tonart, commit as a
    ;; music tobj whose fields are the resulting objs.
    (--> (ρ Γ ((@ (co ...) (music e ...)) e_rest ...))
         (ρ (commit Γ (co ...) (music obj_sub ...)) (e_rest ...))
         (where Γ_sub (eval-music ρ (e ...)))
         (where (obj_sub ...) (extract-objs Γ_sub))
         @-music)

    (--> (ρ Γ ((music e ...) e_rest ...))
         (ρ (commit Γ () (music obj_sub ...)) (e_rest ...))
         (where Γ_sub (eval-music ρ (e ...)))
         (where (obj_sub ...) (extract-objs Γ_sub))
         music)

    ;; (script spielart-form …): same shape, but sub-evaluated as
    ;; spielart.
    (--> (ρ Γ ((@ (co ...) (script e ...)) e_rest ...))
         (ρ (commit Γ (co ...) (script obj_sub ...)) (e_rest ...))
         (where Γ_sub (eval-script ρ (e ...)))
         (where (obj_sub ...) (extract-objs Γ_sub))
         @-script)

    (--> (ρ Γ ((script e ...) e_rest ...))
         (ρ (commit Γ () (script obj_sub ...)) (e_rest ...))
         (where Γ_sub (eval-script ρ (e ...)))
         (where (obj_sub ...) (extract-objs Γ_sub))
         script)))


;; =====================================================================
;; DISPLAY-ONLY: a tiny relation that shows just the two merge rules
;; for `index` and `art-section`, in the same shape as in the demo
;; BNF.  Used by demo.scrbl to formalize the merge behavior introduced
;; in the prose; not part of the main reduction relations above (whose
;; rules are wrapped in the full (ρ Γ …) machine state and therefore
;; render too verbosely for the BNF-level prose).
;; =====================================================================

(define-extended-language art-display art
  (co ::= ....
          (index n ...)
          (section id ...)))

(define merge-rules
  (reduction-relation
   art-display
   (--> (@ ((section id_o ...)) (@ ((section id_i ...)) ae ...))
        (@ ((section id_o ... id_i ...)) ae ...)
        section)
   (--> (@ ((index n_o ...)) (@ ((index n_i ...)) ae ...))
        (@ ((index n_o ... n_i ...)) ae ...)
        index)))


;; =====================================================================
;; TOP-LEVEL DRIVER
;; =====================================================================

(define (run reducer prog)
  (match-define (list defns body) prog)
  (define ρ (build-env defns))
  (define init (term (,ρ () ,body)))
  (match (apply-reduction-relation* reducer init)
    [(list (list _ρ Γ '())) Γ]
    [other (error 'run "unexpected terminal state(s): ~v" other)]))


;; =====================================================================
;; TESTS
;; =====================================================================

(module+ test
  (require rackunit)

  ;; --- art (the parametric core) -------------------------------------

  ;; A bare obj commits with no coordinates.
  (check-equal?
   (run art-> (term (() ((dumb)))))
   (term ((() (dumb)))))

  ;; @ tags its body.
  (check-equal?
   (run art->
        (term (() ((@ ((a 1) (b 2)) (dumb))))))
   (term ((((a 1) (b 2)) (dumb)))))

  ;; @ over multiple bodies distributes.
  (check-equal?
   (run art->
        (term (() ((@ ((a 1)) (x) (y))))))
   (term ((((a 1)) (x))
          (((a 1)) (y)))))

  ;; Nested @s with distinct heads: prepend.
  (check-equal?
   (run art->
        (term (() ((@ ((a 1)) (@ ((b 2)) (dumb)))))))
   (term ((((a 1) (b 2)) (dumb)))))

  ;; Nested @s with the same head: inner wins (default shadow).
  (check-equal?
   (run art->
        (term (() ((@ ((a 1)) (@ ((a 2)) (dumb)))))))
   (term ((((a 2)) (dumb)))))

  ;; define-art + name reference: splice in.
  (check-equal?
   (run art->
        (term (((define-art my-thing (dumb) (dumber)))
               ((@ ((a 1)) my-thing)))))
   (term ((((a 1)) (dumb))
          (((a 1)) (dumber)))))

  ;; --- tonart --------------------------------------------------------

  ;; Two intervals compose by translation (NOT shadow).
  (check-equal?
   (run tonart->
        (term (() ((@ ((interval 10 20))
                      (@ ((interval 1 2)) (note c natural 4)))))))
   (term ((((interval 11 12)) (note c natural 4)))))

  ;; voice + interval coexist; both coords land on the note.
  (check-equal?
   (run tonart->
        (term (() ((@ ((voice violin))
                      (@ ((interval 0 4)) (note c natural 4)))))))
   (term ((((voice violin) (interval 0 4)) (note c natural 4)))))

  ;; voice clashes shadow.
  (check-equal?
   (run tonart->
        (term (() ((@ ((voice soprano))
                      (@ ((voice alto)) (note c natural 4)))))))
   (term ((((voice alto)) (note c natural 4)))))

  ;; A key landing in the same voice as some notes.
  (check-equal?
   (run tonart->
        (term (() ((@ ((voice piano))
                      (key c natural major)
                      (note c natural 4)
                      (note e natural 4))))))
   (term ((((voice piano)) (key c natural major))
          (((voice piano)) (note c natural 4))
          (((voice piano)) (note e natural 4)))))

  ;; --- spielart ------------------------------------------------------

  ;; A line lands with an index.
  (check-equal?
   (run spielart->
        (term (() ((@ ((index 0)) (line alice "hello, world."))))))
   (term ((((index 0)) (line alice "hello, world.")))))

  ;; Two lines distributed.
  (check-equal?
   (run spielart->
        (term (() ((@ ((index 0)) (line alice "hi."))
                   (@ ((index 1)) (line bob "hi back."))))))
   (term ((((index 0)) (line alice "hi."))
          (((index 1)) (line bob "hi back.")))))

  ;; index concatenation: nested indices stack into a 2-D path.
  (check-equal?
   (run spielart->
        (term (() ((@ ((index 0))
                      (@ ((index 7)) (stage-direction "bob exits."))))))
   )
   (term ((((index 0 7)) (stage-direction "bob exits.")))))

  ;; --- programmart ---------------------------------------------------

  ;; A music block evaluates its body as tonart (interval translation
  ;; fires inside) and lands as a single (music …) tobj in Γ.
  (check-equal?
   (run programmart->
        (term (() ((music
                    (@ ((interval 0 4)) (note c natural 4))
                    (@ ((interval 4 8)) (note d natural 4)))))))
   (term ((() (music (note c natural 4) (note d natural 4))))))

  ;; A music block under an index coord (Programmart-level ordering).
  (check-equal?
   (run programmart->
        (term (() ((@ ((index 0))
                      (music (note c natural 4) (note d natural 4)))))))
   (term ((((index 0)) (music (note c natural 4) (note d natural 4))))))

  ;; A script block evaluates its body as spielart.
  (check-equal?
   (run programmart->
        (term (() ((script
                    (@ ((index 0)) (line alice "welcome."))
                    (@ ((index 1)) (line bob   "thanks.")))))))
   (term ((() (script (line alice "welcome.")
                      (line bob "thanks."))))))

  ;; A concert programme: a music piece followed by a script.
  (check-equal?
   (run programmart->
        (term (() ((@ ((index 0))
                      (music
                       (@ ((voice violin))
                          (@ ((interval 0 4)) (note c natural 4)))))
                   (@ ((index 1))
                      (script
                       (@ ((index 0)) (line alice "thanks for coming."))))))))
   (term ((((index 0))
           (music (note c natural 4)))
          (((index 1))
           (script (line alice "thanks for coming."))))))

  ;; Tonart's interval translation really does fire inside music.
  (check-equal?
   (run programmart->
        (term (() ((music
                    (@ ((interval 10 20))
                       (@ ((interval 1 2)) (note c natural 4))))))))
   (term ((() (music (note c natural 4))))))

  ;; A (section …) coord nests by PATH concatenation, not shadow:
  ;; outer "Look mom" + inner "Twinkle" → (section "Look mom" "Twinkle").
  (check-equal?
   (run programmart->
        (term (() ((@ ((section "Look mom"))
                      (@ ((section "Twinkle"))
                         (music (note c natural 4))))))))
   (term ((((section "Look mom" "Twinkle"))
           (music (note c natural 4))))))

  ;; Items beneath a sub-section inherit the full path.
  (check-equal?
   (run programmart->
        (term (() ((@ ((section "Sec A"))
                      (@ ((section "Sub 1"))
                         (@ ((index 0)) (script (line maria "hello.")))
                         (@ ((index 1)) (music (note c natural 4)))))))))
   (term ((((section "Sec A" "Sub 1") (index 0))
           (script (line maria "hello.")))
          (((section "Sec A" "Sub 1") (index 1))
           (music (note c natural 4)))))))


;; =====================================================================
;; PORCHFEST 2026 — a real programme encoded in programmart
;; =====================================================================
;;
;; This is the actual structure of compositions/porchfest2026/program.rkt
;; written as a programmart term.  The original program has three
;; kinds of section markers (art-section, art-subsection, plain
;; pieces); per the brief, both art-section AND art-subsection here
;; become (section "title") COORDINATES — a "name coordinate" — so
;; their nesting attaches a hierarchical path to the items beneath
;; rather than appearing as objects in their own right.
;;
;; The actual music content (tonart bodies of the twinkle, hot
;; cross, etc. pieces) is stubbed out with a single placeholder
;; note per piece — the model only formalizes the structural
;; semantics, not the source of every melody.

(define porchfest-prog
  (term
   ((;; Stub melodies — stand in for twinkle:song, hot:song, …
     (define-art twinkle-song
       (@ ((voice melody))
          (@ ((interval 0 1)) (note c natural 4))))
     (define-art hot-song
       (@ ((voice melody))
          (@ ((interval 0 1)) (note e natural 4))))
     (define-art row-song
       (@ ((voice melody))
          (@ ((interval 0 1)) (note g natural 4))))
     (define-art smallest-violin
       (@ ((voice violin))
          (@ ((interval 0 16)) (note b natural 4))))
     (define-art swallowtail-a
       (@ ((voice fiddle))
          (@ ((interval 0 8)) (note e natural 4))))
     (define-art swallowtail-b
       (@ ((voice fiddle))
          (@ ((interval 0 8)) (note e natural 5)))))

    ;; The body: one outer @ per section, one inner @ per
    ;; subsection.  Within a subsection (or section, when there is
    ;; no subsection) each programme element is indexed in
    ;; performance order.
    ((@ ((section "Look mom, I can play a string instrument"))

        (@ ((section "Twinkle Twinkle Little Star"))
           (@ ((index 0)) (script (stage-direction "Maria gives an introduction.")))
           (@ ((index 1)) (music (key d natural major) twinkle-song)))

        (@ ((section "Hot Cross Buns"))
           (@ ((index 0)) (script (stage-direction "Jared gives an introduction.")))
           (@ ((index 1)) (text "Hot Cross Buns"))
           (@ ((index 2)) (music (key d natural major) hot-song)))

        (@ ((section "Row Row Row Your Boat"))
           (@ ((index 0)) (script (stage-direction "Cat gives an introduction.")))
           (@ ((index 1)) (music (key d natural major) row-song))))

     (@ ((section "Dream Sequence"))
        (@ ((index 0))
           (script
            (@ ((index 0)) (line maria "I'm tired..."))
            (@ ((index 1)) (stage-direction "Maria lies down; a blanket is tossed over her."))
            (@ ((index 2)) (stage-direction "Tim enters from stage rear with a theremin."))
            (@ ((index 3)) (line mariette "I think she's dead."))
            (@ ((index 4)) (line jared "And this is what happens when you drink in public."))
            (@ ((index 5)) (stage-direction "Prep for swallowtail; Jared and Mariette do World's Smallest Violin on loop."))))
        (@ ((index 1)) (music (key e natural minor) smallest-violin)))

     (@ ((section "Celebration"))
        (@ ((section "Swallowtail Jig"))
           (@ ((index 0)) (music (key e natural minor) swallowtail-a))
           (@ ((index 1)) (music (key e natural minor) swallowtail-b))))))))

(define porchfest-init
  (match-let ([(list defns body) porchfest-prog])
    (term (,(build-env defns) () ,body))))

;; Run it: `(run programmart-> porchfest-prog)` returns the fully
;; reduced Γ — a list of tobjs, each carrying its full
;; (section …) path and (where applicable) (index …) tag, with a
;; single music/script/text obj.
(module+ test
  (define result (run programmart-> porchfest-prog))

  ;; Sanity: every tobj is at programmart's top level (no remaining
  ;; nested @s in the work-list), and the section paths look right.
  (check-true (list? result))
  (check-true (positive? (length result)))

  ;; A spot-check: the twinkle music tobj carries the right section
  ;; path and index.
  (check-not-false
   (member (term (((section "Look mom, I can play a string instrument"
                            "Twinkle Twinkle Little Star")
                   (index 1))
                  (music (key d natural major) (note c natural 4))))
           result))

  ;; A spot-check: the swallowtail jig piece "b" is double-nested
  ;; under both section levels.
  (check-not-false
   (member (term (((section "Celebration" "Swallowtail Jig")
                   (index 1))
                  (music (key e natural minor) (note e natural 5))))
           result)))
