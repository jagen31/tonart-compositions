#lang scribble/acmart @sigplan @10pt

@require{references.rkt}
@require[racket/gui]

@include-abstract{abstract.scrbl}

@keywords{Music}

@; demo.scrbl is structured as a self-contained paper with its own
@; @title{Demo}.  Splicing in the part-blocks and part-parts of its
@; `doc` directly (instead of using @include-section, which would
@; nest everything under "Demo") promotes its sections — Introduction,
@; Exemplar, ... — to be top-level sections (1, 2, ...) of the paper.
@require[(rename-in (only-in "demo.scrbl" doc) [doc demo-doc])
         scribble/core
         scribble/decode]
@(splice (append (part-blocks demo-doc)
                 (part-parts  demo-doc)))

@(define em (email "jagen315@gmail.com"))

@title{The Art of Concert Programming}
@author[#:email em #:affiliation (affiliation #:city "Boston" #:state "MA" #:country "USA")]{Jared Gentner}

@; optional: set the author names in the page headers
@elem[#:style "Sshortauthors"]{J. Gentner}

@(acmConference "FARM '26" "August 24, 2026" "Indianapolis")
@(acmDOI "10.1145/3759162.3759648")
@(acmISBN "979-8-4007-2145-8/25/10")
@ccsdesc[#:number 500]{General and reference~General conference proceedings}
@ccsdesc[#:number 500]{Applied computing~Sound and music computing}

@generate-bibliography[#:sec-title "References"]
