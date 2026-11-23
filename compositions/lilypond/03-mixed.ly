\version "2.24.0"
\header { title = "Mixed" }
\score {
  <<
  \new Staff = "lead" \with { instrumentName = "lead" } {
    \new Voice = "lead" {
      cis'4 d'4. r8 ees'4
    }
  }
  \new Staff = "pad" \with { instrumentName = "pad" } {
    \new Voice = "pad" {
      r1
    }
  }
  >>
  \layout { }
  \midi { }
}
