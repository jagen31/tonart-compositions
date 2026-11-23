\version "2.24.0"
\header { title = "Ditty" }
\score {
  <<
  \new Staff = "lh" \with { instrumentName = "lh" } {
    \new Voice = "lh" {
      g,4 d4 g,4 d4
    }
  }
  \new Staff = "rh" \with { instrumentName = "rh" } {
    \new Voice = "rh" {
      g'8 b'8 d''8 b'8 g'8 b'8 d''8 b'8
    }
  }
  >>
  \layout { }
  \midi { }
}
