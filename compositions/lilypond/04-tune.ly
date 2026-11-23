\version "2.24.0"
\header { title = "D-minor Tune" }
\score {
  <<
  \new Staff = "melody" \with { instrumentName = "melody" } {
    \new Voice = "melody" {
      d4 e4 f4 g4 a4 g4 f4 d4
    }
  }
  >>
  \layout { }
  \midi { }
}
