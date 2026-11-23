\version "2.24.0"
\score {
  <<
  \new Staff = "s" \with { instrumentName = "s" } {
    <<
    \new Voice = "s" {
      c'4 d'4 e'4 f'4 g'4 f'4 e'4 d'4
    }
    >>
  }
  >>
  \layout { }
  \midi { }
}
