\version "2.24.0"
\header { title = "The Lick" }
\score {
  <<
  \new Staff = "lick" \with { instrumentName = "lick" } {
    \new Voice = "lick" {
      d'8 e'8 f'8 g'8 e'8 c'4 d'8
    }
  }
  >>
  \layout { }
  \midi { }
}
