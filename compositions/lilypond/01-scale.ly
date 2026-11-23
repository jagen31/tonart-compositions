\version "2.24.0"
\header { title = "C Major Scale" }
\score {
  <<
  \new Staff = "right-hand" \with { instrumentName = "right-hand" } {
    \new Voice = "right-hand" {
      c'8 d'8 e'8 f'8 g'8 a'8 b'8 c''8
    }
  }
  >>
  \layout { }
  \midi { }
}
