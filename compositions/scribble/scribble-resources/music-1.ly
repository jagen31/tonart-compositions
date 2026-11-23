\version "2.24.0"
\score {
  <<
  \new Staff = "s" \with { instrumentName = "s" } {
    <<
    \new Voice = "s" {
      c''4 d''4 e''4 c''4
    }
    >>
  }
  \new Staff = "b" \with { instrumentName = "b" } {
    <<
    \new Voice = "b" {
      c4 g,4 c4 g,4
    }
    >>
  }
  >>
  \layout { }
  \midi { }
}
