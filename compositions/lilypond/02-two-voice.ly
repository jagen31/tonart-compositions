\version "2.24.0"
\header { title = "Two-Voice" }
\score {
  <<
  \new Staff = "soprano" \with { instrumentName = "soprano" } {
    \new Voice = "soprano" {
      c''4 d''4 e''4 c''4
    }
  }
  \new Staff = "bass" \with { instrumentName = "bass" } {
    \new Voice = "bass" {
      c4 g,4 c4 g,4
    }
  }
  >>
  \layout { }
  \midi { }
}
