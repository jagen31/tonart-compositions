\version "2.24.0"
\score {
  <<
  \new Staff = "song" \with { instrumentName = "song" } {
    <<
    \new Voice = "song" {
      \clef bass
      \key d \major
      \time 4/4
      fis2 e2 d1 fis2 e2 d1 d4 d4 d4 d4 e4 e4 e4 e4 fis1 e1 d1~ d1
    }
    >>
  }
  >>
  \layout { }
  \midi { }
}
