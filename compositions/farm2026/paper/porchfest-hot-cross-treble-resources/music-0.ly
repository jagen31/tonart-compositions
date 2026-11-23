\version "2.24.0"
\score {
  <<
  \new Staff = "song" \with { instrumentName = "song" } {
    <<
    \new Voice = "song" {
      \clef treble
      \key d \major
      \time 4/4
      fis'2 e'2 d'1 fis'2 e'2 d'1 d'4 d'4 d'4 d'4 e'4 e'4 e'4 e'4 fis'1 e'1 d'1~ d'1
    }
    >>
  }
  >>
  \layout { }
  \midi { }
}
