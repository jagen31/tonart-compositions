\version "2.24.0"
\score {
  <<
  \new Staff = "one" \with { instrumentName = "one" } {
    <<
    \new Voice = "one" {
      \clef bass
      \key d \major
      \time 4/4
      fis2 e2 d1 fis2 e2 d1 d4 d4 d4 d4 e4 e4 e4 e4 fis2 e2 d1
    }
    >>
  }
  \new Lyrics \lyricsto "one" {
    "Hot" "cross" "buns" "Hot" "cross" "buns" "One" "a" "pen" "ny" "two" "a" "pen" "ny" "Hot" "cross" "buns"
  }
  >>
  \layout { }
  \midi { }
}
