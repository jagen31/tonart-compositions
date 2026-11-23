\version "2.24.0"
\score {
  <<
  \new Staff = "one" \with { instrumentName = "one" } {
    <<
    \new Voice = "one" {
      \clef treble
      \key d \major
      \time 4/4
      fis'2 e'2 d'1 fis'2 e'2 d'1 d'4 d'4 d'4 d'4 e'4 e'4 e'4 e'4 fis'2 e'2 d'1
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
