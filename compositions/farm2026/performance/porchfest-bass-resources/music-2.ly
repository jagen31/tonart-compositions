\version "2.24.0"
\score {
  <<
  \new Staff = "one" \with { instrumentName = "one" } {
    <<
    \new Voice = "one" {
      \clef bass
      \key d \major
      \time 4/4
      d4 d4 a4 a4 b4 b4 a2 g4 g4 fis4 fis4 e4 e4 d2 a4 a4 g4 g4 fis4 fis4 e2 a4 a4 g4 g4 fis4 fis4 e2 d4 d4 a4 a4 b4 b4 a2 g4 g4 fis4 fis4 e4 e4 d2
    }
    >>
  }
  \new Lyrics \lyricsto "one" {
    "Twin" "kle" "twin" "kle" "lit" "tle" "star" "How" "I" "won" "der" "what" "you" "are" "Up" "a" "bove" "the" "world" "so" "high" "Like" "a" "dia" "mond" "in" "the" "sky" "Twin" "kle" "twin" "kle" "lit" "tle" "star" "How" "I" "won" "der" "what" "you" "are"
  }
  >>
  \layout { }
  \midi { }
}
