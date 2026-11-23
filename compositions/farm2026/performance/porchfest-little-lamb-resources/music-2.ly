\version "2.24.0"
\score {
  <<
  \new Staff = "one" \with { instrumentName = "one" } {
    <<
    \new Voice = "one" {
      \clef treble
      \key d \major
      \time 4/4
      d'4 d'4 a'4 a'4 b'4 b'4 a'2 g'4 g'4 fis'4 fis'4 e'4 e'4 d'2 a'4 a'4 g'4 g'4 fis'4 fis'4 e'2 a'4 a'4 g'4 g'4 fis'4 fis'4 e'2 d'4 d'4 a'4 a'4 b'4 b'4 a'2 g'4 g'4 fis'4 fis'4 e'4 e'4 d'2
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
