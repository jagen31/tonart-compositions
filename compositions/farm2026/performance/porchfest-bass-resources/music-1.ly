\version "2.24.0"
\score {
  <<
  \new Staff = "one" \with { instrumentName = "one" } {
    <<
    \new Voice = "one" {
      \clef bass
      \key d \major
      \time 3/4
      d2. d2. d2 e4 fis2. \mark \markup { \musicglyph #"scripts.segno" } fis2 e4 fis2 g4 a2.~ a2. \mark \markup { \musicglyph #"scripts.segno" } d'4 d'4 d'4 a4 a4 a4 fis4 fis4 fis4 d4 d4 d4 a2 g4 fis2 e4 d2.~ d2.
    }
    >>
  }
  \new Lyrics \lyricsto "one" {
    "Row" "row" "row" "your" "boat" "Gent" "ly" "down" "the" "stream" "Mer" "ri" "ly" "mer" "ri" "ly" "mer" "ri" "ly" "mer" "ri" "ly" "Life" "is" "but" "a" "dream"
  }
  >>
  \layout { }
  \midi { }
}
