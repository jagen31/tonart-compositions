\version "2.24.0"
\score {
  <<
  \new Staff = "one" \with { instrumentName = "one" } {
    <<
    \new Voice = "one" {
      \clef treble
      \key d \major
      \time 3/4
      d'2. d'2. d'2 e'4 fis'2. fis'2 e'4 fis'2 g'4 a'2.~ a'2. d''4 d''4 d''4 a'4 a'4 a'4 fis'4 fis'4 fis'4 d'4 d'4 d'4 a'2 g'4 fis'2 e'4 d'2.~ d'2.
    }
    >>
  }
  \new Lyrics \lyricsto "one" {
    "Row" "row" "row" "your" "boat" "Gent" "ly" "down" "the" "stream" "Mer" "ri" "ly" "mer" "ri" "ly" "mer" "ri" "ly" "mer" "ri" "ly" "Life" "is" "but" "a" "dream"
  }
  \new Staff = "two" \with { instrumentName = "two" } {
    <<
    \new Voice = "two" {
      \clef treble
      \key d \major
      \time 3/4
      r2. r2. r2. r2. d'2. d'2. d'2 e'4 fis'2. fis'2 e'4 fis'2 g'4 a'2.~ a'2. d''4 d''4 d''4 a'4 a'4 a'4 fis'4 fis'4 fis'4 d'4 d'4 d'4 a'2 g'4 fis'2 e'4 d'2.~ d'2.
    }
    >>
  }
  \new Lyrics \lyricsto "two" {
    "Row" "row" "row" "your" "boat" "Gent" "ly" "down" "the" "stream" "Mer" "ri" "ly" "mer" "ri" "ly" "mer" "ri" "ly" "mer" "ri" "ly" "Life" "is" "but" "a" "dream"
  }
  \new Staff = "three" \with { instrumentName = "three" } {
    <<
    \new Voice = "three" {
      \clef treble
      \key d \major
      \time 3/4
      r2. r2. r2. r2. r2. r2. r2. r2. d'2. d'2. d'2 e'4 fis'2. fis'2 e'4 fis'2 g'4 a'2.~ a'2. d''4 d''4 d''4 a'4 a'4 a'4 fis'4 fis'4 fis'4 d'4 d'4 d'4 a'2 g'4 fis'2 e'4 d'2.~ d'2.
    }
    >>
  }
  \new Lyrics \lyricsto "three" {
    "Row" "row" "row" "your" "boat" "Gent" "ly" "down" "the" "stream" "Mer" "ri" "ly" "mer" "ri" "ly" "mer" "ri" "ly" "mer" "ri" "ly" "Life" "is" "but" "a" "dream"
  }
  >>
  \layout { }
  \midi { }
}
