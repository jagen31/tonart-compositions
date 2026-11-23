\version "2.24.0"
\score {
  <<
  \new Staff = "two" \with { instrumentName = "two" } {
    <<
    \new Voice = "two" {
      \clef treble
      \key d \major
      \time 3/4
      r2. r2. r2. r2. f'2. f'2. f'2 g'4 a'2. a'2 g'4 a'2 bes'4 c''2.~ c''2. f''4 f''4 f''4 c''4 c''4 c''4 a'4 a'4 a'4 f'4 f'4 f'4 c''2 bes'4 a'2 g'4 f'2.~ f'2.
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
      r2. r2. r2. r2. r2. r2. r2. r2. f'2. f'2. f'2 g'4 a'2. a'2 g'4 a'2 bes'4 c''2.~ c''2. f''4 f''4 f''4 c''4 c''4 c''4 a'4 a'4 a'4 f'4 f'4 f'4 c''2 bes'4 a'2 g'4 f'2.~ f'2.
    }
    >>
  }
  \new Lyrics \lyricsto "three" {
    "Row" "row" "row" "your" "boat" "Gent" "ly" "down" "the" "stream" "Mer" "ri" "ly" "mer" "ri" "ly" "mer" "ri" "ly" "mer" "ri" "ly" "Life" "is" "but" "a" "dream"
  }
  \new Staff = "song" \with { instrumentName = "song" } {
    <<
    \new Voice = "song" {
      \clef treble
      \key d \major
      \time 3/4
      f'2. f'2. f'2 g'4 a'2. a'2 g'4 a'2 bes'4 c''2.~ c''2. f''4 f''4 f''4 c''4 c''4 c''4 a'4 a'4 a'4 f'4 f'4 f'4 c''2 bes'4 a'2 g'4 f'2.~ f'2.
    }
    >>
  }
  >>
  \layout { }
  \midi { }
}
