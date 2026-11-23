\version "2.24.0"
\score {
  <<
  \new Staff = "song" \with { instrumentName = "song" } {
    <<
    \new Voice = "song" {
      \clef treble
      \key d \major
      \time 3/4
      f'2. f'2. f'2 g'4 a'2. \mark \markup { \musicglyph #"scripts.segno" } a'2 g'4 a'2 bes'4 c''2.~ c''2. \mark \markup { \musicglyph #"scripts.segno" } f''4 f''4 f''4 c''4 c''4 c''4 a'4 a'4 a'4 f'4 f'4 f'4 c''2 bes'4 a'2 g'4 f'2.~ f'2.
    }
    >>
  }
  >>
  \layout { }
  \midi { }
}
