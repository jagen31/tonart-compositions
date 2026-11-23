\version "2.24.0"
\score {
  <<
  \new Staff = "one" \with { instrumentName = "one" } {
    <<
    \new Voice = "one" {
      \key e \minor
      \time 6/8
      \partial 2
      r2 r2. r2. r2. r2. r2. r2. r2. r2. r4 b'8 \break cis''8 d''8 e''8~ e''8 fis''8 e''4 fis''8 e''8 d''8 b'8 b'8 cis''8 d''8 e''8~ e''8 fis''8 e''8 d''8 b'8 d''8~ d''8 b'8 b'8 cis''8 d''8 e''8~ e''8 fis''8 e''4 fis''8 e''8 d''8 b'8 d''8 cis''8 d''8 a'8 g'8 fis'8 g'8 e'8 e'8 e'8~ e'8 r8
    }
    >>
  }
  >>
  \layout { }
  \midi { }
}
