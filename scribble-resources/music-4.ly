\version "2.24.0"
\score {
  <<
  \new Staff = "one" \with { instrumentName = "one" } {
    <<
    \new Voice = "one" {
      \clef bass
      \key e \minor
      \time 6/8
      \partial 2
      r4. b8 b8 cis'8 d'8 e'4 fis'8 e'4 fis'8 e'8 d'8 b8 \break b8 cis'8 d'8 e'4 fis'8 e'8 d'8 b8 d'4 b8 b8 cis'8 d'8 e'4 fis'8 e'4 fis'8 e'8 d'8 b8 d'8 cis'8 d'8 a8 g8 fis8 g8 e8 e8 e4
    }
    >>
  }
  >>
  \layout { }
  \midi { }
}
