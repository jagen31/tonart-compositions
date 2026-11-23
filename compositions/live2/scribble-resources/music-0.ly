\version "2.24.0"
\score {
  <<
  \new Staff = "one" \with { instrumentName = "one" } {
    <<
    \new Voice = "one" {
      \clef bass
      d4. f8 r8 gis8 a8 c8 bes,8 bes8 r4 a,8 gis,8 r4 g,8 g8 r8 f8 e8 r8 d8 cis8 r8 a,8 r8 g,8 r8 f,8 r8 <e, e>8
    }
    >>
  }
  >>
  \layout { }
  \midi { }
}
