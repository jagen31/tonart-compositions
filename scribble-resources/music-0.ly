\version "2.24.0"
\score {
  <<
  \new Staff = "main" \with { instrumentName = "main" } {
    <<
    \new Voice = "main" {
      \key d \major
      fis'4 e'4 d'2 d'2 fis'4 a'4 e'2 e'2 fis'4 a'4 b'2 a'2 fis'4 e'4 d'1 fis'4 e'4 d'2 d'2 fis'4 a'4 e'2 e'2 fis'4 a'4 b'2 a'2 fis'4 e'4 d'1 a'4 b'8 cis''8 d''2 cis''2 b'4 a'4 b'4 a'4 fis'2 a'4 b'8 cis''8 d''2 cis''2 b'4 a'4 d''1 fis'4 e'4 d'2 d'2 fis'4 a'4 e'2 e'2 fis'4 a'4 b'2 a'2 fis'4 e'4 d'1
    }
    >>
  }
  \new Lyrics \lyricsto "main" {
    "Come" "to" "FARM" "and" "hear" "our" "mu" "sic" "we" "have" "art" "for" "you" "to" "see" "All" "things" "ti" "dal," "rocq" "re" "ci" "tal," "One" "bit" "songs" "and" "he" "rald" "ry." "on" "the" "" "eve" "ning" "of" "per" "for" "man" "ces," "see" "our" "" "mind" "ex" "pan" "ding" "show!" "Learn" "what's" "to" "nal," "try" "some" "dan" "ces" "on" "our" "farm," "your" "art" "will" "grow."
  }
  >>
  \layout { }
  \midi { }
}
