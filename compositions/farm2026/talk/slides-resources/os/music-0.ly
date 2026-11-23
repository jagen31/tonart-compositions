\version "2.24.0"
\score {
  <<
  \new Staff = "one" \with { instrumentName = "one" } {
    <<
    \new Voice = "one" {
      \clef treble
      \key d \major
      r2. fis'8 e'8 d'4 d'4 fis'8 a'8 e'4 e'4 fis'8 a'8 b'4 a'4 fis'8 e'8 d'2 fis'8 e'8 d'4 d'4 fis'8 a'8 e'4 e'4 fis'8 a'8 b'4 a'4 fis'8 e'8 d'2 a'8 b'16 cis''16 d''4 cis''4 b'8 a'8 b'8 a'8 fis'4 a'8 b'16 cis''16 d''4 cis''4 b'8 a'8 d''2 fis'8 e'8 d'4 d'4 fis'8 a'8 e'4 e'4 fis'8 a'8 b'4 a'4 fis'8 e'8 d'2
    }
    >>
  }
  \new Lyrics \lyricsto "one" {
    "Come" "to" "FARM" "and" "hear" "our" "mu" "sic" "we" "have" "art" "for" "you" "to" "see" "All" "things" "ti" "dal," "rocq" "re" "ci" "tal," "One" "bit" "songs" "and" "he" "rald" "ry." "on" "the" "" "eve" "ning" "of" "per" "for" "man" "ces," "see" "our" "" "mind" "ex" "pan" "ding" "show!" "Learn" "what's" "to" "nal," "try" "some" "dan" "ces" "on" "our" "farm," "your" "art" "will" "grow."
  }
  >>
  \layout { }
  \midi { }
}
