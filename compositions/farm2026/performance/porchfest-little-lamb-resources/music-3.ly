\version "2.24.0"
\score {
  <<
  \new Staff = "one" \with { instrumentName = "one" } {
    <<
    \new Voice = "one" {
      \clef treble
      \key d \major
      fis'4 e'4 d'4 e'4 fis'4 fis'4 fis'2 e'4 e'4 e'2 fis'4 a'4 a'2
    }
    >>
  }
  \new Lyrics \lyricsto "one" {
    "Ma" "ry" "had" "a" "lit" "tle" "lamb" "lit" "tle" "lamb" "lit" "tle" "lamb"
  }
  >>
  \layout { }
  \midi { }
}
