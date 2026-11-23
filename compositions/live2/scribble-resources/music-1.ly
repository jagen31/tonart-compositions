\version "2.24.0"
\paper {
  markup-system-spacing.basic-distance = #18
  markup-system-spacing.padding = #4
  system-system-spacing.basic-distance = #18
  system-system-spacing.padding = #4
  top-margin = #15
}
\score {
  <<
  \new Staff = "one" \with { instrumentName = "one" } {
    <<
    \new Voice = "one" {
      \clef bass
      \time 4/4
      d8 d8 d8 d8 d16 d8 d16 f8 r8 d8 d8 d8 d8 d8 d8 d8 d8 d16 d16 d16 d16 d16 d16 d16 d16 d16 d16 d16 r16 f8 r8 g16 g8 gis16 a16 d8 cis16 c16 c8 c16 \tuplet 3/2 { b,8 bes,8 a,8 }
    }
    \new Voice = "one-dance" \with {
      \remove Note_heads_engraver
      \remove Rest_engraver
    } {
    \override TextScript.outside-staff-priority = ##f
    \override TextScript.staff-padding = #1
    \override TextScript.padding = #0
    \override TextScript.extra-spacing-width = #'(-2.0 . 2.0)
      s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/live/resources/arm-9-3-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/live/resources/arm-1-7-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/live/resources/arm-9-3-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/live/resources/arm-5-11-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/live/resources/arm-6-4.5-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/live/resources/arm-7.5-6-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/live/resources/arm-12-1.5-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/live/resources/arm-10.5-12-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/live/resources/arm-5-11-left.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/live/resources/arm-9-6-left.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/live/resources/arm-3-6-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/live/resources/arm-6-12-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/live/resources/arm-10.5-12-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/live/resources/arm-12-1.5-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/live/resources/arm-7.5-6-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/live/resources/arm-6-4.5-towards.eps" }
    }
    >>
  }
  \new Lyrics \lyricsto "one" {
    "one" "two" "one" "two" "one" "two" "pe" "ru" "got" "me" "higher" "than" "ma" "chu" "pic" "chu" "come" "on" "ba" "by" "come" "on" "ba" "by" "come" "on" "let's" "dance" "I'll" "bring" "the" "mu" "sic" "if" "you" "bring" "the" "ma" "gi" "ic"
  }
  >>
  \layout {
    \context {
      \Staff
      \override VerticalAxisGroup.staff-staff-spacing = #'((basic-distance . 12) (minimum-distance . 9) (padding . 4) (stretchability . 0))
      \override VerticalAxisGroup.default-staff-staff-spacing = #'((basic-distance . 12) (minimum-distance . 9) (padding . 4) (stretchability . 0))
    }
    \context {
      \Score
      \override StaffGrouper.staff-staff-spacing = #'((basic-distance . 12) (minimum-distance . 9) (padding . 4) (stretchability . 0))
      \override SpacingSpanner.base-shortest-duration = #(ly:make-moment 1/4)
    }
  }
  \midi { }
}
