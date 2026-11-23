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
  \new Staff = "violin" \with { instrumentName = "violin" } {
    <<
    \new Voice = "violin" {
      \clef treble
      \key e \minor
      b'2 e'2 c''4. b'8 a'4. g'8 fis'4 d'4 d''4. c''8 b'1
    }
    \new Voice = "violin-dance" \with {
      \remove Note_heads_engraver
      \remove Rest_engraver
    } {
    \override TextScript.outside-staff-priority = ##f
    \override TextScript.staff-padding = #1
    \override TextScript.padding = #0
      s2^\markup { \override #'(background-color . #f) \with-dimensions #'(-7 . 7) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/farm2026/performance/compositions/lilypond/resources/arm-6-6-towards.eps" } s2^\markup { \override #'(background-color . #f) \with-dimensions #'(-7 . 7) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/farm2026/performance/compositions/lilypond/resources/arm-9-3-towards.eps" } s4.^\markup { \override #'(background-color . #f) \with-dimensions #'(-7 . 7) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/farm2026/performance/compositions/lilypond/resources/arm-10-4-right.eps" } s8^\markup { \override #'(background-color . #f) \with-dimensions #'(-7 . 7) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/farm2026/performance/compositions/lilypond/resources/arm-11-3-right.eps" } s4.^\markup { \override #'(background-color . #f) \with-dimensions #'(-7 . 7) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/farm2026/performance/compositions/lilypond/resources/arm-10-5-right.eps" } s8^\markup { \override #'(background-color . #f) \with-dimensions #'(-7 . 7) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/farm2026/performance/compositions/lilypond/resources/arm-11-4-right.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-7 . 7) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/farm2026/performance/compositions/lilypond/resources/arm-12-12-away.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-7 . 7) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/farm2026/performance/compositions/lilypond/resources/arm-8-4-away.eps" } s4.^\markup { \override #'(background-color . #f) \with-dimensions #'(-7 . 7) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/farm2026/performance/compositions/lilypond/resources/arm-4-8-away.eps" } s8^\markup { \override #'(background-color . #f) \with-dimensions #'(-7 . 7) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/farm2026/performance/compositions/lilypond/resources/arm-7-5-away.eps" } s1^\markup { \override #'(background-color . #f) \with-dimensions #'(-7 . 7) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/farm2026/performance/compositions/lilypond/resources/arm-6-6-left.eps" }
    }
    >>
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
      \override SpacingSpanner.shortest-duration-space = #18.0
      \override SpacingSpanner.uniform-stretching = ##t
      \override SpacingSpanner.spacing-increment = #6.0
    }
  }
  \midi { }
}
