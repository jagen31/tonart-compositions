\version "2.24.0"
\header { title = "The Lick (with dance)" }
\paper {
  markup-system-spacing.basic-distance = #18
  markup-system-spacing.padding = #4
  system-system-spacing.basic-distance = #18
  system-system-spacing.padding = #4
  top-margin = #15
}
\score {
  <<
  \new Staff = "lick" \with { instrumentName = "lick" } {
    \new Voice = "lick" {
    \override TextScript.outside-staff-priority = ##f
    \override TextScript.staff-padding = #1
    \override TextScript.padding = #0
      d'8^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-9-3-towards.eps" } e'8 f'8 g'8 e'8^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-12-towards.eps" } c'4 d'8^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-towards.eps" }
    }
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
      \override SpacingSpanner.shortest-duration-space = #8.399999999999999
      \override SpacingSpanner.uniform-stretching = ##t
    }
  }
  \midi { }
}
