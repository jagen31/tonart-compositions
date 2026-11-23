\version "2.24.0"
\header { title = "Dance II" }
\paper {
  markup-system-spacing.basic-distance = #18
  markup-system-spacing.padding = #4
  system-system-spacing.basic-distance = #18
  system-system-spacing.padding = #4
  top-margin = #15
}
\score {
  <<
  \new Staff = "dance" \with { instrumentName = "dance" } {
    \new Voice = "dance" {
    \override TextScript.outside-staff-priority = ##f
    \override TextScript.staff-padding = #1
    \override TextScript.padding = #0
      \partial 4
      r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-7-7-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-12-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-9-12-away.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-9-3-away.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-8-7-left.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-4-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-7-8-right.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-4-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-5-7-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-left.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-left.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-left.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-3-left.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-6-left.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-9-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-3-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-left.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-left.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-3-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-left.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-left.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-left.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-left.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-left.eps" }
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
