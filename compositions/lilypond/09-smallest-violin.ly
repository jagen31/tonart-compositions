\version "2.24.0"
\header { title = "World's Smallest Violin" }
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
    \new Voice = "violin" {
    \override TextScript.outside-staff-priority = ##f
    \override TextScript.staff-padding = #1
    \override TextScript.padding = #0
      b'2^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-towards.eps" } e'2^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-9-3-towards.eps" } c''4.^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-10-4-right.eps" } b'8^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-11-3-right.eps" } a'4.^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-10-5-right.eps" } g'8^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-11-4-right.eps" } fis'4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-12-away.eps" } d'4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-8-4-away.eps" } d''4.^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-4-8-away.eps" } c''8^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-7-5-away.eps" } b'1^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-left.eps" }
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
