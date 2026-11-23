\version "2.24.0"
\header { title = "Ten Dance Fragments" }
\paper {
  markup-system-spacing.basic-distance = #18
  markup-system-spacing.padding = #4
  system-system-spacing.basic-distance = #18
  system-system-spacing.padding = #4
  top-margin = #15
}
\score {
  <<
  \new Staff = "conductor" \with { instrumentName = "conductor" } {
    \new Voice = "conductor" {
    \override TextScript.outside-staff-priority = ##f
    \override TextScript.staff-padding = #1
    \override TextScript.padding = #0
      r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-4-4-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-8-8-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-12-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-4-4-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-8-8-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-12-towards.eps" }
    }
  }
  \new Staff = "ymca" \with { instrumentName = "ymca" } {
    \new Voice = "ymca" {
    \override TextScript.outside-staff-priority = ##f
    \override TextScript.staff-padding = #1
    \override TextScript.padding = #0
      r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-11-1-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-7-5-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-9-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-12-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-11-1-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-7-5-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-9-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-12-towards.eps" }
    }
  }
  \new Staff = "clap" \with { instrumentName = "clap" } {
    \new Voice = "clap" {
    \override TextScript.outside-staff-priority = ##f
    \override TextScript.staff-padding = #1
    \override TextScript.padding = #0
      r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-5-7-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-5-7-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-5-7-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-5-7-towards.eps" }
    }
  }
  \new Staff = "wave" \with { instrumentName = "wave" } {
    \new Voice = "wave" {
    \override TextScript.outside-staff-priority = ##f
    \override TextScript.staff-padding = #1
    \override TextScript.padding = #0
      r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-5-7-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-4-8-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-12-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-4-8-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-towards.eps" }
    }
  }
  \new Staff = "macarena" \with { instrumentName = "macarena" } {
    \new Voice = "macarena" {
    \override TextScript.outside-staff-priority = ##f
    \override TextScript.staff-padding = #1
    \override TextScript.padding = #0
      r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-4-8-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-12-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-4-8-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-12-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-towards.eps" }
    }
  }
  \new Staff = "flossing" \with { instrumentName = "flossing" } {
    \new Voice = "flossing" {
    \override TextScript.outside-staff-priority = ##f
    \override TextScript.staff-padding = #1
    \override TextScript.padding = #0
      r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-4-8-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-8-4-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-4-8-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-8-4-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-4-8-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-8-4-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-4-8-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-8-4-towards.eps" }
    }
  }
  \new Staff = "disco" \with { instrumentName = "disco" } {
    \new Voice = "disco" {
    \override TextScript.outside-staff-priority = ##f
    \override TextScript.staff-padding = #1
    \override TextScript.padding = #0
      r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-6-right.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-12-right.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-6-right.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-12-right.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-6-right.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-12-right.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-6-right.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-12-right.eps" }
    }
  }
  \new Staff = "jumping-jacks" \with { instrumentName = "jumping-jacks" } {
    \new Voice = "jumping-jacks" {
    \override TextScript.outside-staff-priority = ##f
    \override TextScript.staff-padding = #1
    \override TextScript.padding = #0
      r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-12-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-12-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" }
    }
  }
  \new Staff = "funky-chicken" \with { instrumentName = "funky-chicken" } {
    \new Voice = "funky-chicken" {
    \override TextScript.outside-staff-priority = ##f
    \override TextScript.staff-padding = #1
    \override TextScript.padding = #0
      r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-4-8-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-4-8-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-4-8-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-4-8-towards.eps" }
    }
  }
  \new Staff = "windmill" \with { instrumentName = "windmill" } {
    \new Voice = "windmill" {
    \override TextScript.outside-staff-priority = ##f
    \override TextScript.staff-padding = #1
    \override TextScript.padding = #0
      r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-12-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-3-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-9-9-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-12-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-3-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-towards.eps" } r4^\markup { \override #'(background-color . #f) \with-dimensions #'(-3 . 3) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-9-9-towards.eps" }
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
