\version "2.24.0"
\header { title = "Widor with Dance" }
\paper {
  markup-system-spacing.basic-distance = #18
  markup-system-spacing.padding = #4
  system-system-spacing.basic-distance = #18
  system-system-spacing.padding = #4
  top-margin = #15
}
\score {
  <<
  \new Staff = "pedal" \with { instrumentName = "pedal" } {
    <<
    \new Voice = "pedal" {
      \clef bass
      \time 4/4
      c'4 b4 bes4 aes4 g4 \break f4 g4 aes4 e4 f8 r8 des8 r8 ees8 r8 ees,8 r8 aes,8 r8 c8 r8 g,8 r8 c8 r8 d4 e4 f4 g4 aes4 g4 f4 e4 g8 r8 d8 r8 g8 r8 g,8 r8 c8 r8 f,8 r8 c,4
    }
    \new Voice = "pedal-dance" \with {
      \remove Note_heads_engraver
      \remove Rest_engraver
    } {
    \override TextScript.outside-staff-priority = ##f
    \override TextScript.staff-padding = #1
    \override TextScript.padding = #0
    \override TextScript.extra-spacing-width = #'(-2.0 . 2.0)
      s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-7-7-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-12-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-9-12-away.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-9-3-away.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-8-7-left.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-4-9-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-7-8-right.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-4-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-5-7-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-7-5-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-6-left.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-left.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-left.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-3-left.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-6-left.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-9-9-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-3-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-left.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-left.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-3-9-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-12-3-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-left.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-left.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-left.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"resources/arm-6-6-left.eps" }
    }
    >>
  }
  \new Staff = "left" \with { instrumentName = "left" } {
    <<
    \new Voice = "left" {
      \time 4/4
      r1 r1 r1 r1 r8 <c' c''>8 \break <d' c''>8 <d' c''>8 r8 <e' c''>8 <f' c''>8 <f' c''>8 r8 <g' c''>8 <aes' c''>8 <aes' c''>8 r8 <g' c''>8 <f' c''>8 <f' c''>8
    }
    >>
  }
  \new Staff = "right" \with { instrumentName = "right" } {
    <<
    \new Voice = "right" {
      \time 4/4
      r8 <e' bes' c''>8 <f' c'' d''>8 <f' c'' d''>8 r8 <g' c'' e''>8 <aes' c'' f''>8 <aes' c'' f''>8 r8 <bes' e'' g''>8 \break <aes' f'' aes''>8 <aes' f'' aes''>8 r8 <bes' e'' g''>8 <c'' f''>8 <c'' f''>8 r8 <g' bes' c''>8 <f' aes' c''>8 <f' aes' c''>8 r8 <f' aes' des''>8 <f' aes' bes'>8 <f' aes' bes'>8 r8 <ees' g' des''>8 <ees' aes' c''>8 <ees' aes' c''>8 r8 <ees' aes' c''>8 <e' bes' c''>8 <e' bes' c''>8 r8 <e'' c'''>8 <f'' b''>8 <f'' b''>8 r8 <g'' bes''>8 <f'' aes''>8 <f'' aes''>8 r8 <e'' g''>8 <d'' f''>8 <d'' f''>8 r8 <e'' g''>8 <f'' aes''>8 <f'' aes''>8 r8 <g' bes' c''>8 <f' aes' c''>8 <f' aes' c''>8 r8 <f' aes' d''>8 <f' g' b'>8 <f' g' b'>8 r8 <f' g' d''>8 <e' g' c''>8 <e' g' c''>8 r8 <f' aes' b'>8 <e' g' c''>4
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
    }
  }
  \midi { }
}
