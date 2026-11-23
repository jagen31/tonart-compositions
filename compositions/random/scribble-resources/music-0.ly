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
  \new Staff = "bassoon" \with { instrumentName = "bassoon" } {
    <<
    \new Voice = "bassoon" {
      \clef bass
      \time 4/4
      f2 aes2 f8 c'8 r4 bes8 c'16 ees'16 f'8 f8 f2 aes2 f8 e8 r4 f'8 e'16 ees'16 d'8 des'8 c'4 f4 aes2 f8 c'8 r4 f8 d'8 r4 f8 f'8 r16 e'16 ees'16 d'16 des'8 c'16 b16 bes8 a8 aes16 g16 ges8 f8 r16 e16 ees16 d16 des16 c16 b,4 c4 f,4 f,,4 r4
    }
    \new Voice = "bassoon-dance" \with {
      \remove Note_heads_engraver
      \remove Rest_engraver
    } {
    \override TextScript.outside-staff-priority = ##f
    \override TextScript.staff-padding = #1
    \override TextScript.padding = #0
    \override TextScript.extra-spacing-width = #'(-2.0 . 2.0)
      s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/random/compositions/random/resources/arm-6-6-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/random/compositions/random/resources/arm-9-3-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/random/compositions/random/resources/arm-3-9-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/random/compositions/random/resources/arm-10-4-right.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/random/compositions/random/resources/arm-6-6-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/random/compositions/random/resources/arm-4-8-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/random/compositions/random/resources/arm-8-4-left.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-2 . 2) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/random/compositions/random/resources/arm-12-12-towards.eps" } s1 s1 s1 s1 s1 s1 s1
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
