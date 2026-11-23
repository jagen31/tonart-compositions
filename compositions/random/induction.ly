\version "2.24.0"
\header { title = "In'duction" }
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
      \key d \major
      \time 4/4
      a'8 d''4 fis''8 fis''8 e''4 e''8 a''8 g''8 fis''8 g''8 fis''8 e''8 e''8 d''8
    }
    \new Voice = "one-dance" \with {
      \remove Note_heads_engraver
      \remove Rest_engraver
    } {
    \override TextScript.outside-staff-priority = ##f
    \override TextScript.staff-padding = #1
    \override TextScript.padding = #0
      s2^\markup { \override #'(background-color . #f) \with-dimensions #'(-7 . 7) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/random/resources/arm-1-7-towards.eps" } s2^\markup { \override #'(background-color . #f) \with-dimensions #'(-7 . 7) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/random/resources/arm-5-11-towards.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-7 . 7) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/random/resources/arm-1-7-right.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-7 . 7) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/random/resources/arm-11-5-away.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-7 . 7) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/random/resources/arm-11-5-left.eps" } s4^\markup { \override #'(background-color . #f) \with-dimensions #'(-7 . 7) #'(0 . 6) \center-align \epsfile #Y #6 #"/Users/jared.gentner/git/tonart-compositions/compositions/random/resources/arm-1-11-towards.eps" }
    }
    >>
  }
  \new Lyrics \lyricsto "one" {
    "I" "like" "in" -- "duc" -- "tion," "so" "please" "ac" -- "cept" "this" "in" -- "tro" -- "duc" -- "tion!"
  }
  \new Staff = "two" \with { instrumentName = "two" } {
    <<
    \new Voice = "two" {
      \clef bass
      \key d \major
      \time 4/4
      b4 gis4 a4 g4 fis8. g16 a4 a,4 d4
    }
    >>
  }
  \new FiguredBass \with { alignBelowContext = "two" } \figuremode {
    s4 <6>4 <6 4>4 <4 2>4 <6>8. s16 <6 4>4 <7>4 s4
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
