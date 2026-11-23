\version "2.24.0"

%% Tiny standalone LilyPond source that prints just a Segno glyph,
%% so we can crop it into a PNG and include it inline in the paper.
%%
%% Build (re-)generates `segno.cropped.png` in this directory:
%%   lilypond -dcrop --png segno.ly
%%
%% The image is included from compositions/farm2026/paper/demo.scrbl
%% via @image["graphics/segno.cropped.png" #:scale ...].

\paper {
  indent           = 0\mm
  oddHeaderMarkup  = ""
  evenHeaderMarkup = ""
  oddFooterMarkup  = ""
  evenFooterMarkup = ""
}

\markup \scale #'(4 . 4) \musicglyph "scripts.segno"
