#lang s-exp tonart/private/musicxml/lang
(filename "scores/hard.musicxml")
;; hard.musicxml has 5 parts in this order: Flute 1, Flute 3, Flute 2,
;; Flute 4, Flute 5 (yes, parts 2 and 3 are out of label-order in the
;; source).  The `voices` list maps by part position, so the names
;; here are chosen so each voice id matches the actual flute number
;; — flute2 *is* the Flute 2 part, even though it sits in part slot 3.
(voices [flute1 flute3 flute2 flute4 flute5])
