#lang racket

(require tonart)
(provide (all-defined-out) (for-syntax (all-defined-out)))

(define-art man-conf
    (manual-channel-mapping {I 1} {II 2} {III 3} {P 9}))

(define-art stop-conf
    (stop-data-config
        {I  ;; Grand-Orgue
            [flute-16 1]         ; Bourdon 16'
            [montre 2]           ; Montre 8'
            [harm-flute 3]       ; Flûte Harmonique 8'
            [bourdon 4]          ; Bourdon 8'
            [gamba 5]            ; Viole de Gambe 8'
            [prestant 6]         ; Prestant 4'
            [flute-4 7]          ; Flûte douce 4'
            [doublette 8]        ; Doublette 2'
            [cornet 9]           ; Cornet V
            [plein-jeu 10]       ; Plein Jeu V
            [trumpet 11]         ; Trompette 8'
            [clarion 12]         ; Clairon 4'
            }
        {II ;; Positif Expressif
            [cor-de-nuit 21]     ; Cor de Nuit 8'
            [salicional 22]      ; Salicional 8'
            [unda-maris 23]      ; Unda Maris 8'
            [clarinet 24]        ; Clarinette 8'
            [prestant-4 25]      ; Prestant 4'
            [flute-4 26]         ; Flûte douce 4'
            [nazard 27]          ; Nazard 2 2/3'
            [doublette 28]       ; Doublette 2'
            [tierce 29]          ; Tierce 1 3/5'
            [krumhorn 30]        ; Cromorne 8'
            [tremulant-ii 31]    ; Tremolo
            }
        {III ;; Récit Expressif
            [flute 41]           ; Flûte Traversière 8'
            [bourdon 42]         ; Bourdon 8'
            [aeoline 43]         ; Aeoline 8'
            [voix-celeste 44]    ; Voix Céleste 8'
            [flute-4 45]         ; Flûte Octaviante 4'
            [fugara 46]          ; Fugara 4'
            [octavin 47]         ; Octavin 2'
            [harmonia 48]        ; Harmonia Aethera IV
            [bassoon 49]         ; Basson 16'
            [trumpet 50]         ; Trompette Harmonique 8'
            [oboe 51]            ; Hautbois 8'
            [clarion 52]         ; Clairon 4'
            [tremulant-iii 53]   ; Tremolo
            }
        {P  ;; Pédale
            [contrabass 61]      ; Contrebasse 16'
            [subbass 62]         ; Soubasse 16'
            [octave 63]          ; Octave 8'
            [cello 64]           ; Violoncelle 8'
            [flute-4 65]         ; Flûte 4'
            [bombarde 66]        ; Bombarde 16'
            [trumpet 67]         ; Trompette 8'
            [clarion 68]         ; Clairon 4'
            }
        ;; Couplers & Accessories
        (Aux [III/II 81] [III/I 82] [II/I 83] 
             [I/P 84]    [II/P 85]   [III/P 86])))

(define-art piston-conf
    (piston-data-config [gc 90]))

(define-art reg
    (registration {I gamba}
                  {II salicional}
                  {III}
                  {P cello subbass}
                  {Aux III/II}))

(define-art reg2
    (registration {I gamba flute-4}
                  {II salicional unda-maris}
                  {III flute bourdon aeoline}
                  {P cello octave subbass}
                  {Aux III/II}))
        
(define-art reg3
    (registration {I flute-16 gamba flute-4 montre}
                  {II salicional unda-maris}
                  {III flute bourdon aeoline fugara}
                  {P cello octave subbass contrabass}
                  {Aux III/II}))

(define-art reg4
    (registration {I flute-16 montre plein-jeu}
                  {II}
                  {III bourdon aeoline fugara harmonia bassoon trumpet}
                  {P cello octave subbass contrabass}
                  {Aux III/II}))

(define-art grand-choeur
    (registration {I flute-16 montre harm-flute prestant doublette cornet plein-jeu trumpet clarion}
                  {II prestant-4 krumhorn}
                  {III bourdon flute-4 bassoon trumpet oboe clarion}
                  {P contrabass subbass octave bombarde trumpet clarion}
                  {Aux III/II III/I II/I I/P II/P III/P}))

(define-art cavaille-coll-fonds
    (registration {I montre harm-flute bourdon gamba}
                  {II}
                  {III flute bourdon aeoline}
                  {P subbass cello}
                  {Aux III/I I/P III/P}))

(define-art under-the-sea
    ;; An ethereal, deep-water atmospheric texture with a floating, high-pitched canopy.
    (registration {I flute-16 gamba}
                  {II unda-maris}
                  {III flute harmonia} ; Uses the silvery, high-pitched Harmonia Aethera mixture
                  {P subbass}
                  {Aux III/II})) ; Infuses the shimmering Récit mixture directly into the undulating Positif strings

(define-art symphonic-cantilena
    (registration {I harm-flute bourdon}
                  {II}
                  {III flute-4 trumpet oboe}
                  {P subbass cello}
                  {Aux}))

(define-art fonds-et-hautbois
    (registration {I harm-flute bourdon}
                  {II}
                  {III flute bourdon oboe}
                  {P subbass cello}
                  {Aux III/I I/P }))

(define-art cromorne-en-taille
    (registration {I}
                  {II cor-de-nuit nazard krumhorn}
                  {III bourdon}
                  {P subbass}
                  {Aux}))

(define-art mystical-carillon
    ;; A shimmering, bell-like effect for modern or minimalist textures.
    (registration {I harm-flute doublette}
                  {II cor-de-nuit tierce}
                  {III bourdon flute-4 octavin}
                  {P subbass}
                  {Aux III/II})) ; Layers the high 4' and 2' Récit stops onto the Positif flute mutation

(define-art orchestral-oboe-celeste
    ;; A rich, singing solo string/reed line over a warm, foundational accompaniment.
    ;; Play melody on Keyboard 2 (II), accompaniment on Keyboard 1 (I).
    (registration {I bourdon gamba}
                  {II} ; Keep Positif silent to isolate the Récit stops via coupler
                  {III aeoline voix-celeste oboe}
                  {P subbass cello}
                  {Aux III/II})) ; Brings the expressive Oboe and Strings down to Keyboard 2

(define-art gothic-scherzo
    ;; A hollow, spooky, yet highly responsive texture perfect for fast, agile movements.
    (registration {I flute-16 flute-4}
                  {II cor-de-nuit nazard doublette}
                  {III}
                  {P subbass}
                  {Aux}))

(define-art synthetic-vox-humana
    ;; Recreates a classic French "Vox Humana" sound using a delicate blend of reeds and strings.
    ;; Best played with the Tremulant engaged on Manual III if your setup supports it.
    (registration {I harm-flute}
                  {II salicional unda-maris}
                  {III aeoline oboe}
                  {P subbass}
                  {Aux III/II})) ; Blends the undulating Positif strings with the expressive Récit Oboe

(define-art tierce-en-taille-duo
    ;; A classic French dialogue style. 
    ;; Play a bold tenor melody on Keyboard 2 (II) and accompaniment on Keyboard 1 (I).
    (registration {I harm-flute bourdon}
                  {II cor-de-nuit prestant-4 flute-4 nazard doublette tierce} ; The complete "Jeu de Tierce"
                  {III}
                  {P subbass cello}
                  {Aux}))
