#lang racket

;; Pre-renders the per-section illustrations used by demo.scrbl as
;; PNGs under ./graphics/, so the realizer can embed them via
;; (image "graphics/foo.png") instead of running 2htdp/image at
;; render time.  This lets us target a non-Racket scribble backend.
;;
;; Run with: `racket render-graphics.rkt` from this directory.

(require 2htdp/image
         (prefix-in pict: pict)
         racket/runtime-path
         racket/file)

(define-runtime-path here ".")
(define out-dir (build-path here "graphics"))
(make-directory* out-dir)

;; --- helpers (kept in lock-step with demo.scrbl) -------------------

(define (stars-row size c)
  (apply beside
    (for/list ([i 10])
      (rotate (* i 15)
        (star size "solid" c)))))

(define (hot-cross-bun radius c)
  (define len (* 2 (- radius 1)))
  (define stroke (max 3 (* radius 0.15)))
  (overlay (rectangle len stroke "solid" "white")
           (rectangle stroke len "solid" "white")
           (circle radius "solid" c)))

(define (buns-grid radius c)
  (define row (apply beside (for/list ([i 3]) (hot-cross-bun radius c))))
  (apply above (for/list ([i 3]) row)))

(define (rowboat size c)
  (define h (* size 0.2))
  (define body
    (beside (rectangle (* size 0.8) h "solid" c)
            (flip-vertical (wedge h 90 "solid" c))))
  (define oar
    (rotate 30 (rectangle (* size 0.7) (max 2 (* size 0.05)) "solid" c)))
  (overlay oar body))

(define (wake size)
  (above (ellipse (* size 0.8) (* size 0.08) "outline" "white")
         (rectangle 1 (max 1 (* size 0.04)) "solid" "transparent")
         (ellipse (* size 0.6) (* size 0.06) "outline" "white")))

;; pict's `standard-fish` returns a pict; bridge it into a
;; 2htdp/image so it composes with the rest of this module.  We
;; rasterize the pict to a bitmap% and load it via bitmap/file
;; (the cheapest adapter — 2htdp/image has no direct
;; pict<->image converter).
(define (pict->image p)
  (define bm (pict:pict->bitmap p))
  (define tmp (make-temporary-file "tonart-fish-~a.png"))
  (send bm save-file tmp 'png)
  (define img (bitmap/file tmp))
  (delete-file tmp)
  img)

;; Three pict standard-fish in a loose cluster, spread across the
;; river horizontally with a little vertical breathing room.  We
;; explicitly ask for #:direction 'right (pict's standard-fish
;; defaults to 'left, which was a no-op when we said 'left
;; before).  Vertical spacing is kept small so the cluster still
;; sits inside the river's 0.75×boat-size band.
(define (fish-cluster size c)
  (define (f w)
    (pict:standard-fish w (* w 0.6) #:color c #:direction 'right))
  (pict->image
    (pict:vl-append
      (* size 0.1)
      (f size)
      (pict:inset (f (* size 0.85)) (* size 1.6) 0 0 0)
      (pict:inset (f (* size 0.9))  (* size 0.5) 0 0 0))))

(define (boat-on-river boat-size boat-c [river-c 'blue])
  (define river
    (rectangle (* boat-size 7) (* boat-size 0.75) "solid" river-c))
  (define boat+wake
    (beside (wake boat-size)
            (rectangle (* boat-size 0.1) 1 "solid" "transparent")
            (rowboat boat-size boat-c)))
  ;; A little school of fish on the empty side of the river,
  ;; opposite the boat.  Same overlay/offset trick as the boat,
  ;; just mirrored (`+` instead of `-`) so they land far from it.
  (define fishes (fish-cluster (* boat-size 0.25) "lightblue"))
  (overlay/offset boat+wake (* boat-size -1.3) 0
    (overlay/offset fishes (* boat-size 1.7) 0 river)))

(define (lamb [size 50])
  (define wool "white")
  (define skin "gray")
  (define c (circle (* size 0.3) "solid" wool))
  (define body
    (overlay/offset c (* size -0.35) 0
      (overlay/offset c (* size 0.35) 0 c)))
  (define eye (circle (max 1.5 (* size 0.03)) "solid" "black"))
  (define head
    (overlay/offset eye (* size -0.06) (* size 0.05)
      (circle (* size 0.18) "solid" skin)))
  (define body+head
    (overlay/offset head (* size -0.6) (* size 0.15) body))
  (define leg (rectangle (* size 0.05) (* size 0.25) "solid" skin))
  (define gap1 (rectangle (* size 0.15) 1 "solid" "transparent"))
  (define gap2 (rectangle (* size 0.3)  1 "solid" "transparent"))
  (define legs (beside leg gap1 leg gap2 leg gap1 leg))
  (above body+head legs))

;; --- render --------------------------------------------------------

(define (write! name img)
  (define p (path->string (build-path out-dir (string-append name ".png"))))
  (save-image img p)
  (printf "wrote ~a (~ax~a)\n" p (image-width img) (image-height img)))

;; Sizes are tuned for fullscreen Hydra (~1920px wide); the
;; scribble realizer auto-scales each PNG down to its column
;; budget via `#:scale`, so making the sources bigger is free for
;; the paper but a big win for the visualizer.
(write! "stars-row"  (stars-row    120 (color 232 200 197)))
(write! "buns-grid"  (buns-grid    220 "burlywood"))
(write! "boat"       (boat-on-river 280 "saddlebrown"))
(write! "lamb"       (lamb         600))
