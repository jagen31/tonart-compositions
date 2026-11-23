#lang racket

;; Render compositions/widor/dance-2.rkt to a LilyPond score showing
;; each frame above a quarter-rest beat.

(require tonart
         "../lilypond/lilypond.rkt"
         "../lilypond/arm-diagram.rkt"
         (for-syntax racket/base syntax/parse racket/list))

;; (frames <voice-id> [face l r] ...)
;;   -> a voice@ with one quarter-rest per frame and the i'th frame's
;;      facing+arm-diagram pinned to beat i.  `face` is one of t/a/l/r.
(define-art-rewriter frames
  (λ (stx)
    (syntax-parse stx
      [(_ voice-id:id [face:id l:number r:number] ...)
       (define n (length (syntax->list #'((face l r) ...))))
       (define face-long
         (for/list ([f (syntax->list #'(face ...))])
           (datum->syntax f
             (case (syntax-e f)
               [(t) 'towards] [(a) 'away]
               [(l) 'left]    [(r) 'right]
               [else (syntax-e f)]))))
       (with-syntax ([(idx ...) (for/list ([i (in-range n)])
                                  (datum->syntax stx i))]
                     [(nxt ...) (for/list ([i (in-range n)])
                                  (datum->syntax stx (add1 i)))]
                     [(face* ...) face-long])
         (qq-art stx
           (voice@ (voice-id)
             (i@ [idx nxt] (music-rest) (facing face*) (arm-diagram l r))
             ...)))])))

(define-art dance-2-rendered
  (frames dance
    ;; row 1
    [t 3 9] [t 7 7] [t 3 9] [t 3 12] [a 9 12] [a 9 3]
    ;; row 2
    [l 8 7] [t 4 9] [r 7 8] [t 6 4] [t 5 7]
    ;; row 3
    [t 6 6] [l 6 6] [l 6 6] [l 6 6] [t 3 9] [t 3 9] [t 3 9]
    ;; row 4
    [l 3 3] [l 3 6] [t 9 9] [t 3 3] [l 6 6]
    ;; row 5
    [t 6 6] [l 6 6] [t 3 9] [t 3 9] [t 12 3]
    ;; row 6
    [l 6 6] [l 6 6] [l 6 6] [l 6 6] [l 3 9])

  (arm-diagrams->images "compositions/widor/resources" "resources"))

(define out
  (build-path (path-only (variable-reference->module-source
                          (#%variable-reference)))
              "dance-2.ly"))

(call-with-output-file out #:exists 'replace
  (λ (p) (display (realize (music-lilypond-realizer #:title "Dance II")
                           dance-2-rendered
                           (pickup 1)) p)))

(printf ";; wrote ~a\n" out)
