#lang racket/base

;; ---------------------------------------------------------------------------
;; A click-to-enter note pad for DrRacket.
;;
;; `(score-editor)` returns a snip.  Evaluate it at the DrRacket REPL and an
;; interactive staff appears in the interactions window: click on the staff to
;; place notes, or type letters a-g to enter them from the keyboard.  Hitting
;; "copy code" puts the corresponding tonart source on the clipboard, e.g.
;;
;;     (voice@ (one)
;;       (clef treble)
;;       (i@ [0 1] (note c 0 4))
;;       (i@ [1 2] (note e 0 4))
;;       (i@ [2 4] (note g 0 4)))
;;
;; which pastes straight into a `music` block in program.rkt or into any
;; `define-art` that scribble.rkt's realizer consumes.
;;
;; `(open-score-editor)` puts the same widget in a standalone window, for when
;; you are not sitting in DrRacket.
;;
;; Mouse
;;   left click on staff ..... place (or move) a note in that slot
;;   right click on staff .... delete the note in that slot
;;   toolbar buttons ......... switch clef / copy code / clear
;;
;; Keyboard (click the widget once so it owns the caret)
;;   a-g ........... enter a note at the cursor, in the octave nearest the
;;                   previous note, and advance
;;   left/right .... move the cursor
;;   up/down ....... transpose the note under the cursor by a diatonic step
;;   [ / ] ......... shorten / lengthen the note under the cursor
;;   + / - / 0 ..... sharpen / flatten / naturalize it
;;   space ......... leave a rest and advance
;;   backspace ..... step back and delete
;; ---------------------------------------------------------------------------

(require racket/class
         racket/draw
         racket/list
         racket/math
         racket/string
         racket/promise
         (only-in racket/gui/base
                  snip% snip-class% the-snip-class-list the-clipboard
                  frame% vertical-panel% horizontal-panel% button% message%
                  editor-canvas% text% cursor%))

(provide score-editor
         open-score-editor
         score->tonart
         score-snip%)

;; ---------------------------------------------------------------------------
;; pitch <-> diatonic staff index
;;
;; A "staff index" is a diatonic step count: c0 = 0, d0 = 1, ... b0 = 6,
;; c1 = 7, and so on.  Vertical position on a staff is linear in this number,
;; which is the whole reason to use it instead of a semitone count.
;; ---------------------------------------------------------------------------

(define PITCHES #(c d e f g a b))

(define (pitch->step p)
  (case p
    [(c) 0] [(d) 1] [(e) 2] [(f) 3] [(g) 4] [(a) 5] [(b) 6]
    [else (error 'pitch->step "not a pitch letter: ~e" p)]))

(define (note->index p o) (+ (* 7 o) (pitch->step p)))

(define (index->note d)
  (define o (floor (/ d 7)))
  (values (vector-ref PITCHES (- d (* 7 o))) o))

;; The index of a clef's bottom staff line.  Everything else about the clef
;; (where its glyph sits, which ledger lines are needed) follows from this.
(define (clef-bottom-index cl)
  (case cl
    [(treble) (note->index 'e 4)]   ; 30
    [(bass)   (note->index 'g 2)]   ; 18
    [else (error 'clef-bottom-index "unknown clef: ~e" cl)]))

;; Given a target diatonic step (0-6) and a reference index, the instance of
;; that step closest to the reference.  This is what makes typing "c" after a
;; b4 give c5 rather than c4.
(define (nearest-index step ref)
  (define base (+ (* 7 (floor (/ ref 7))) step))
  (argmin (lambda (d) (abs (- d ref)))
          (list (- base 7) base (+ base 7))))

;; ---------------------------------------------------------------------------
;; geometry
;; ---------------------------------------------------------------------------

(define STEP 5)                    ; px per diatonic step (half a staff space)
(define SPACE (* 2 STEP))          ; px between adjacent staff lines
(define SLOT-W 30)                 ; px per rhythmic slot
(define LEFT-PAD 52)               ; clef gutter
(define RIGHT-PAD 14)
(define TOOLBAR-H 24)
(define LEDGER-ROOM 36)            ; vertical room for ledger lines + stems
(define FOOTER-H 20)

(define STAFF-TOP (+ TOOLBAR-H LEDGER-ROOM))
(define STAFF-BOT (+ STAFF-TOP (* 8 STEP)))
(define TOTAL-H (+ STAFF-BOT LEDGER-ROOM FOOTER-H 4))

(define (slots->width n) (+ LEFT-PAD (* n SLOT-W) RIGHT-PAD))

(define (index->y bottom-idx d) (- STAFF-BOT (* STEP (- d bottom-idx))))
(define (y->index bottom-idx y)
  (+ bottom-idx (exact-round (/ (- STAFF-BOT y) STEP))))

(define (slot->x i) (+ LEFT-PAD (* i SLOT-W) (/ SLOT-W 2)))
(define (x->slot x) (exact-floor (/ (- x LEFT-PAD) SLOT-W)))

;; ---------------------------------------------------------------------------
;; clef glyphs
;;
;; tonart already ships engraved clefs; reuse them rather than hand-rolling
;; bezier paths.  If they ever move, fall back to a letter so the widget still
;; works instead of failing to load.
;; ---------------------------------------------------------------------------

(define (try-load-clef name)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (read-bitmap (collection-file-path name "tonart" "private" "common-practice")
                 'png/alpha)))

(define the-arrow-cursor (make-object cursor% 'arrow))

;; Scale once into an offscreen bitmap rather than at every repaint: the
;; smooth-scaling method only exists on bitmap-dc%, so a canvas dc could not
;; do it inline anyway.
(define (scale-bitmap bmp h)
  (define w (max 1 (exact-round (* h (/ (send bmp get-width) (send bmp get-height))))))
  (define out (make-bitmap w (exact-round h) #t))
  (define dc (send out make-dc))
  (send dc set-smoothing 'smoothed)
  (send dc draw-bitmap-section-smooth bmp 0 0 w h
        0 0 (send bmp get-width) (send bmp get-height))
  out)

;; Target height and top edge for each clef, tuned against STEP/SPACE so the
;; glyph lands where an engraver would put it.
(define CLEF-SPECS
  (hash 'treble (list "clef.png" 66 (- (+ STAFF-BOT 12) 66))
        'bass   (list "fclef.png" 36 (- (index->y 18 24) 3))))

(define clef-cache (make-hash))

;; -> (values bitmap-or-#f y-of-top)
(define (clef-drawing cl)
  (define entry
    (hash-ref! clef-cache cl
               (lambda ()
                 (define spec (hash-ref CLEF-SPECS cl #f))
                 (cond
                   [(not spec) (cons #f 0)]
                   [else
                    (define raw (try-load-clef (car spec)))
                    (cons (and raw (scale-bitmap raw (cadr spec)))
                          (caddr spec))]))))
  (values (car entry) (cdr entry)))

;; ---------------------------------------------------------------------------
;; the score itself
;;
;; Monophonic: a hash from slot index to a note, where a note is
;; (vector staff-index accidental duration-in-slots).  One note per slot keeps
;; the model small and maps cleanly onto `seq` / consecutive `i@`s.
;; ---------------------------------------------------------------------------

(define (mk-note idx acc dur) (vector idx acc dur))
(define (note-idx n) (vector-ref n 0))
(define (note-acc n) (vector-ref n 1))
(define (note-dur n) (vector-ref n 2))

(define ACC-TEXT (hash -2 "bb" -1 "♭" 0 "" 1 "♯" 2 "x"))

;; The tonart source for a score.  `'i@` (the default) is always correct: it
;; writes one interval per note, so rests and held notes come out exactly as
;; entered.  `'seq` produces the more idiomatic seq + rhythm + apply-rhythm
;; shape, but only makes sense when the notes run contiguously from slot 0.
(define (score->tonart notes
                       #:clef [cl 'treble]
                       #:voice [v 'one]
                       #:style [style 'i@])
  (define ordered (sort (hash->list notes) < #:key car))
  (define (note-src n)
    (define-values (p o) (index->note (note-idx n)))
    (format "(note ~a ~a ~a)" p (note-acc n) o))
  ;; `seq` has nowhere to put a rest, so say so rather than quietly closing
  ;; up the gaps.
  (define gapless?
    (for/fold ([next 0] #:result (and next #t)) ([e ordered])
      (and next (= (car e) next) (+ next (note-dur (cdr e))))))
  (define body
    (cond
      [(null? ordered) '()]
      [(eq? style 'seq)
       (append
        (if gapless?
            '()
            (list "  ;; NB: rests dropped — this score has gaps, use #:style 'i@"))
        (list (string-append
               "  (seq " (string-join (for/list ([e ordered]) (note-src (cdr e))) " ") ")")
              (string-append
               "  (rhythm " (string-join (for/list ([e ordered])
                                           (number->string (note-dur (cdr e)))) " ") ")")
              "  (apply-rhythm)"))]
      [else
       (for/list ([e ordered])
         (define slot (car e))
         (define n (cdr e))
         (format "  (i@ [~a ~a] ~a)" slot (+ slot (note-dur n)) (note-src n)))]))
  (string-append
   (if (null? ordered) ";; no notes yet\n" "")
   (string-join
    (append (list (format "(voice@ (~a)" v)
                  (format "  (clef ~a)" cl))
            body)
    "\n"
    #:after-last ")")))

;; ---------------------------------------------------------------------------
;; the snip
;; ---------------------------------------------------------------------------

;; Parse back what `write` put on the stream.  This lives at module level
;; rather than in the snip-class body because inside a class, `read` names the
;; class's own method — calling racket/base's `read` there silently recurs.
(define (parse-score-spec bs)
  (with-handlers ([exn:fail? (lambda (_) '(treble 16 ()))])
    (read (open-input-bytes bs))))

(define score-snip-class%
  (class snip-class%
    (inherit set-classname set-version)
    (super-new)
    (set-classname "tonart-score-snip")
    (set-version 1)
    (define/override (read f)
      (define spec (parse-score-spec (send f get-unterminated-bytes)))
      (new score-snip%
           [clef (car spec)]
           [slots (cadr spec)]
           [notes (for/hash ([e (caddr spec)])
                    (values (car e) (list->vector (cdr e))))]))))

(define score-snip-class (new score-snip-class%))
(send (the-snip-class-list) add score-snip-class)

(define score-snip%
  (class snip%
    (init-field [clef 'treble]
                [slots 16]
                [notes (hash)])
    (inherit set-snipclass set-flags get-flags get-admin)
    (super-new)
    (set-snipclass score-snip-class)
    (set-flags (list* 'handles-events 'handles-all-mouse-events (get-flags)))

    (define cursor 0)              ; slot the keyboard acts on
    (define caret? #f)             ; do we own the caret (i.e. keyboard focus)?
    (define status "click the staff, or type a-g")

    (define (width) (slots->width slots))
    (define (bottom-idx) (clef-bottom-index clef))

    (define (refresh!)
      (define a (get-admin))
      (when a (send a needs-update this 0 0 (width) TOTAL-H)))

    ;; --- toolbar buttons ---------------------------------------------------
    ;; Laid out right-to-left from the top-right corner; `buttons` is the
    ;; single source of truth for both drawing and hit-testing.

    (define (buttons)
      (define specs (list (cons "clear" 46) (cons "copy code" 74)
                          (cons (if (eq? clef 'treble) "bass clef" "treble clef") 74)))
      (let loop ([specs specs] [right (- (width) 8)] [acc '()])
        (cond
          [(null? specs) acc]
          [else
           (define w (cdar specs))
           (define x (- right w))
           (loop (cdr specs) (- x 6)
                 (cons (list (caar specs) x 4 w 16) acc))])))

    (define (button-at lx ly)
      (for/first ([b (buttons)]
                  #:when (and (>= lx (list-ref b 1)) (<= lx (+ (list-ref b 1) (list-ref b 3)))
                              (>= ly (list-ref b 2)) (<= ly (+ (list-ref b 2) (list-ref b 4)))))
        (car b)))

    ;; --- editing -----------------------------------------------------------

    (define (put-note! slot idx [acc 0] [dur 1])
      (when (and (>= slot 0) (< slot slots))
        (set! notes (hash-set notes slot (mk-note idx acc dur)))
        (set! cursor slot)
        (define-values (p o) (index->note idx))
        (set! status (format "~a~a~a  @ slot ~a" p (hash-ref ACC-TEXT acc "") o slot))))

    (define (del-note! slot)
      (set! notes (hash-remove notes slot))
      (set! status (format "deleted slot ~a" slot)))

    (define (update-note! slot f)
      (define n (hash-ref notes slot #f))
      (when n
        (define n* (f n))
        (set! notes (hash-set notes slot n*))
        (define-values (p o) (index->note (note-idx n*)))
        (set! status (format "~a~a~a  dur ~a" p (hash-ref ACC-TEXT (note-acc n*) "") o
                             (note-dur n*)))))

    ;; The pitch a fresh note should sit near: whatever was entered last,
    ;; else the middle of the staff.
    (define (reference-index)
      (define prev
        (for/fold ([best #f]) ([(s n) (in-hash notes)])
          (if (and (< s cursor) (or (not best) (> s (car best))))
              (cons s n)
              best)))
      (if prev (note-idx (cdr prev)) (+ (bottom-idx) 4)))

    (define (copy-code! time)
      (send the-clipboard set-clipboard-string
            (score->tonart notes #:clef clef) time)
      (set! status (format "copied ~a note~a to the clipboard"
                           (hash-count notes)
                           (if (= 1 (hash-count notes)) "" "s"))))

    ;; --- public accessors --------------------------------------------------

    (define/public (get-tonart [style 'i@])
      (score->tonart notes #:clef clef #:style style))
    (define/public (get-notes) notes)
    (define/public (get-clef) clef)

    ;; --- snip protocol -----------------------------------------------------

    (define/override (get-extent dc x y [w #f] [h #f] [descent #f] [space #f]
                                 [lspace #f] [rspace #f])
      (when (box? w) (set-box! w (exact->inexact (width))))
      (when (box? h) (set-box! h (exact->inexact TOTAL-H)))
      (for ([b (in-list (list descent space lspace rspace))])
        (when (box? b) (set-box! b 0.0))))

    (define/override (copy)
      (new score-snip% [clef clef] [slots slots] [notes notes]))

    (define/override (write f)
      (send f put (string->bytes/utf-8
                   (format "~s" (list clef slots
                                      (for/list ([(s n) (in-hash notes)])
                                        (cons s (vector->list n))))))))

    (define/override (own-caret own-it?)
      (set! caret? own-it?)
      (refresh!))

    (define/override (adjust-cursor dc x y ex ey ev) the-arrow-cursor)

    (define/override (on-event dc x y ex ey ev)
      (define lx (- (send ev get-x) x))
      (define ly (- (send ev get-y) y))
      (cond
        [(send ev button-down? 'left)
         (define b (button-at lx ly))
         (cond
           [(equal? b "clear")
            (set! notes (hash)) (set! cursor 0) (set! status "cleared")]
           [(equal? b "copy code") (copy-code! (send ev get-time-stamp))]
           [b (set! clef (if (eq? clef 'treble) 'bass 'treble))
              (set! status (format "~a clef" clef))]
           [(and (>= ly TOOLBAR-H) (<= ly (+ STAFF-BOT LEDGER-ROOM)))
            (define slot (x->slot lx))
            (when (and (>= slot 0) (< slot slots))
              (put-note! slot (y->index (bottom-idx) ly)
                         (let ([n (hash-ref notes slot #f)]) (if n (note-acc n) 0))
                         (let ([n (hash-ref notes slot #f)]) (if n (note-dur n) 1))))]
           [else (void)])
         (refresh!)]
        [(send ev button-down? 'right)
         (define slot (x->slot lx))
         (when (and (>= slot 0) (< slot slots)) (del-note! slot))
         (refresh!)]
        [else (void)]))

    (define/override (on-char dc x y ex ey ev)
      (define k (send ev get-key-code))
      (define (advance!) (set! cursor (min (sub1 slots) (add1 cursor))))
      (case k
        [(#\a #\b #\c #\d #\e #\f #\g)
         (put-note! cursor (nearest-index (pitch->step (string->symbol (string k)))
                                          (reference-index)))
         (advance!)]
        [(left)  (set! cursor (max 0 (sub1 cursor)))]
        [(right) (advance!)]
        [(up)    (update-note! cursor (lambda (n) (mk-note (add1 (note-idx n))
                                                           (note-acc n) (note-dur n))))]
        [(down)  (update-note! cursor (lambda (n) (mk-note (sub1 (note-idx n))
                                                           (note-acc n) (note-dur n))))]
        [(#\]) (update-note! cursor (lambda (n) (mk-note (note-idx n) (note-acc n)
                                                         (min (- slots cursor)
                                                              (add1 (note-dur n))))))]
        [(#\[) (update-note! cursor (lambda (n) (mk-note (note-idx n) (note-acc n)
                                                         (max 1 (sub1 (note-dur n))))))]
        [(#\+ #\=) (update-note! cursor (lambda (n) (mk-note (note-idx n)
                                                             (min 2 (add1 (note-acc n)))
                                                             (note-dur n))))]
        [(#\- #\_) (update-note! cursor (lambda (n) (mk-note (note-idx n)
                                                             (max -2 (sub1 (note-acc n)))
                                                             (note-dur n))))]
        [(#\0 #\n) (update-note! cursor (lambda (n) (mk-note (note-idx n) 0 (note-dur n))))]
        [(#\space) (advance!)]
        [(#\backspace #\rubout)
         (set! cursor (max 0 (sub1 cursor)))
         (del-note! cursor)]
        [else (void)])
      (refresh!))

    ;; --- drawing -----------------------------------------------------------

    (define/override (draw dc x y left top right bottom dx dy draw-caret)
      (define pen (send dc get-pen))
      (define brush (send dc get-brush))
      (define font (send dc get-font))
      (define fg (send dc get-text-foreground))
      (define smoothing (send dc get-smoothing))
      (send dc set-smoothing 'smoothed)

      (draw-background dc x y)
      (draw-toolbar dc x y)
      (draw-staff dc x y)
      (draw-clef dc x y)
      (draw-notes dc x y)
      (draw-footer dc x y)

      (send dc set-pen pen)
      (send dc set-brush brush)
      (send dc set-font font)
      (send dc set-text-foreground fg)
      (send dc set-smoothing smoothing))

    (define (draw-background dc x y)
      (send dc set-pen (make-pen #:color (if caret? "steelblue" "gainsboro")
                                 #:width (if caret? 2 1)))
      (send dc set-brush (make-brush #:color "white"))
      (send dc draw-rectangle x y (width) TOTAL-H))

    (define (draw-toolbar dc x y)
      (send dc set-font (make-font #:size 9 #:family 'system))
      (send dc set-text-foreground "dimgray")
      (send dc draw-text (format "~a slots" slots) (+ x 8) (+ y 5))
      (for ([b (in-list (buttons))])
        (define bx (+ x (list-ref b 1)))
        (define by (+ y (list-ref b 2)))
        (send dc set-pen (make-pen #:color "silver"))
        (send dc set-brush (make-brush #:color "whitesmoke"))
        (send dc draw-rounded-rectangle bx by (list-ref b 3) (list-ref b 4) 3)
        (send dc set-text-foreground "black")
        (define-values (tw th td ta) (send dc get-text-extent (car b)))
        (send dc draw-text (car b)
              (+ bx (/ (- (list-ref b 3) tw) 2))
              (+ by (/ (- (list-ref b 4) th) 2)))))

    (define (draw-staff dc x y)
      ;; bar lines every 4 slots, behind the staff
      (send dc set-pen (make-pen #:color "gainsboro"))
      (for ([i (in-range 0 (add1 slots) 4)])
        (define bx (+ x LEFT-PAD (* i SLOT-W)))
        (send dc draw-line bx (+ y STAFF-TOP) bx (+ y STAFF-BOT)))
      ;; the cursor slot
      (send dc set-pen (make-pen #:style 'transparent))
      (send dc set-brush (make-brush #:color (make-color 70 130 180 0.16)))
      (send dc draw-rectangle (+ x LEFT-PAD (* cursor SLOT-W)) (+ y TOOLBAR-H)
            SLOT-W (- (+ STAFF-BOT LEDGER-ROOM) TOOLBAR-H))
      ;; the five lines
      (send dc set-pen (make-pen #:color "black"))
      (for ([k (in-range 5)])
        (define ly (+ y STAFF-TOP (* k SPACE)))
        (send dc draw-line (+ x LEFT-PAD) ly (+ x (- (width) RIGHT-PAD)) ly)))

    (define (draw-clef dc x y)
      (define-values (bmp top) (clef-drawing clef))
      (cond
        [bmp (send dc draw-bitmap bmp (+ x 12) (+ y top))]
        [else
         (send dc set-font (make-font #:size 20 #:family 'roman #:style 'italic))
         (send dc set-text-foreground "black")
         (send dc draw-text (if (eq? clef 'treble) "G" "F") (+ x 16) (+ y STAFF-TOP))]))

    (define (draw-notes dc x y)
      (define bi (bottom-idx))
      (for ([(slot n) (in-hash notes)])
        (define nx (+ x (slot->x slot)))
        (define ny (+ y (index->y bi (note-idx n))))
        ;; held notes get a bar showing how far they run
        (when (> (note-dur n) 1)
          (send dc set-pen (make-pen #:style 'transparent))
          (send dc set-brush (make-brush #:color (make-color 0 0 0 0.12)))
          (send dc draw-rounded-rectangle (- nx 5) (- ny 3)
                (+ (* (sub1 (note-dur n)) SLOT-W) 10) 6 3))
        (draw-ledgers dc x y bi (note-idx n) nx)
        ;; head
        (send dc set-pen (make-pen #:color "black" #:width 1.6))
        (send dc set-brush (make-brush #:color "black"
                                       #:style (if (>= (note-dur n) 2) 'transparent 'solid)))
        (send dc draw-ellipse (- nx 6) (- ny 4.5) 12 9)
        ;; stem: up on the right below the middle line, down on the left above it
        (send dc set-pen (make-pen #:color "black" #:width 1.4))
        (if (< (note-idx n) (+ bi 4))
            (send dc draw-line (+ nx 5.5) ny (+ nx 5.5) (- ny (* 7 STEP)))
            (send dc draw-line (- nx 5.5) ny (- nx 5.5) (+ ny (* 7 STEP))))
        ;; accidental
        (unless (zero? (note-acc n))
          (send dc set-font (make-font #:size 12 #:family 'roman))
          (send dc set-text-foreground "black")
          (define t (hash-ref ACC-TEXT (note-acc n) ""))
          (define-values (tw th td ta) (send dc get-text-extent t))
          (send dc draw-text t (- nx 8 tw) (- ny (/ th 2))))))

    ;; Ledger lines sit on the even offsets that continue the staff past its
    ;; top and bottom lines.
    (define (draw-ledgers dc x y bi d nx)
      (send dc set-pen (make-pen #:color "black"))
      (define (ledger-at k)
        (define ly (+ y (index->y bi k)))
        (send dc draw-line (- nx 10) ly (+ nx 10) ly))
      (cond
        [(> d (+ bi 8)) (for ([k (in-range (+ bi 10) (add1 d) 2)]) (ledger-at k))]
        [(< d bi)       (for ([k (in-range (- bi 2) (sub1 d) -2)]) (ledger-at k))]
        [else (void)]))

    (define (draw-footer dc x y)
      (send dc set-font (make-font #:size 9 #:family 'modern))
      (send dc set-text-foreground "dimgray")
      (define fy (- (+ y TOTAL-H) FOOTER-H))
      (define room (- (width) 16))
      (define full (format "~a  |  ~a note~a" status (hash-count notes)
                           (if (= 1 (hash-count notes)) "" "s")))
      (send dc draw-text (elide dc full room) (+ x 8) (+ fy 2)))

    (define (elide dc s room)
      (let loop ([s s])
        (define-values (w h d a) (send dc get-text-extent s))
        (cond
          [(or (<= w room) (< (string-length s) 4)) s]
          [else (loop (string-append (substring s 0 (- (string-length s) 4)) "..."))])))))

;; ---------------------------------------------------------------------------
;; entry points
;; ---------------------------------------------------------------------------

;; Returns a snip.  At the DrRacket REPL this prints as the live widget.
(define (score-editor #:clef [clef 'treble] #:slots [slots 16])
  (new score-snip% [clef clef] [slots slots]))

;; Same widget in its own window, with real buttons, for use outside DrRacket.
;; Returns the snip so you can pull the code out programmatically too.
(define (open-score-editor #:clef [clef 'treble] #:slots [slots 16])
  (define snip (score-editor #:clef clef #:slots slots))
  (define f (new frame% [label "tonart score editor"]
                 [width (+ (slots->width slots) 40)]
                 [height (+ TOTAL-H 96)]))
  (define panel (new vertical-panel% [parent f]))
  (define t (new text%))
  (define canvas (new editor-canvas% [parent panel] [editor t]
                      [style '(no-hscroll no-vscroll)]
                      [min-height (+ TOTAL-H 12)]))
  (send t insert snip)
  (define row (new horizontal-panel% [parent panel] [stretchable-height #f]))
  (new button% [parent row] [label "copy code"]
       [callback (lambda (b e)
                   (send the-clipboard set-clipboard-string
                         (send snip get-tonart) (current-milliseconds)))])
  (new button% [parent row] [label "print code"]
       [callback (lambda (b e) (displayln (send snip get-tonart)))])
  (new message% [parent row] [label "a-g to enter notes; see score-editor.rkt for keys"])
  (send f show #t)
  snip)
