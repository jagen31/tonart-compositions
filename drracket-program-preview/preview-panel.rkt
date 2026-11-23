#lang racket/base

;; The right-hand pane: a toolbar plus a read-only `text%` showing the
;; rendered document.
;;
;; Rendering happens in a subprocess (see extract.rkt).  The panel
;; keeps the resulting display list around so that resizing and
;; zooming only re-run layout, never the document.

(require racket/class
         racket/gui/base
         racket/port
         racket/path
         racket/file
         racket/string
         racket/runtime-path
         setup/dirs
         "layout.rkt")

(provide preview-panel%)

(define-runtime-path extract-module "extract.rkt")

;; DrRacket is a GUI app, so `racket` is not on its PATH in any useful
;; sense; go straight to the installation's own binary.
(define racket-exe
  (let* ([bin (find-console-bin-dir)]
         [exe (and bin (build-path bin (if (eq? 'windows (system-type)) "racket.exe" "racket")))])
    (if (and exe (file-exists? exe)) exe (find-executable-path "racket"))))

;; ... and for the same reason lilypond, which the scribble realizer
;; shells out to, is not on it either.  A GUI app launched from Finder
;; inherits a bare PATH that has neither Homebrew nor /usr/local on it.
(define (env-with-tool-paths)
  (define e (environment-variables-copy (current-environment-variables)))
  (unless (eq? 'windows (system-type))
    (define cur (bytes->string/utf-8 (or (environment-variables-ref e #"PATH") #"") #\?))
    (define extra
      (for/list ([d (in-list '("/opt/homebrew/bin" "/usr/local/bin" "/opt/local/bin"))]
                 #:when (and (directory-exists? d)
                             (not (regexp-match? (regexp (regexp-quote d)) cur))))
        d))
    (unless (null? extra)
      (environment-variables-set!
       e #"PATH" (string->bytes/utf-8 (string-join (cons cur extra) ":")))))
  e)

(define preview-canvas%
  (class editor-canvas%
    (init-field notify-resize)
    (super-new)
    (define/override (on-size w h)
      (super on-size w h)
      (notify-resize))))

(define preview-panel%
  (class vertical-panel%
    ;; `get-source` returns (list path-or-#f text modified?) for the
    ;; frame's current tab, or #f if there is nothing to preview.
    (init-field get-source)
    (super-new [stretchable-width #t])

    (define blocks #f)          ; cached display list
    (define zoom 1.0)
    (define running #f)         ; the live subprocess, if any
    ;; `running` is only set once the subprocess actually exists, which
    ;; leaves a window where an auto tick could start a second render.
    ;; This flag is set synchronously instead.
    (define in-flight? #f)
    (define generation 0)       ; discards results from cancelled runs
    (define last-rendered #f)   ; source text the cache corresponds to
    (define last-seen #f)       ; source text at the previous auto tick
    (define last-change-ms 0)
    (define outcome #f)         ; #f while never run / in flight, else 'ok or 'error

    ;; ---- toolbar ----
    (define bar (new horizontal-panel%
                     [parent this]
                     [stretchable-height #f]
                     [alignment '(left center)]))

    (define render-button
      (new button% [label "Render"] [parent bar]
           [callback (lambda (b e) (render-now))]))

    (define auto-box
      (new check-box% [label "Auto"] [parent bar]
           [callback (lambda (b e) (set-auto (send b get-value)))]))

    (new button% [label "−"] [parent bar]
         [callback (lambda (b e) (set-zoom (/ zoom 1.15)))])
    (new button% [label "+"] [parent bar]
         [callback (lambda (b e) (set-zoom (* zoom 1.15)))])

    (define status-message
      (new message% [label ""] [parent bar] [stretchable-width #t]))

    ;; ---- document ----
    (define doc-text (new preview-text%))
    (send doc-text hide-caret #t)
    (send doc-text set-styles-sticky #f)
    (send doc-text auto-wrap #t)
    (send doc-text lock #t)

    (define canvas
      (new preview-canvas%
           [parent this]
           [editor doc-text]
           [style '(auto-vscroll no-hscroll)]
           [notify-resize (lambda () (schedule-relayout))]))

    ;; Resizing fires a burst of on-size calls; only the last matters.
    (define relayout-timer
      (new timer% [notify-callback (lambda () (relayout))] [just-once? #t]))

    (define auto-timer
      (new timer% [notify-callback (lambda () (auto-tick))]))

    (define/private (schedule-relayout)
      (when blocks (send relayout-timer start 120 #t)))

    (define/private (status s) (send status-message set-label s))

    (define/private (usable-width)
      (define-values (w h) (send canvas get-client-size))
      (max 120 w))

    (define/private (relayout)
      (when blocks
        (render-display-list! doc-text blocks (usable-width) zoom)))

    (define/private (set-zoom z)
      (set! zoom (max 0.5 (min 3.0 z)))
      (relayout))

    (define/private (set-auto on?)
      (cond
        [on?
         (set! last-seen #f)
         (send auto-timer start 700)]
        [else (send auto-timer stop)]))

    ;; Re-render once the source has been quiet for a moment.  Polling
    ;; the buffer rather than hooking `after-save-file` means unsaved
    ;; edits get previewed too, and it touches nothing internal to
    ;; DrRacket.
    (define/private (auto-tick)
      (define src (get-source))
      (when src
        (define text (cadr src))
        (cond
          [(equal? text last-seen)
           (when (and (not in-flight?)
                      (not (equal? text last-rendered))
                      (>= (- (current-inexact-milliseconds) last-change-ms) 1200))
             (render-now))]
          [else
           (set! last-seen text)
           (set! last-change-ms (current-inexact-milliseconds))])))

    (define/private (kill-running)
      (when running
        (with-handlers ([(lambda (_) #t) void]) (subprocess-kill running #t))
        (set! running #f)))

    ;; Write the buffer somewhere the document's own relative
    ;; `require`s and `define-runtime-path`s still resolve -- which
    ;; means a sibling of the real file, not a temp directory.  A
    ;; clean buffer skips this and uses the real file, so the existing
    ;; compiled/ cache applies.
    (define/private (materialize)
      (define src (get-source))
      (cond
        [(not src) (values #f #f void)]
        [else
         (define path (car src))
         (define text (cadr src))
         (define modified? (caddr src))
         (cond
           [(not path) (values #f #f void)]
           [(not modified?) (values path (path-only path) void)]
           [else
            (define dir (path-only path))
            (define ext (or (path-get-extension path) #".rkt"))
            (define tmp (make-temporary-file
                         (string-append "drpreview~a" (bytes->string/utf-8 ext #\?))
                         #f dir))
            (call-with-output-file tmp #:exists 'truncate/replace
              (lambda (o) (display text o)))
            (values tmp dir (lambda () (with-handlers ([(lambda (_) #t) void])
                                         (delete-file tmp))))])]))

    ;; Introspection, used by the frame and by tests.
    (define/public (render-outcome) outcome)
    (define/public (block-count) (if blocks (length blocks) 0))
    (define/public (status-text) (send status-message get-label))
    (define/public (doc-editor) doc-text)

    (define/public (render-now)
      (kill-running)
      (set! outcome #f)
      (set! generation (add1 generation))
      (define seq generation)
      (define-values (src dir cleanup) (materialize))
      (cond
        [(not src)
         (set! blocks #f)
         (render-message! doc-text
                          "Save this file to a directory, then press Render.\n\nThe preview shows any module that provides a scribble `doc`."
                          zoom)
         (status "")]
        [else
         (define text (cadr (get-source)))
         (set! in-flight? #t)
         (status "Rendering…")
         (send render-button enable #f)
         (define started (current-inexact-milliseconds))
         (void
          (thread
          (lambda ()
            (define result (run-extract src dir (lambda (sp) (set! running sp))))
            (cleanup)
            (define elapsed (/ (- (current-inexact-milliseconds) started) 1000.0))
            (queue-callback
             (lambda ()
               (when (= seq generation)
                 (set! running #f)
                 (set! in-flight? #f)
                 (send render-button enable #t)
                 (set! last-rendered text)
                 (case (car result)
                   [(ok)
                    (set! blocks (cdr result))
                    (set! outcome 'ok)
                    (relayout)
                    (status (format "~a blocks · ~a s" (length blocks) (real->decimal-string elapsed 1)))]
                   [else
                    (set! blocks #f)
                    (set! outcome 'error)
                    (render-error! doc-text (cadr result) (caddr result) zoom)
                    (status "Error")])))
             #f))))]))

    ;; Called when the pane is revealed and has nothing in it yet.
    (define/public (ensure-rendered)
      (unless (or blocks in-flight?)
        (render-message! doc-text "Press Render to build a preview." zoom)))

    (define/public (shutdown)
      (send auto-timer stop)
      (set! generation (add1 generation))   ; discard anything still in flight
      (set! in-flight? #f)
      (kill-running))

    (render-message! doc-text "Press Render to build a preview." zoom)))

;; Run extract.rkt on `src` and return its RESULT.
(define (run-extract src dir note-subprocess)
  (with-handlers ([(lambda (_) #t)
                   (lambda (e)
                     (list 'err
                           (if (exn? e) (exn-message e) (format "~a" e))
                           ""))])
    (unless racket-exe
      (error 'preview "cannot find the `racket` executable"))
    (parameterize ([current-directory dir]
                   [current-environment-variables (env-with-tool-paths)]
                   [current-subprocess-custodian-mode 'kill])
      (define-values (sp out in err)
        (subprocess #f #f #f racket-exe
                    (path->string extract-module)
                    (path->string src)))
      (note-subprocess sp)
      (close-output-port in)
      ;; Drain both pipes concurrently; a full stderr buffer would
      ;; otherwise deadlock a document that logs a lot.
      (define ob (box ""))
      (define eb (box ""))
      (define t1 (thread (lambda () (set-box! ob (port->string out)))))
      (define t2 (thread (lambda () (set-box! eb (port->string err)))))
      (subprocess-wait sp)
      (thread-wait t1)
      (thread-wait t2)
      (close-input-port out)
      (close-input-port err)
      (define o (unbox ob))
      (define code (subprocess-status sp))
      (cond
        [(and (eqv? 0 code) (not (string=? (string-trim o) "")))
         (with-handlers ([(lambda (_) #t)
                          (lambda (_)
                            (list 'err "Could not read the preview output."
                                  (string-append o "\n" (unbox eb))))])
           (define v (read (open-input-string o)))
           (if (and (pair? v) (memq (car v) '(ok err)))
               v
               (list 'err "Unexpected preview output." o)))]
        [(eqv? 0 code)
         (list 'err "The preview process produced no output." (unbox eb))]
        [else
         (list 'err (format "The preview process exited with status ~a." code)
               (string-append o "\n" (unbox eb)))]))))
