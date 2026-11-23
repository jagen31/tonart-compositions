#lang racket/base

;; Subprocess entry point.  Given the path to a module, load it, pull
;; out its `doc` binding, and write a display list to stdout.
;;
;;   racket extract.rkt /path/to/program.scrbl
;;
;; This runs in its own process on purpose.  Expanding one of these
;; documents shells out to lilypond, runs sandboxed `@examples`
;; evaluators, and takes seconds; none of that should be able to wedge
;; or kill the IDE.
;;
;; Everything the document prints while loading -- lilypond's chatter
;; goes to stdout, since scribble.rkt invokes it through `system` --
;; is captured into a log and kept out of the way, because the display
;; list is the only thing allowed on the real stdout.

(require racket/port
         racket/path
         racket/class
         scribble/core
         "scribble-preview.rkt")

(provide extract-display-list)

(define (format-error e log)
  (define msg
    (if (exn? e)
        (let* ([base (exn-message e)]
               [locs (if (exn:srclocs? e) ((exn:srclocs-accessor e) e) '())]
               [loc (and (pair? locs) (car locs))])
          ;; Syntax errors already carry `file:line:col:` up front; only
          ;; add it for the ones that don't.
          (if (and loc (srcloc-source loc)
                   (not (regexp-match? #px"^[^\\s:]+:[0-9]+:[0-9]+:" base)))
              (format "~a:~a:~a: ~a"
                      (let ([s (srcloc-source loc)])
                        (if (path? s) (path->string (file-name-from-path s)) s))
                      (or (srcloc-line loc) "?")
                      (or (srcloc-column loc) "?")
                      base)
              base))
        (format "~a" e)))
  (list 'err msg log))

;; Returns a RESULT: `(ok BLOCK ...)` or `(err MESSAGE LOG)`.
(define (extract-display-list file)
  (define path (path->complete-path (if (path? file) file (string->path file))))
  (define dir (path-only path))
  (define log (open-output-string))
  (with-handlers ([(lambda (_) #t)
                   (lambda (e) (format-error e (get-output-string log)))])
    (parameterize ([current-output-port log]
                   [current-error-port log]
                   [current-directory dir]
                   [current-load-relative-directory dir])
      (define doc (dynamic-require path 'doc (lambda () #f)))
      (cond
        [(part? doc) (cons 'ok (doc->display-list doc))]
        [doc (list 'err
                   "This module's `doc` is not a scribble document."
                   (get-output-string log))]
        [else (list 'err
                    (format "~a provides no `doc`.\n\nThe preview renders scribble documents — a module in #lang scribble/manual, or any other module that provides `doc`."
                            (path->string (file-name-from-path path)))
                    (get-output-string log))]))))

(module+ main
  (define args (current-command-line-arguments))
  (unless (= 1 (vector-length args))
    (raise-user-error 'extract "expected exactly one file argument"))
  (define real-out (current-output-port))
  (write (extract-display-list (vector-ref args 0)) real-out)
  (flush-output real-out))
