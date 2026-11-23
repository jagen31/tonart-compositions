#lang racket
(require "scores/quartet-in-g-minor.rkt")
(printf "exports:\n")
(local-require racket/list)
(for ([id (in-list (sort (map symbol->string
                              (namespace-mapped-symbols
                               (variable-reference->namespace
                                (#%variable-reference))))
                         string<?))]
      #:when (regexp-match? #rx"^[a-zA-Z]" id))
  (printf "  ~a\n" id))
