#lang racket

(require "enumerate-tests.rkt"
         "enumerate-random-tests-v2.rkt"
         "path-utils.rkt")

;; path helpers (specific to gtp-benchmarks directory structure)
(define (benchmark-dir gtp-benchmarks-dir bench)
  (build-path gtp-benchmarks-dir "benchmarks" bench))

(define (benchmark-test-dir bench-dir)
  (build-path bench-dir "hand-tests"))

(define (benchmark-nontest-dir bench-dir)
  (build-path bench-dir "untyped"))

(define/contract (split-up-all-benchmarks! gtp-benchmarks-dir benchmarks)
   (->i ([gtp-benchmarks-dir path-to-existant-directory?]
         [benchmarks (gtp-benchmarks-dir)
                     (listof (and/c
                               string?
                               (flat-named-contract
                                 'benchmark-with-providectc-and-definectc?
                                 (λ (bench)
                                   (and
                                     (path-to-existant-directory?
                                      (build-path (benchmark-dir gtp-benchmarks-dir bench) "original-providectc"))
                                     (path-to-existant-directory?
                                      (build-path (benchmark-dir gtp-benchmarks-dir bench) "original-definectc")))))))])
        [result any/c])
  (define bench-dirs (map ((curry benchmark-dir) gtp-benchmarks-dir) benchmarks))
  (for ([bench-dir bench-dirs])
    (printf "Splitting up code in ~a\n" bench-dir)
    (split-up-code (benchmark-src-dir bench-dir)
                   (benchmark-test-dir bench-dir)
                   (benchmark-nontest-dir bench-dir))))

(define (split-random-tests! benchmarks)
  (for ([bm benchmarks])
    (make-random-tests! bm)))

(module+ main
  (require racket/cmdline)
  (define gtp-benchmarks-dir (make-parameter #f))
  (define benchmarks (make-parameter #f))
  (command-line #:once-each
                [("-g" "--gtp-benchmarks-dir")
                 path
                 "Path to gtp-benchmarks repository. Mandatory."
                 (gtp-benchmarks-dir path)]
                [("--contract-shape")
                 shape
                 "Shape of contract checks (\"providectc\" or \"definectc\")"
                 (contract-shape shape)]
                #:args benchmarks-to-split-up
                (benchmarks benchmarks-to-split-up))
  (split-up-all-benchmarks! (gtp-benchmarks-dir) (benchmarks))
  (split-random-tests! (benchmarks)))
