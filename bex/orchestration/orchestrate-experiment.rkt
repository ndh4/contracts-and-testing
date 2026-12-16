#lang s-exp "experiment-lang.rkt"

(require "experiment-info.rkt")

(define-runtime-path status-file "../../../experiment-status.txt")

(with-configuration [nathaniel
                     teco]
  #:contract-levels max
  #:test-types "rand" "hand"
  #:contract-shape "definectc"
  #:only xmanage
  #:status-in status-file
  #:manual-outcome-recording
  (run-mode teco-prime #:record-outcomes))
