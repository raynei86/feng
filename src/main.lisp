(uiop:define-package feng
  (:shadow #:search)
  (:use #:cl)
  (:export #:feng-engine
           #:make-engine
           #:main
           #:search
           #:negamax
             #:move-order-score
             #:order-moves
             #:quiescence
             #:*killers*
             #:*history*
             #:clear-quiet-heuristics
             #:record-quiet-cutoff
           #:score-info
           #:evaluate
           #:evaluate-parts
           #:game-phase
           #:mg-pst-value
           #:eg-pst-value
           #:mg-material-value
           #:eg-material-value
           #:insufficient-material-p
           #:+mate-score+
           #:+inf-score+
           #:tt-clear
           #:tt-store
           #:tt-probe
           #:*nodes*))
(in-package #:feng)

(defclass feng-engine (monsoon:uci-engine) ())

(defmethod monsoon:uci-engine-name ((engine feng-engine))
  "Feng")

(defmethod monsoon:uci-engine-author ((engine feng-engine))
  "Lihui Zhang")
