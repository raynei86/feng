(uiop:define-package feng
  (:use #:cl))
(in-package #:feng)

(defclass feng-engine (monsoon:uci-engine) ())

(defmethod monsoon:uci-engine-name ((engine feng-engine))
  "Feng")

(defmethod monsoon:uci-engine-author ((engine feng-engine))
  "Lihui Zhang")
