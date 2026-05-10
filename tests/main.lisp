(defpackage feng/tests/main
  (:use :cl
        :feng
        :rove))
(in-package :feng/tests/main)

;; NOTE: To run this test file, execute `(asdf:test-system :feng)' in your Lisp.

(deftest test-target-1
  (testing "should (= 1 1) to be true"
    (ok (= 1 1))))
