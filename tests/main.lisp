(defpackage feng/tests/main
  (:shadow #:search)
  (:use :cl
        :feng
        :rove))
(in-package :feng/tests/main)

;; NOTE: To run this test file, execute `(asdf:test-system :feng)' in your Lisp.
;; Feng symbols are qualified because CL:SEARCH would collide with FENG:SEARCH.

(defun fen (string)
  (monsoon:position-from-fen string))

(deftest pst-orientation
  (testing "white reads tables flipped, black reads them directly"
    (ok (= (feng:mg-pst-value :pawn :white (monsoon:sq :e4)) 17))
    (ok (= (feng:mg-pst-value :pawn :white (monsoon:sq :e2)) -15))
    (ok (= (feng:mg-pst-value :pawn :black (monsoon:sq :e7)) -15))
    (ok (= (feng:mg-pst-value :pawn :black (monsoon:sq :e2)) 68))
    (ok (= (feng:eg-pst-value :pawn :white (monsoon:sq :e4)) -7))
    (ok (= (feng:mg-pst-value :king :white (monsoon:sq :g1)) 24))))

(deftest evaluate-tapered
  (testing "bare positions score their endgame halves"
    (let ((pos (fen "k7/8/8/8/4P3/8/8/7K w - - 0 1")))
      (multiple-value-bind (mg eg phase)
          (feng:evaluate-parts pos)
        (ok (= mg 126))
        (ok (= eg 109))
        (ok (= phase 256)))
      (ok (= (feng:evaluate pos) 109))
      (ok (= (feng:evaluate (fen "k7/8/8/8/4P3/8/8/7K b - - 0 1")) -109)))))

(deftest evaluate-startpos-symmetry
  (testing "startpos terms cancel; only the tempo bonus remains"
    (ok (= (feng:game-phase (fen monsoon:+uci-startpos-fen+)) 0))
    (ok (= (feng:evaluate (fen monsoon:+uci-startpos-fen+)) 15))
    (ok (= (feng:evaluate
            (fen "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR b KQkq - 0 1"))
           -15))))

(deftest evaluate-bishop-pair
  (testing "the pair bonus lands in both scores"
    (multiple-value-bind (mg eg phase)
        (feng:evaluate-parts (fen "k7/8/8/8/8/8/8/KBB5 w - - 0 1"))
      (ok (= mg 743))
      (ok (= eg 607))
      (ok (= phase 235)))))

(deftest evaluate-rook-open
  (testing "an open file pays the rook"
    (multiple-value-bind (mg eg phase)
        (feng:evaluate-parts (fen "k7/8/8/8/8/8/8/K5R1 w - - 0 1"))
      (ok (= mg 465))
      (ok (= eg 528))
      (ok (= phase 235)))))

(deftest evaluate-doubled
  (testing "doubled pawns pay the penalty"
    (multiple-value-bind (mg eg)
        (feng:evaluate-parts (fen "k7/8/8/8/8/4P3/4P3/7K w - - 0 1"))
      (ok (= mg 152))
      (ok (= eg 190)))))

(deftest evaluate-insufficient
  (testing "bare minors with nothing else score zero"
    (ok (= (feng:evaluate (fen "k7/8/8/8/8/8/8/KB6 w - - 0 1")) 0))
    (ok (= (feng:evaluate (fen "k7/8/8/8/8/8/8/KB6 b - - 0 1")) 0))))

(deftest search-finds-mate
  (testing "depth 2 finds the rook mate and reports it"
    (let* ((pos (fen "k7/8/1K6/8/8/8/8/7R w - - 0 1"))
           (engine (feng:make-engine))
           (params (monsoon:make-uci-go-parameters :depth 2)))
      (multiple-value-bind (best ponder info)
          (feng:search engine pos params)
        (declare (ignore ponder))
        (ok (string= (monsoon:uci-move-string best) "h1h8"))
        (ok (= (getf info :score-mate) 1))))))

(deftest search-stalemate
  (testing "stalemate scores zero and yields no best move"
    (let ((pos (fen "k7/8/1Q6/8/8/8/8/7K b - - 0 1")))
      (ok (= (feng:negamax pos 3 (- feng:+inf-score+) feng:+inf-score+ 0) 0))
      (ok (null (feng:search (feng:make-engine) pos
                             (monsoon:make-uci-go-parameters :depth 3)))))))

(deftest search-startpos
  (testing "depth 2 from the start position returns a legal move"
    (let* ((pos (fen monsoon:+uci-startpos-fen+))
           (engine (feng:make-engine))
           (best (feng:search engine pos
                              (monsoon:make-uci-go-parameters :depth 2))))
      (ok (member best (monsoon:generate-legal-moves pos))))))

(deftest tt-round-trip
  (testing "entries store and probe back with mate adjustment"
    (let* ((pos (fen "k7/8/1K6/8/8/8/8/7R w - - 0 1"))
           (mate-move (monsoon:uci-parse-move pos "h1h8")))
      (feng:tt-clear)
      (feng:tt-store pos 4 99998 :lower mate-move 2)
      (multiple-value-bind (score flag depth move found-p)
          (feng:tt-probe pos 4)
        (ok found-p)
        (ok (= score 99996))
        (ok (eq flag :lower))
        (ok (= depth 4))
        (ok (= move mate-move)))
      (feng:tt-store pos 3 35 :exact 0 5)
      (multiple-value-bind (score flag depth move found-p)
          (feng:tt-probe pos 1)
        (ok found-p)
        (ok (= score 35))
        (ok (eq flag :exact))
        (ok (= depth 3))
        (ok (zerop move))))))

(deftest tt-warm-mate
  (testing "a warm table preserves the forced mate and cuts nodes"
    (let* ((pos (fen "k7/8/1K6/3p4/8/8/8/3Q4 w - - 0 1"))
           (engine (feng:make-engine))
           (params (monsoon:make-uci-go-parameters :depth 3)))
      (feng:tt-clear)
      (feng:search engine pos params)
      (let ((cold feng:*nodes*))
        (multiple-value-bind (best ponder info)
            (feng:search engine pos params)
          (declare (ignore ponder))
            (ok (string= (monsoon:uci-move-string best) "d1d5"))
          (ok (= (getf info :score-mate) 2))
          (ok (< feng:*nodes* cold)))))))

(deftest tt-transposition-cuts-nodes
  (testing "a warm table reduces nodes on the start position"
    (let* ((pos (fen monsoon:+uci-startpos-fen+))
           (engine (feng:make-engine))
           (params (monsoon:make-uci-go-parameters :depth 3)))
      (feng:tt-clear)
      (feng:search engine pos params)
      (let ((cold feng:*nodes*))
        (ok (plusp cold))
        (feng:search engine pos params)
        (ok (< feng:*nodes* cold))))))

(deftest mvvlva-captures
  (testing "captures lead by victim then attacker, quiets trail"
    (let* ((pos (fen "k7/8/8/3q1r1/6P1/4N3/8/K7 w - - 0 1"))
           (moves (monsoon:generate-legal-moves pos))
           (ordered (feng:order-moves pos moves))
           (scores (mapcar (lambda (move) (feng:move-order-score pos move))
                           ordered)))
      (ok (equal (mapcar #'monsoon:uci-move-string (subseq ordered 0 3))
                 '("e3d5" "g4f5" "e3f5")))
      (ok (every #'>= scores (rest scores)))
      (ok (zerop (feng:move-order-score pos (monsoon:uci-parse-move pos "a1b1")))))))

(deftest mvvlva-hash-first
  (testing "a stored quiet move leads even over captures"
    (let* ((pos (fen "k7/8/8/3q1r1/6P1/4N3/8/K7 w - - 0 1"))
           (hash (monsoon:uci-parse-move pos "a1b1")))
      (feng:tt-clear)
      (feng:tt-store pos 9 0 :exact hash 0)
      (ok (string= (monsoon:uci-move-string
                    (first (feng:order-moves
                            pos (monsoon:generate-legal-moves pos) hash)))
                     "a1b1")))))

(deftest mvvlva-en-passant
  (testing "en passant ranks as a pawn capture and leads quiets"
    (let* ((pos (fen "k7/8/8/3pP3/8/8/8/K7 w - d6 0 1"))
           (ordered (feng:order-moves pos (monsoon:generate-legal-moves pos))))
      (ok (plusp (feng:move-order-score pos (monsoon:uci-parse-move pos "e5d6"))))
      (ok (string= (monsoon:uci-move-string (first ordered)) "e5d6")))))

(deftest mvvlva-promotions
  (testing "promotions rank by promoted piece ahead of quiets"
    (let* ((pos (fen "k7/8/8/8/8/8/p7/7K b - - 0 1"))
           (ordered (feng:order-moves pos (monsoon:generate-legal-moves pos))))
      (ok (equal (mapcar #'monsoon:uci-move-string (subseq ordered 0 4))
                 '("a2a1q" "a2a1r" "a2a1b" "a2a1n"))))))

(deftest search-iterative-deepening
  (testing "deepening stops at a mate quiescence proves at depth one"
    (let* ((pos (fen "k7/8/1K6/8/8/8/8/7R w - - 0 1"))
           (engine (feng:make-engine))
           (params (monsoon:make-uci-go-parameters :depth 5)))
      (feng:tt-clear)
      (multiple-value-bind (best ponder info)
          (feng:search engine pos params)
        (declare (ignore ponder))
        (ok (string= (monsoon:uci-move-string best) "h1h8"))
        (ok (= (getf info :score-mate) 1))
        (ok (= (getf info :depth) 1))))))

(deftest search-deterministic
  (testing "identical searches visit identical node counts"
    (let* ((pos (fen monsoon:+uci-startpos-fen+))
           (engine (feng:make-engine))
           (params (monsoon:make-uci-go-parameters :depth 3)))
      (feng:tt-clear)
      (feng:search engine pos params)
      (let ((first-run feng:*nodes*))
        (feng:tt-clear)
        (feng:search engine pos params)
        (ok (= feng:*nodes* first-run))))))


(deftest quiescence-stand-pat
  (testing "no captures means the static evaluation stands pat"
    (let ((pos (fen monsoon:+uci-startpos-fen+)))
      (ok (= (feng:quiescence pos
                               (- feng:+inf-score+)
                               feng:+inf-score+
                               1)
             (feng:evaluate pos))))))

(deftest quiescence-recapture
  (testing "a capture that loses to the recapture is declined"
    (let ((pos (fen "k7/8/4p3/3p4/8/2N5/8/K7 w - - 0 1")))
      (ok (= (feng:quiescence pos
                               (- feng:+inf-score+)
                               feng:+inf-score+
                               1)
             (feng:evaluate pos))))))

(deftest search-check-extension
  (testing "a forced checking mate appears an iteration early"
    (let* ((pos (fen "k7/8/1K6/3p4/8/8/8/3Q4 w - - 0 1"))
           (engine (feng:make-engine)))
      (feng:tt-clear)
      (multiple-value-bind (best1 ponder1 info1)
          (feng:search engine pos (monsoon:make-uci-go-parameters :depth 1))
        (declare (ignore best1 ponder1))
        (ok (null (getf info1 :score-mate))))
      (multiple-value-bind (best ponder info)
          (feng:search engine pos (monsoon:make-uci-go-parameters :depth 2))
        (declare (ignore ponder))
          (ok (string= (monsoon:uci-move-string best) "d1d5"))
        (ok (= (getf info :score-mate) 2))
        (ok (= (getf info :depth) 2))))))

(deftest search-score-stability
  (testing "quiescence keeps startpos scores stable across depths"
    (let* ((pos (fen monsoon:+uci-startpos-fen+))
           (engine (feng:make-engine))
           (score-at (lambda (depth)
                       (feng:tt-clear)
                       (multiple-value-bind (best ponder info)
                           (feng:search
                            engine pos
                            (monsoon:make-uci-go-parameters :depth depth))
                         (declare (ignore best ponder))
                         (getf info :score-cp)))))
      (let ((s4 (funcall score-at 4))
            (s5 (funcall score-at 5))
            (s6 (funcall score-at 6)))
        (ok (and s4 s5 s6))
        (ok (<= (max s4 s5 s6) (+ 50 (min s4 s5 s6))))))))

(deftest quiet-killers-history
  (testing "a killer leads the quiets and history orders the rest"
    (let* ((pos (fen "k7/8/8/3q1r1/6P1/4N3/8/K7 w - - 0 1"))
           (moves (monsoon:generate-legal-moves pos)))
      (feng:clear-quiet-heuristics)
      (setf (aref feng:*killers* 6) (monsoon:uci-parse-move pos "a1b2"))
      (setf (aref feng:*history* 1) 300)
      (let ((ordered (feng:order-moves pos moves 0 3)))
        (ok (equal (mapcar #'monsoon:uci-move-string (subseq ordered 0 3))
                   '("e3d5" "g4f5" "e3f5")))
        (ok (string= (monsoon:uci-move-string (fourth ordered)) "a1b2"))
        (ok (string= (monsoon:uci-move-string (fifth ordered)) "a1b1"))))))

(deftest quiet-cutoff-recording
  (testing "a quiet cutoff becomes a killer and bumps its history"
    (let* ((pos (fen "k7/8/8/3q1r1/6P1/4N3/8/K7 w - - 0 1"))
           (move (monsoon:uci-parse-move pos "a1b1")))
      (feng:clear-quiet-heuristics)
      (feng:record-quiet-cutoff pos move 5 3)
      (ok (eql move (aref feng:*killers* 10)))
      (ok (= (aref feng:*history* 1) 9))
      (let ((other (monsoon:uci-parse-move pos "a1b2")))
        (feng:record-quiet-cutoff pos other 5 3)
        (ok (eql other (aref feng:*killers* 10)))
        (ok (eql move (aref feng:*killers* 11)))))))
