;;;; Evaluation and all that good stuff

(in-package #:feng)

(declaim (inline material-value pst-value))

(defun material-value (piece)
  "Centipawn material value of PIECE. Kings count zero here: mate handling
is the search's job, not the evaluator's."
  (if (eq piece :king)
      0
      (cdr (assoc piece +material-values+ :test #'eq))))

(defun pst-value (piece color square)
  "Piece-square bonus for PIECE on SQUARE.

The tables are written with rank 8 as the first row, so White reads them
vertically flipped (XOR 56 flips the rank bits of a square) and Black
reads them directly."
  (let ((table (ecase piece
                 (:pawn   +pawn-pst+)
                 (:knight +knight-pst+)
                 (:bishop +bishop-pst+)
                 (:rook   +rook-pst+)
                 (:queen  +queen-pst+)
                 (:king   +king-pst+))))
    (if (eq color :white)
        (aref table (logxor square 56))
        (aref table square))))

(defun evaluate (pos)
  "Static evaluation of POS in centipawns, from the side to move's
perspective: positive means the side to move is ahead."
  (declare (type monsoon:position pos) (values fixnum))
  (let ((score 0))
    (declare (type fixnum score))
    (dotimes (square 64)
      (monsoon:with-square (piece color) pos square
        (when piece
          (let ((v (+ (material-value piece)
                      (pst-value piece color square))))
            (declare (type fixnum v))
            (if (eq color :white)
                (incf score v)
                (decf score v))))))
    (if (eq (monsoon:pos-side-to-move pos) :white)
        score
        (- score))))
