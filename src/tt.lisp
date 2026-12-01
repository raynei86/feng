;;;; Transposition table keyed on monsoon's Zobrist hash.

(in-package #:feng)

(defconstant +mate-score+ 100000
  "Score magnitude of a mate. A position where the side to move is mated
at ply P scores P minus this value, so shallower mates are worse for the
mated side and better for the mating side.")

(defconstant +inf-score+ 1000000
  "Search bound standing in for infinity. Far beyond any score the
evaluation can produce, and safely below the fixnum limit so negating it
never overflows.")

(defconstant +tt-size+ (expt 2 20)
  "Entry count of the transposition table. A power of two, so the index
is the low bits of the hash.")

(defconstant +tt-mask+ (1- +tt-size+))

(defconstant +tt-score-offset+ (expt 2 31)
  "Scores are stored as this offset plus the signed score, so they fit
in the unsigned 32-bit slot.")

(defconstant +tt-mate-threshold+ (- +mate-score+ 1000)
  "Scores beyond this magnitude are mate scores and travel through the
table adjusted by ply, so they stay correct relative to the root.")

;; Entry layout in the values word:
;;   bits  0..31  score + offset
;;   bits 32..34  flag (1 exact, 2 lower, 3 upper)
;;   bits 35..42  depth
;;   bits 43..62  move
(defconstant +tt-flag-offset+ 32)
(defconstant +tt-depth-offset+ 35)
(defconstant +tt-move-offset+ 43)

(defparameter *tt-keys*
  (make-array +tt-size+ :element-type '(unsigned-byte 64) :initial-element 0))

(defparameter *tt-values*
  (make-array +tt-size+ :element-type '(unsigned-byte 64) :initial-element 0))

(defparameter *nodes* 0
  "Negamax calls made by the most recent search.")

(declaim (inline tt-index tt-flag-code tt-code-flag))

(defun tt-index (pos)
  (logand (monsoon:pos-hash pos) +tt-mask+))

(defun tt-flag-code (flag)
  (ecase flag (:exact 1) (:lower 2) (:upper 3)))

(defun tt-code-flag (code)
  (ecase code (1 :exact) (2 :lower) (3 :upper)))

(defun tt-score-to-table (score ply)
  "Mate scores stored at PLY are shifted so they stay valid for other
plies that probe them."
  (cond ((>= score +tt-mate-threshold+) (+ score ply))
        ((<= score (- +tt-mate-threshold+)) (- score ply))
        (t score)))

(defun tt-score-from-table (score ply)
  (cond ((>= score +tt-mate-threshold+) (- score ply))
        ((<= score (- +tt-mate-threshold+)) (+ score ply))
        (t score)))

(defun tt-clear ()
  "Empty the transposition table."
  (fill *tt-keys* 0)
  (fill *tt-values* 0))

(defun tt-store (pos depth score flag move ply)
  "Record the search result for POS. Always replace."
  (declare (type monsoon:position pos)
           (type fixnum depth score ply)
           (type monsoon:move move))
  (let ((i (tt-index pos)))
    (setf (aref *tt-keys* i) (monsoon:pos-hash pos)
          (aref *tt-values* i)
          (logior (logand (+ +tt-score-offset+ (tt-score-to-table score ply))
                          #xFFFFFFFF)
                  (ash (tt-flag-code flag) +tt-flag-offset+)
                  (ash depth +tt-depth-offset+)
                  (ash move +tt-move-offset+)))))

(defun tt-probe (pos ply)
  "Return the entry for POS as (values score flag depth move found-p),
with mate scores adjusted to PLY. NIL when the position is not stored."
  (let ((h (monsoon:pos-hash pos)))
    (when (plusp h)
      (let ((i (logand h +tt-mask+)))
        (when (= (aref *tt-keys* i) h)
          (let* ((v (aref *tt-values* i))
                 (code (ldb (byte 3 +tt-flag-offset+) v)))
            (when (plusp code)
              (let ((raw (ldb (byte 32 0) v)))
                (values (tt-score-from-table (- raw +tt-score-offset+) ply)
                        (tt-code-flag code)
                        (ldb (byte 8 +tt-depth-offset+) v)
                        (ldb (byte 20 +tt-move-offset+) v)
                        t)))))))))
