;;;; Tapered evaluation: PeSTO tables plus positional terms.

(in-package #:feng)

(defconstant +total-phase+ 24
  "Midgame weight of all phase-carrying pieces: 4 knights, 4 bishops at 1
each, 4 rooks at 2, and 2 queens at 4.")

(serapeum:defconst +piece-phase+
  #(0 1 1 2 4 0)
  "Phase contribution per piece index; pawns and kings carry none.")

(defconstant +tempo-mg+ 15
  "Midgame bonus for the side to move, tapered to zero by the phase.")

(defconstant +bishop-pair-mg+ 30)
(defconstant +bishop-pair-eg+ 45)

(defconstant +isolated-penalty-mg+ 12)
(defconstant +isolated-penalty-eg+ 8)

(defconstant +doubled-penalty-mg+ 10)
(defconstant +doubled-penalty-eg+ 15)

(serapeum:defconst +passed-mg+
  #(0 0 5 10 15 25 40 60)
  "Passed pawn bonus by rank counted from the pawn's home side.")
(serapeum:defconst +passed-eg+
  #(0 0 10 20 35 60 100 150))

(defconstant +rook-open-mg+ 25)
(defconstant +rook-open-eg+ 12)
(defconstant +rook-semiopen-mg+ 12)
(defconstant +rook-semiopen-eg+ 6)

(defconstant +shield-penalty-mg+ 12
  "Midgame penalty per pawn-shield file left open next to the king.")

(declaim (inline next-bit piece-index))

(defun next-bit (bb)
  "Index of the least significant set bit of BB."
  (1- (integer-length (logand bb (- bb)))))

(defun piece-index (piece)
  (ecase piece
    (:pawn 0) (:knight 1) (:bishop 2)
    (:rook 3) (:queen 4) (:king 5)))

(serapeum:defconst +files+
  (let ((v (make-array 8)))
    (dotimes (f 8)
      (setf (aref v f)
            (loop for r below 8 sum (ash 1 (+ (* r 8) f)))))
    v))

(serapeum:defconst +ranks+
  (let ((v (make-array 8)))
    (dotimes (r 8)
      (setf (aref v r)
            (loop for f below 8 sum (ash 1 (+ (* r 8) f)))))
    v))

(serapeum:defconst +adjacent-files+
  (let ((v (make-array 8)))
    (dotimes (f 8)
      (setf (aref v f)
            (logior (if (> f 0) (aref +files+ (1- f)) 0)
                    (if (< f 7) (aref +files+ (1+ f)) 0))))
    v))

(serapeum:defconst +white-passed-mask+
  (let ((v (make-array 64)))
    (dotimes (sq 64)
      (let ((m 0) (f (mod sq 8)) (r (floor sq 8)))
        (loop for ff in (list (1- f) f (1+ f))
              when (<= 0 ff 7)
              do (loop for rr from (1+ r) to 7
                       do (setf m (logior m (ash 1 (+ (* rr 8) ff))))))
        (setf (aref v sq) m)))
    v))

(serapeum:defconst +black-passed-mask+
  (let ((v (make-array 64)))
    (dotimes (sq 64)
      (let ((m 0) (f (mod sq 8)) (r (floor sq 8)))
        (loop for ff in (list (1- f) f (1+ f))
              when (<= 0 ff 7)
              do (loop for rr from 0 below r
                       do (setf m (logior m (ash 1 (+ (* rr 8) ff))))))
        (setf (aref v sq) m)))
    v))

(defun mg-pst-value (piece color square)
  "Midgame piece-square bonus of PIECE on SQUARE for COLOR."
  (aref (aref +mg-psts+ (piece-index piece))
        (if (eq color :white) (logxor square 56) square)))

(defun eg-pst-value (piece color square)
  "Endgame piece-square bonus of PIECE on SQUARE for COLOR."
  (aref (aref +eg-psts+ (piece-index piece))
        (if (eq color :white) (logxor square 56) square)))

(defun mg-material-value (piece)
  "Midgame material value of PIECE; kings count zero."
  (aref +mg-values+ (piece-index piece)))

(defun eg-material-value (piece)
  "Endgame material value of PIECE; kings count zero."
  (aref +eg-values+ (piece-index piece)))

(defun game-phase (pos)
  "Game phase scaled to 0..256: 0 is the full midgame, 256 a bare endgame."
  (declare (type monsoon:position pos) (values fixnum))
  (let ((phase +total-phase+)
        (boards (monsoon:pos-boards pos)))
    (dotimes (code 12)
      (decf phase (* (aref +piece-phase+ (ash code -1))
                    (logcount (aref boards code)))))
    (floor (+ (* (max 0 phase) 256) 12) +total-phase+)))

(defun insufficient-material-p (boards)
  "True when neither side can force mate: no pawns, rooks, or queens, and
at most one minor piece per side."
  (and (zerop (logior (aref boards 0) (aref boards 1)
                      (aref boards 6) (aref boards 7)
                      (aref boards 8) (aref boards 9)))
       (<= (+ (logcount (aref boards 2)) (logcount (aref boards 4))) 1)
       (<= (+ (logcount (aref boards 3)) (logcount (aref boards 5))) 1)))

(defun king-shield-missing (own-pawns king-sq whitep)
  "Count shield files around the king with no friendly pawn on the two
ranks in front of it."
  (let* ((f (mod king-sq 8))
         (r (floor king-sq 8))
         (front (if whitep
                    (logior (aref +ranks+ (min 7 (1+ r)))
                            (aref +ranks+ (min 7 (+ r 2))))
                    (logior (aref +ranks+ (max 0 (1- r)))
                            (aref +ranks+ (max 0 (- r 2))))))
         (missing 0))
    (loop for ff in (list (1- f) f (1+ f))
          when (<= 0 ff 7)
          do (unless (plusp (logand own-pawns
                                    (logand front (aref +files+ ff))))
               (incf missing)))
    missing))

(defun evaluate-parts (pos)
  "The white-relative evaluation components of POS as
(values midgame endgame phase), with PHASE scaled to 0..256.

Every positional term lands in the score it belongs to, so the phase
interpolation tapers it naturally."
  (declare (type monsoon:position pos)
           (values fixnum fixnum fixnum))
  (let* ((boards (monsoon:pos-boards pos))
         (phase +total-phase+)
         (mg 0)
         (eg 0))
    (declare (type fixnum phase mg eg))
    (dotimes (code 12)
      (let ((bb (aref boards code)))
        (unless (zerop bb)
          (let* ((piece-idx (ash code -1))
                 (whitep (evenp code))
                 (sign (if whitep 1 -1))
                 (mgv (aref +mg-values+ piece-idx))
                 (egv (aref +eg-values+ piece-idx))
                 (mtab (aref +mg-psts+ piece-idx))
                 (etab (aref +eg-psts+ piece-idx)))
            (decf phase (* (aref +piece-phase+ piece-idx) (logcount bb)))
            (loop with c = bb
                  while (plusp c)
                  for sq = (next-bit c)
                  do (let ((idx (if whitep (logxor sq 56) sq)))
                       (incf mg (* sign (+ mgv (aref mtab idx))))
                       (incf eg (* sign (+ egv (aref etab idx))))
                       (setf c (logandc2 c (ash 1 sq)))))))))
    (when (>= (logcount (aref boards 4)) 2)
      (incf mg +bishop-pair-mg+) (incf eg +bishop-pair-eg+))
    (when (>= (logcount (aref boards 5)) 2)
      (decf mg +bishop-pair-mg+) (decf eg +bishop-pair-eg+))
    (flet ((pawn-terms (own enemy whitep)
             (let ((sign (if whitep 1 -1)))
               (loop with c = own
                     while (plusp c)
                     for sq = (next-bit c)
                     do (setf c (logandc2 c (ash 1 sq)))
                        (let ((rank (if whitep (floor sq 8) (- 7 (floor sq 8)))))
                          (when (zerop (logand enemy
                                               (aref (if whitep
                                                         +white-passed-mask+
                                                         +black-passed-mask+)
                                                     sq)))
                            (incf mg (* sign (aref +passed-mg+ rank)))
                            (incf eg (* sign (aref +passed-eg+ rank))))
                          (when (zerop (logand own (aref +adjacent-files+ (mod sq 8))))
                            (decf mg (* sign +isolated-penalty-mg+))
                            (decf eg (* sign +isolated-penalty-eg+))))))))
      (pawn-terms (aref boards 0) (aref boards 1) t)
      (pawn-terms (aref boards 1) (aref boards 0) nil))
    (dotimes (f 8)
      (let ((file (aref +files+ f)))
        (let ((n (logcount (logand (aref boards 0) file))))
          (when (> n 1)
            (decf mg (* (1- n) +doubled-penalty-mg+))
            (decf eg (* (1- n) +doubled-penalty-eg+))))
        (let ((n (logcount (logand (aref boards 1) file))))
          (when (> n 1)
            (incf mg (* (1- n) +doubled-penalty-mg+))
            (incf eg (* (1- n) +doubled-penalty-eg+))))))
    (flet ((rook-terms (own-pawns enemy-pawns rooks whitep)
             (let ((sign (if whitep 1 -1)))
               (loop with c = rooks
                     while (plusp c)
                     for sq = (next-bit c)
                     do (setf c (logandc2 c (ash 1 sq)))
                        (let* ((file (aref +files+ (mod sq 8)))
                               (own (logand own-pawns file))
                               (enemy (logand enemy-pawns file)))
                          (cond ((and (zerop own) (zerop enemy))
                                 (incf mg (* sign +rook-open-mg+))
                                 (incf eg (* sign +rook-open-eg+)))
                                ((zerop own)
                                 (incf mg (* sign +rook-semiopen-mg+))
                                 (incf eg (* sign +rook-semiopen-eg+)))))))))
      (rook-terms (aref boards 0) (aref boards 1) (aref boards 6) t)
      (rook-terms (aref boards 1) (aref boards 0) (aref boards 7) nil))
    (unless (zerop (aref boards 10))
      (decf mg (* +shield-penalty-mg+
                  (king-shield-missing (aref boards 0)
                                       (next-bit (aref boards 10)) t))))
    (unless (zerop (aref boards 11))
      (incf mg (* +shield-penalty-mg+
                  (king-shield-missing (aref boards 1)
                                       (next-bit (aref boards 11)) nil))))
    (values mg eg (floor (+ (* (max 0 phase) 256) 12) +total-phase+))))

(defun evaluate (pos)
  "Static evaluation of POS in centipawns, from the side to move's
perspective: a tapered blend of the midgame and endgame scores plus a
phase-tapered tempo bonus."
  (declare (type monsoon:position pos) (values fixnum))
  (if (insufficient-material-p (monsoon:pos-boards pos))
      0
      (multiple-value-bind (mg eg phase) (evaluate-parts pos)
        (let* ((score (floor (+ (* mg (- 256 phase)) (* eg phase)) 256))
                  (tempo (floor (* +tempo-mg+ (- 256 phase)) 256))
                  (sign (if (eq (monsoon:pos-side-to-move pos) :white) 1 -1)))
             (* sign (+ score tempo))))))
