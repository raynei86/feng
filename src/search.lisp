;;;; Fixed-depth alpha-beta search with a transposition table.

(in-package #:feng)

(defun negamax (pos depth alpha beta ply)
  "Negamax alpha-beta over POS at fixed DEPTH, consulting the
transposition table for cutoffs and for a move to try first.

The score is from the side to move's perspective; ALPHA and BETA are the
usual bounds. PLY is the distance from the root and ranks mates: being
mated sooner is worse, so mates are found as early as possible."
  (declare (type monsoon:position pos)
           (type fixnum depth alpha beta ply)
           (values fixnum))
  (incf *nodes*)
  (if (zerop depth)
      (evaluate pos)
      (let ((moves (monsoon:generate-legal-moves pos)))
        (if (null moves)
            (if (monsoon:king-in-check-p pos (monsoon:pos-side-to-move pos))
                (- ply +mate-score+)
                0)
            (multiple-value-bind (tt-score tt-flag tt-depth tt-move found-p)
                (tt-probe pos ply)
              (when (and found-p (>= tt-depth depth))
                (case tt-flag
                  (:exact (return-from negamax tt-score))
                  (:lower (when (>= tt-score beta)
                            (return-from negamax tt-score)))
                  (:upper (when (<= tt-score alpha)
                            (return-from negamax tt-score)))))
              (when (and found-p (plusp tt-move) (member tt-move moves))
                (setf moves (cons tt-move (remove tt-move moves))))
              (let ((best most-negative-fixnum)
                    (best-move 0)
                    (flag :upper))
                (declare (type fixnum best)
                         (type monsoon:move best-move))
                (dolist (move moves best)
                  (let ((score (- (negamax (monsoon:do-move pos move)
                                           (1- depth)
                                           (- beta)
                                           (- alpha)
                                           (1+ ply)))))
                    (declare (type fixnum score))
                    (when (> score best)
                      (setf best score
                            best-move move))
                    (when (>= score beta)
                      (setf flag :lower)
                      (return))
                    (when (> score alpha)
                      (setf alpha score))))
                (unless (eq flag :lower)
                  (setf flag (if (> best alpha) :exact :upper)))
                (tt-store pos depth best flag best-move ply)
                best))))))

(defun score-info (score)
  "The score part of the final info plist: mate distance or centipawns."
  (declare (type fixnum score))
  (if (> (abs score) (- +mate-score+ 1000))
      (let ((moves (ceiling (- +mate-score+ (abs score)) 2)))
        (list :score-mate (if (plusp score) moves (- moves))))
      (list :score-cp score)))

(defun search (engine position params)
  "The engine's search function: fixed-depth alpha-beta over POSITION.

DEPTH comes from the go parameters and defaults to 4. Returns the best
move, no ponder move, and the final info plist. Honors a stop request
between root moves by returning the best move found so far."
  (declare (type monsoon:uci-engine engine)
           (type monsoon:position position)
           (type monsoon:uci-go-parameters params))
  (let* ((depth (or (monsoon:uci-go-param-depth params) 4))
         (moves (monsoon:generate-legal-moves position)))
    (if (null moves)
        (values nil nil nil)
        (let ((best-move (first moves))
              (best-score most-negative-fixnum)
              (alpha (- +inf-score+))
              (beta +inf-score+))
          (declare (type fixnum best-score alpha beta))
          (setf *nodes* 0)
          (dolist (move moves)
            (let ((score (- (negamax (monsoon:do-move position move)
                                     (1- depth)
                                     (- beta)
                                     (- alpha)
                                     1))))
              (declare (type fixnum score))
              (when (> score best-score)
                (setf best-score score
                      best-move move))
              (when (> score alpha)
                (setf alpha score))
              (when (monsoon:uci-stop-requested-p engine)
                (return))))
          (values best-move
                  nil
                  (append (list :depth depth)
                          (score-info best-score)
                          (list :nodes *nodes*)))))))

(defmethod monsoon:uci-new-game ((engine feng-engine))
  (tt-clear))

(defun make-engine ()
  "A Feng engine with the search attached."
  (make-instance 'feng-engine :search-function #'search))

(defun main ()
  "Run Feng over standard input and output, speaking UCI."
  (monsoon:uci-run (make-engine)))
