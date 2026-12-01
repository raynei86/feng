;;;; Fixed-depth alpha-beta search.

(in-package #:feng)

(defconstant +mate-score+ 100000
  "Score magnitude of a mate. A position where the side to move is mated
at ply P scores P minus this value, so shallower mates are worse for the
mated side and better for the mating side.")

(defconstant +inf-score+ 1000000
  "Search bound standing in for infinity. Far beyond any score the
evaluation can produce, and safely below the fixnum limit so negating it
never overflows.")

(defun negamax (pos depth alpha beta ply)
  "Negamax alpha-beta over POS at fixed DEPTH.

The score is from the side to move's perspective; ALPHA and BETA are the
usual bounds. PLY is the distance from the root and ranks mates: being
mated sooner is worse, so mates are found as early as possible."
  (declare (type monsoon:position pos)
           (type fixnum depth alpha beta ply)
           (values fixnum))
  (cond
    ((zerop depth)
     (evaluate pos))
    (t
     (let ((moves (monsoon:generate-legal-moves pos)))
       (cond
         ((null moves)
          (if (monsoon:king-in-check-p pos (monsoon:pos-side-to-move pos))
              (- ply +mate-score+)
              0))
         (t
          (let ((best most-negative-fixnum))
            (declare (type fixnum best))
            (dolist (move moves best)
              (let ((score (- (negamax (monsoon:do-move pos move)
                                        (1- depth)
                                        (- beta)
                                        (- alpha)
                                        (1+ ply)))))
                (declare (type fixnum score))
                (when (> score best)
                  (setf best score))
                (when (>= score beta)
                  (return best))
                (when (> score alpha)
                  (setf alpha score)))))))))))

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
                          (score-info best-score)))))))

(defun make-engine ()
  "A Feng engine with the search attached."
  (make-instance 'feng-engine :search-function #'search))

(defun main ()
  "Run Feng over standard input and output, speaking UCI."
  (monsoon:uci-run (make-engine)))
