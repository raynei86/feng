;;;; Iterative-deepening alpha-beta search with MVV-LVA move ordering.

(in-package #:feng)

(serapeum:defconst +order-values+
  #(100 320 330 500 900 1000)
  "MVV-LVA ordering values indexed by piece index: a capture ranks by
its victim first, and among equal victims the least valuable attacker
leads. The king ranks last as an attacker; victims are never kings.")

(defconstant +max-search-depth+ 64
  "Depth bound of the deepening loop when a clock or an infinite go
governs instead of a requested depth. Deadlines and stop requests end
real searches far below it.")
(defconstant +delta-margin+ 200
  "Quiescence delta-pruning margin: a capture that cannot lift the
stand-pat score past alpha even with its victim value and this margin
is skipped.")
(defconstant +max-extension-ply+ 64
  "Check extensions stop at this distance from the root, so a cascade
of mutual checks cannot stretch a search without bound.")

(defconstant +max-qsearch-ply+ 128
  "Distance from the root at which the quiescence search stops and
returns the static evaluation.")

(defun capture-victim (pos move)
  "The piece keyword MOVE captures in POS, nil for a quiet move. En
passant counts as capturing a pawn."
  (declare (type monsoon:position pos)
           (type monsoon:move move))
  (monsoon:with-move (from to promotion flags) move
    (declare (ignore promotion flags))
    (if (monsoon:occupied-p pos to)
        (monsoon:piece-at pos to)
        ;; A pawn stepping onto the en passant square captures the pawn
        ;; that double-stepped past it.
        (when (and (eq (monsoon:piece-at pos from) :pawn)
                   (eql to (monsoon:pos-ep-square pos)))
            :pawn))))

(defun move-order-score (pos move)
  "MVV-LVA ordering score of MOVE in POS: captures and promotions lead,
ranked by the most valuable victim and then the least valuable
attacker; quiet moves score zero. En passant counts as capturing a
pawn."
  (declare (type monsoon:position pos)
           (type monsoon:move move)
           (values fixnum))
  (monsoon:with-move (from to promotion flags) move
    (declare (ignore to flags))
    (let ((score 0))
      (declare (type fixnum score))
      (let ((victim (capture-victim pos move)))
        (when victim
          (incf score (- (* 16 (aref +order-values+ (piece-index victim)))
                         (aref +order-values+
                               (piece-index (monsoon:piece-at pos from)))))))
      (when promotion
        (incf score (* 16 (aref +order-values+ (piece-index promotion)))))
      score)))

(defun order-moves (pos moves &optional (tt-move 0))
  "MOVES ordered best-first for the search: the transposition move when
it is among them, then captures and promotions by MVV-LVA, then quiet
moves. The sort is stable, so equally scored moves keep their
generation order and node counts stay deterministic."
  (declare (type monsoon:position pos)
           (type list moves)
           (type monsoon:move tt-move)
           (values list))
  (mapcar #'cdr
          (stable-sort (mapcar (lambda (move)
                                 (cons (if (eql move tt-move)
                                           most-positive-fixnum
                                           (move-order-score pos move))
                                       move))
                               moves)
                       #'> :key #'car)))
(defun loud-move-p (pos move)
  "True when MOVE is a capture or a promotion, the moves the quiescence
search considers."
  (declare (type monsoon:position pos)
           (type monsoon:move move))
  (monsoon:with-move (from to promotion flags) move
    (declare (ignore from to flags))
    (or promotion (capture-victim pos move))))

(defun loud-moves (pos)
  "The legal captures and promotions of POS."
  (declare (type monsoon:position pos) (values list))
  (remove-if-not (lambda (move) (loud-move-p pos move))
                 (monsoon:generate-legal-moves pos)))

(defun delta-skippable-p (pos move stand-pat alpha)
  "True when MOVE is a plain capture too small to lift STAND-PAT past
ALPHA even with its victim for free. Promotions never skip."
  (declare (type monsoon:position pos)
           (type monsoon:move move)
           (type fixnum stand-pat alpha))
  (monsoon:with-move (from to promotion flags) move
    (declare (ignore from to flags))
    (and (null promotion)
         (let ((victim (capture-victim pos move)))
           (and victim
                (<= (+ stand-pat
                       (aref +order-values+ (piece-index victim))
                       +delta-margin+)
                    alpha))))))

(defun quiescence (pos alpha beta ply)
  "Quiescence search at the horizon: stand pat when not in check and
search only captures and promotions, ranked by MVV-LVA, with delta
pruning skipping captures too small to lift the stand-pat score past
alpha. In check there is no standing pat: every evasion is searched,
and a node with none is mated. The transposition table is not used,
so depth-zero entries cannot churn it."
  (declare (type monsoon:position pos)
           (type fixnum alpha beta ply)
           (values fixnum))
  (incf *nodes*)
  (if (>= ply +max-qsearch-ply+)
      (evaluate pos)
      (let ((in-check (monsoon:king-in-check-p pos
                                               (monsoon:pos-side-to-move pos))))
        (if in-check
            (let ((moves (monsoon:generate-legal-moves pos)))
              (if (null moves)
                  (- ply +mate-score+)
                  (let ((best most-negative-fixnum))
                    (declare (type fixnum best))
                    (dolist (move (order-moves pos moves) best)
                      (let ((score (- (quiescence (monsoon:do-move pos move)
                                                  (- beta)
                                                  (- alpha)
                                                  (1+ ply)))))
                        (declare (type fixnum score))
                        (when (> score best)
                          (setf best score))
                        (when (>= score beta)
                          (return best))
                        (when (> score alpha)
                          (setf alpha score)))))))
            (let ((stand-pat (evaluate pos)))
              (declare (type fixnum stand-pat))
              (if (>= stand-pat beta)
                  stand-pat
                  (let ((best stand-pat))
                    (declare (type fixnum best))
                    (when (> stand-pat alpha)
                      (setf alpha stand-pat))
                    (dolist (move (order-moves pos (loud-moves pos)) best)
                      (unless (delta-skippable-p pos move stand-pat alpha)
                        (let ((score (- (quiescence (monsoon:do-move pos move)
                                                    (- beta)
                                                    (- alpha)
                                                    (1+ ply)))))
                          (declare (type fixnum score))
                          (when (> score best)
                            (setf best score))
                          (when (>= score beta)
                            (return best))
                          (when (> score alpha)
                              (setf alpha score))))))))))))

(defun negamax (pos depth alpha beta ply)
  "Negamax alpha-beta over POS, consulting the transposition table for
cutoffs and for a move to try first, trying the remaining moves in
MVV-LVA order, and extending one ply when the side to move is in
check.

The score is from the side to move's perspective; ALPHA and BETA are the
usual bounds. PLY is the distance from the root and ranks mates: being
mated sooner is worse, so mates are found as early as possible. Depth
zero hands off to the quiescence search."
  (declare (type monsoon:position pos)
           (type fixnum depth alpha beta ply)
           (values fixnum))
  (incf *nodes*)
  (if (zerop depth)
      (quiescence pos alpha beta ply)
      (let ((moves (monsoon:generate-legal-moves pos))
            (in-check (monsoon:king-in-check-p pos
                                               (monsoon:pos-side-to-move pos))))
        (if (null moves)
            (if in-check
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
              (let ((hash-move (if (and found-p (plusp tt-move)
                                         (member tt-move moves))
                                   tt-move
                                   0)))
                (declare (type monsoon:move hash-move))
                (let ((best most-negative-fixnum)
                      (best-move 0)
                      (flag :upper)
                      ;; A node in check extends one ply: its moves keep
                      ;; the remaining depth, so forcing lines reach the
                      ;; quiescence search instead of a raw evaluation.
                      (next-depth (if (and in-check
                                            (< ply +max-extension-ply+))
                                      depth
                                      (1- depth))))
                  (declare (type fixnum best next-depth)
                           (type monsoon:move best-move))
                  (dolist (move (order-moves pos moves hash-move) best)
                    (let ((score (- (negamax (monsoon:do-move pos move)
                                             next-depth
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
                  best)))))))

(defun now-ms ()
  "Milliseconds elapsed on the internal real-time clock."
  (floor (get-internal-real-time)
         (max 1 (floor internal-time-units-per-second 1000))))

(defun nodes-per-second (nodes elapsed-ms)
  "NODES searched per second over ELAPSED-MS, zero before the first
millisecond ticks."
  (declare (type fixnum nodes elapsed-ms)
           (values fixnum))
  (if (plusp elapsed-ms)
      (floor (* nodes 1000) elapsed-ms)
      0))

(defun search-budget (position params)
  "Milliseconds allotted to this move: an explicit movetime, else the
budget monsoon derives from the go clock parameters, else nil when no
clock was given."
  (declare (type monsoon:position position)
           (type monsoon:uci-go-parameters params))
  (or (monsoon:uci-go-param-movetime params)
      (monsoon:uci-movetime-budget position params)))

(defun mate-fully-searched-p (score depth)
  "True when SCORE is a mate for the side to move whose mating line
fits within DEPTH plies, so deeper iterations cannot find a faster
one."
  (declare (type fixnum score depth))
  (and (>= score +tt-mate-threshold+)
       (<= (- +mate-score+ score) depth)))

(defun score-info (score)
  "The score part of the final info plist: mate distance or centipawns."
  (declare (type fixnum score))
  (if (> (abs score) (- +mate-score+ 1000))
      (let ((moves (ceiling (- +mate-score+ (abs score)) 2)))
        (list :score-mate (if (plusp score) moves (- moves))))
      (list :score-cp score)))

(defun search (engine position params)
  "The engine's search function: iterative-deepening alpha-beta over
POSITION.

Deepens from one ply up to the go depth (default 5, or bounded by the
clock when a time control governs instead), ordering root moves with
the previous iteration's best first and the rest by MVV-LVA. Every
completed iteration reports an info line and becomes the fallback
result; a stop request or deadline between root moves keeps the
interrupted iteration's best-so-far, valid because the previous best
was searched first. Honors go movetime and the wtime/btime clock
parameters. Returns the best move, no ponder move, and the final info
plist."
  (declare (type monsoon:uci-engine engine)
           (type monsoon:position position)
           (type monsoon:uci-go-parameters params))
  (let* ((infinite (monsoon:uci-go-param-infinite params))
         (budget (unless infinite (search-budget position params)))
         (deadline (and budget (+ (now-ms) budget)))
         (max-depth (max 1 (or (monsoon:uci-go-param-depth params)
                                (if (or budget infinite)
                                    +max-search-depth+
                                    5))))
         (moves (monsoon:generate-legal-moves position)))
    (if (null moves)
        (values nil nil nil)
        (let ((best-move (first moves))
              (best-score (- +inf-score+))
              (depth-done 0)
              (started (now-ms)))
          (declare (type monsoon:move best-move)
                   (type fixnum best-score depth-done started))
          (setf *nodes* 0)
          (block deepening
            (loop for depth from 1 to max-depth
                  do (let ((alpha (- +inf-score+))
                           (iter-move 0)
                           (iter-score (- +inf-score+)))
                       (declare (type fixnum alpha iter-score)
                                (type monsoon:move iter-move))
                       (dolist (move (order-moves position moves best-move))
                         (let ((score (- (negamax (monsoon:do-move position move)
                                                  (1- depth)
                                                  (- +inf-score+)
                                                  (- alpha)
                                                  1))))
                           (declare (type fixnum score))
                           (when (> score iter-score)
                             (setf iter-score score
                                   iter-move move))
                           (when (> score alpha)
                             (setf alpha score))
                           ;; A stop request or deadline between root
                           ;; moves keeps the interrupted iteration's
                           ;; best-so-far: the previous best was
                           ;; searched first, so it is at least as good
                           ;; as the last completed choice.
                           (when (and (or (monsoon:uci-stop-requested-p engine)
                                          (and deadline (>= (now-ms) deadline)))
                                      (or (plusp iter-move)
                                          (plusp depth-done)))
                             (when (plusp iter-move)
                               (setf best-move iter-move
                                     best-score iter-score
                                     depth-done depth))
                             (return-from deepening))))
                       ;; The iteration completed.
                       (setf best-move iter-move
                             best-score iter-score
                             depth-done depth)
                       (let ((elapsed (- (now-ms) started)))
                         (apply #'monsoon:uci-send-info engine
                                :depth depth
                                :time elapsed
                                :nodes *nodes*
                                :nps (nodes-per-second *nodes* elapsed)
                                (score-info best-score)))
                       (when (or (mate-fully-searched-p best-score depth)
                                 (monsoon:uci-stop-requested-p engine)
                                 (and deadline (>= (now-ms) deadline)))
                         (return-from deepening)))))
          (values best-move
                  nil
                  (append (list :depth depth-done
                                :time (- (now-ms) started)
                                :nps (nodes-per-second
                                      *nodes* (- (now-ms) started)))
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
