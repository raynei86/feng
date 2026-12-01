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
(defconstant +killer-bonus-1+ 500
  "Ordering bonus of the primary killer move, below the cheapest
capture so captures always rank first.")

(defconstant +killer-bonus-2+ 400
  "Ordering bonus of the secondary killer move.")

(defconstant +history-bonus-max+ 300
  "History bonuses clamp here, keeping every quiet below the killer
band.")

(defconstant +aspiration-delta+ 50
  "Half-width in centipawns of the root aspiration window opened
around the previous iteration's score.")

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

(defparameter *killers*
  (make-array 512 :element-type 'fixnum :initial-element 0)
  "Two quiet-refutation slots per ply, indexed (+ (* ply 2) slot): the
killer moves that caused beta cutoffs. Searches stay under ply 128,
so 256 rows suffice; entries hold packed moves, zero when unset.")

(defparameter *history*
  (make-array 8192 :element-type 'fixnum :initial-element 0)
  "Quiet-move history counts indexed by side, from square, and to
square, bumped by depth squared on quiet beta cutoffs.")

(defun clear-quiet-heuristics ()
  "Empty the killer and history tables; each new search starts from a
clean slate."
  (fill *killers* 0)
  (fill *history* 0))

(declaim (inline history-index))

(defun history-index (side from to)
  "The *history* slot for a move from FROM to TO by SIDE."
  (declare (type fixnum side from to) (values fixnum))
  (+ (* side 4096) (* from 64) to))

(defun quiet-bonus (move side ply)
  "Ordering bonus for the quiet MOVE at PLY: the two killer moves for
that ply lead the quiets, then the rest follow their history counts,
clamped below the killer band."
  (declare (type monsoon:move move)
           (type fixnum side ply)
           (values fixnum))
  (let ((row (* 2 ply)))
    (declare (type fixnum row))
    (cond ((eql move (aref *killers* row)) +killer-bonus-1+)
          ((eql move (aref *killers* (+ row 1))) +killer-bonus-2+)
          (t (monsoon:with-move (from to promotion flags) move
               (declare (ignore promotion flags))
               (min (aref *history* (history-index side from to))
                    +history-bonus-max+))))))

(defun record-quiet-cutoff (pos move ply depth)
  "Store the quiet beta-cutoff MOVE in the killer slots for PLY,
shifting the older slot down, and bump its history count by DEPTH
squared."
  (declare (type monsoon:position pos)
           (type monsoon:move move)
           (type fixnum ply depth))
  (let ((row (* 2 ply)))
    (declare (type fixnum row))
    (unless (eql move (aref *killers* row))
      (setf (aref *killers* (+ row 1)) (aref *killers* row)
            (aref *killers* row) move))
    (monsoon:with-move (from to promotion flags) move
      (declare (ignore promotion flags))
      (incf (aref *history*
                  (history-index (if (eq (monsoon:pos-side-to-move pos)
                                         :white)
                                     0
                                     1)
                                  from
                                  to))
              (* depth depth)))))
(defun order-moves (pos moves &optional (tt-move 0) (ply 0))
  "MOVES ordered best-first for the search: the transposition move when
it is among them, then captures and promotions by MVV-LVA, then quiet
moves by killer and history bonuses for PLY. The sort is stable, so
equally scored moves keep their generation order and node counts stay
deterministic."
  (declare (type monsoon:position pos)
           (type list moves)
           (type monsoon:move tt-move)
           (type fixnum ply)
           (values list))
  (let ((side (if (eq (monsoon:pos-side-to-move pos) :white) 0 1)))
    (declare (type fixnum side))
    (mapcar #'cdr
            (stable-sort (mapcar (lambda (move)
                                   (let ((score (move-order-score pos move)))
                                     (declare (type fixnum score))
                                     (cons (cond ((eql move tt-move)
                                                  most-positive-fixnum)
                                                 ((zerop score)
                                                  (quiet-bonus move side ply))
                                                 (t score))
                                           move)))
                                 moves)
                         #'> :key #'car))))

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
                      (dolist (move (order-moves pos moves 0 ply) best)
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
cutoffs and a move to try first, extending one ply when the side to
move is in check, ordering moves by MVV-LVA with killer and history
bonuses for quiets, and scouting every move after the first with a
null window (principal variation search).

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
                      (first-p t)
                      ;; A node in check extends one ply: its moves keep
                      ;; the remaining depth, so forcing lines reach the
                      ;; quiescence search instead of a raw evaluation.
                      (next-depth (if (and in-check
                                            (< ply +max-extension-ply+))
                                      depth
                                      (1- depth))))
                  (declare (type fixnum best next-depth)
                           (type monsoon:move best-move)
                           (type boolean first-p))
                  (dolist (move (order-moves pos moves hash-move ply) best)
                    (let ((score
                           (if first-p
                               (- (negamax (monsoon:do-move pos move)
                                           next-depth
                                           (- beta)
                                           (- alpha)
                                           (1+ ply)))
                               ;; Scout later moves with a null window and
                               ;; re-search in full only on a fail high.
                               (let ((scout
                                      (- (negamax (monsoon:do-move pos move)
                                                  next-depth
                                                  (- (+ alpha 1))
                                                  (- alpha)
                                                  (1+ ply)))))
                                 (declare (type fixnum scout))
                                 (if (and (> scout alpha)
                                          (< (+ alpha 1) beta))
                                     (- (negamax (monsoon:do-move pos move)
                                                 next-depth
                                                 (- beta)
                                                 (- alpha)
                                                 (1+ ply)))
                                     scout)))))
                      (declare (type fixnum score))
                      (setf first-p nil)
                      (when (> score best)
                        (setf best score
                              best-move move))
                      (when (>= score beta)
                        (setf flag :lower)
                        ;; A quiet refutation feeds the killer and
                        ;; history tables for later nodes.
                        (unless (capture-victim pos move)
                          (record-quiet-cutoff pos move ply depth))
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
POSITION, opening an aspiration window from depth four whose failures
re-search at full width.

Deepens from one ply up to the go depth (default 5, or bounded by the
clock when a time control governs instead), ordering root moves with
the previous iteration's best first and the rest by MVV-LVA. Every
accepted iteration reports an info line and becomes the fallback
result; a stop request or deadline between root moves keeps the last
completed result, or the interrupted full-width partial when one
exists, valid because the previous best is searched first. Honors go
movetime and the wtime/btime clock parameters. Returns the best move,
no ponder move, and the final info plist."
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
          (clear-quiet-heuristics)
          (block deepening
            (loop for depth from 1 to max-depth
                  do (flet ((iterate (window-p alpha beta)
                              "One root pass at DEPTH over [ALPHA, BETA]:
the pass's best move and score with completion true when it finished,
or (0 0 nil) when a stop request or deadline interrupted it. A
full-width partial already became the fallback result; a windowed
partial is only a bound."
                              (declare (type boolean window-p)
                                       (type fixnum alpha beta)
                                       (values monsoon:move fixnum boolean))
                                (block iterate
                              (let ((iter-move 0)
                                    (iter-score (- +inf-score+)))
                                (declare (type monsoon:move iter-move)
                                         (type fixnum iter-score))
                                (dolist (move (order-moves position moves
                                                            best-move 0))
                                  (let ((score
                                         (- (negamax
                                             (monsoon:do-move position move)
                                             (1- depth)
                                             (- beta)
                                             (- alpha)
                                             1))))
                                    (declare (type fixnum score))
                                    (when (> score iter-score)
                                      (setf iter-score score
                                            iter-move move))
                                    (when (> score alpha)
                                      (setf alpha score))
                                    ;; A stop request or deadline between
                                    ;; root moves: a full-width partial is
                                    ;; a valid fallback because the
                                    ;; previous best was searched first.
                                    (when (and (or (monsoon:uci-stop-requested-p
                                                   engine)
                                                   (and deadline
                                                        (>= (now-ms) deadline)))
                                               (or (plusp iter-move)
                                                   (plusp depth-done)))
                                      (when (and (not window-p)
                                                 (plusp iter-move))
                                        (setf best-move iter-move
                                              best-score iter-score
                                              depth-done depth))
                                      (return-from iterate
                                        (values 0 0 nil)))
                                    (when (>= score beta)
                                      (return-from iterate
                                        (values iter-move iter-score t))))
                                  )
                                  (values iter-move iter-score t)))))
                    (let* ((window-p (and (>= depth 4)
                                          (= depth-done (1- depth))
                                          (< (abs best-score)
                                             +tt-mate-threshold+)))
                           (alpha0 (if window-p
                                       (- best-score +aspiration-delta+)
                                       (- +inf-score+)))
                           (beta0 (if window-p
                                      (+ best-score +aspiration-delta+)
                                      +inf-score+)))
                      (multiple-value-bind (iter-move iter-score completed-p)
                          (iterate window-p alpha0 beta0)
                        (if (and completed-p window-p
                                 (or (<= iter-score alpha0)
                                     (>= iter-score beta0)))
                            ;; The aspiration window failed: the score
                            ;; is only a bound, so search again at full
                            ;; width before accepting anything.
                            (multiple-value-bind (r-move r-score done-p)
                                (iterate nil (- +inf-score+) +inf-score+)
                              (unless done-p
                                (return-from deepening))
                              (setf best-move r-move
                                    best-score r-score
                                    depth-done depth))
                            (progn
                              (unless completed-p
                                (return-from deepening))
                              (setf best-move iter-move
                                    best-score iter-score
                                    depth-done depth))))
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
                          (return-from deepening))))))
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
