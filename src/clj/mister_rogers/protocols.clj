(ns mister-rogers.protocols
  "Opt-in protocols for custom high-performance moves, evaluations, and neighborhoods.")

(defprotocol IMove
  "A move that knows how to apply itself to a solution."
  (apply-move [move solution] "Returns the new solution obtained by applying move to solution."))

(defprotocol IMoveType
  "Optional move-type tag for dispatching in :score-delta or :tabu."
  (move-type [move] "Returns a keyword identifying the move type, or nil."))

(defprotocol IUnwrapMove
  "Internal protocol allowing wrapper moves (such as BoundMove) to expose
   the user's original move value to :score-delta and :tabu."
  (unwrap-move [move] "Returns the underlying user move value."))

(defprotocol IValued
  "Extracts the numeric objective score from a number, evaluation map, or custom record."
  (eval-value [evaluation] "Returns a Number representing the objective score."))

(defprotocol INeighborhood
  "Defines how to generate neighboring moves from a solution."
  (random-move [neighborhood solution] "Returns a single random move, or nil if none exist.")
  (all-moves [neighborhood solution] "Returns a seq/collection of all moves from solution.")
  (num-moves [neighborhood solution] "Returns the exact number of moves from solution, or nil if unknown."))

(extend-protocol IMoveType
  Object
  (move-type [this]
    (:mister-rogers.neighborhood/move-type (meta this)))
  nil
  (move-type [_] nil))

(extend-protocol IUnwrapMove
  Object
  (unwrap-move [this] this)
  nil
  (unwrap-move [_] nil))

(extend-protocol IValued
  Number
  (eval-value [this] this)
  clojure.lang.IPersistentMap
  (eval-value [this]
    (let [v (:value this)]
      (when-not (number? v)
        (throw (ex-info "Evaluation map must contain a numeric :value key"
                        {:evaluation this})))
      v)))
