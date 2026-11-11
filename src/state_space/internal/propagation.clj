(ns state-space.internal.propagation
  "Worklist propagation of joined values through a state space."
  (:require [state-space.internal.traversal :as traversal]))

(defn- contribute
  "Joins one transition's contribution into its destination. Returns the
  progress [values queue pending changes], unchanged when the destination's
  value stays the same. A destination reached for the first time takes the
  contribution as its value."
  [join value [values queue pending changes :as progress] transition]
  (let [state (:state transition)
        contribution (if (contains? transition :value)
                       (:value transition)
                       value)
        known? (contains? values state)
        joined (if known?
                 (join (get values state) contribution)
                 contribution)]
    (if (and known? (= joined (get values state)))
      progress
      [(assoc values state joined)
       (if (contains? pending state) queue (conj queue state))
       (conj pending state)
       (conj changes {:state state :value joined})])))

(defn propagate
  "Lazily yields one progress record per processed state, after a first
  record holding the initial values. queue is the FIFO worklist; pending is
  the set of states in it, so a waiting state is queued only once."
  [space initial-values join {:keys [decode-edge] :as opts}]
  (letfn [(process [values queue pending]
            (lazy-seq
             (when (seq queue)
               (let [state (peek queue)
                     visit {:state state :value (get values state)}
                     [values queue pending changes]
                     (reduce (fn [progress successor]
                               (contribute join (:value visit) progress
                                           (decode-edge successor)))
                             [values (pop queue) (disj pending state) []]
                             (traversal/successors-of space opts visit))]
                 (cons {:values values :processed state :changes changes}
                       (process values queue pending))))))]
    (cons {:values initial-values :changes []}
          (lazy-seq
           (let [queue (into clojure.lang.PersistentQueue/EMPTY
                             (keys initial-values))]
             (process initial-values queue (set queue)))))))
