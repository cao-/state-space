(ns state-space.internal.depth-first
  (:require [state-space.internal.traversal :as traversal]))

(defn- remember-visit [fold visit-key known key visit]
  (cond fold (assoc known key visit)
        visit-key (conj known key)
        :else known))

(defn- initial-accumulator [fold visit]
  (when fold ((:init fold) visit)))

(defn- fold-child [fold accumulator child transition]
  (if fold
    ((:step fold)
     accumulator
     (-> child
         (assoc :via transition)
         (assoc :back-edge (not (contains? child :value)))))
    accumulator))

(defn- finish-visit [fold visit accumulator]
  (if fold
    (assoc visit :value
           ((get fold :finish identity) (unreduced accumulator)))
    visit))

(defn- candidate-decision [status]
  (case status
    :on-current-path {:disposition :discarded :reason :on-current-path}
    :already-visited {:disposition :discarded :reason :already-visited}
    {:disposition :scheduled}))

(defn complete
  "Runs DFS return tracking for exit/event output and optional bottom-up
  evaluation. Route visits stay phase-free; only emitted event snapshots
  carry :phase.

  The active visit is held in loop locals; suspended ancestors are stacked in
  frames as [visit key accumulator remaining-successors transition-to-child].
  Unconsumed starting states are kept apart and entered once frames are empty."
  [space starts {:keys [decode-edge prepare-visit visit-key] :as opts}
   refine output fold]
  (let [{:keys [descend]} fold
        events? (= output :events)]
    (letfn [(open [known visit key frames starts]
              (walk known visit key
                    (initial-accumulator fold visit)
                    (lazy-seq (traversal/successors-of space opts visit))
                    frames starts))
            (enter [known visit key frames starts]
              (let [known (remember-visit fold visit-key known key visit)]
                (if events?
                  (cons (traversal/visit-event :enter visit)
                        (lazy-seq (open known visit key frames starts)))
                  (open known visit key frames starts))))
            (next-start [known starts]
              (loop [starts starts]
                (when-let [starts (seq starts)]
                  (let [visit (traversal/initialize-visit
                               (:start-callbacks opts)
                               {:state (first starts)})
                        key (when visit-key (visit-key visit))
                        duplicate? (and visit-key (contains? known key))
                        status (if duplicate? :already-visited :scheduled)]
                    (if events?
                      (cons (traversal/candidate-event
                             :start visit (candidate-decision status))
                            (lazy-seq
                             (if duplicate?
                               (next-start known (rest starts))
                               (enter known visit key () (rest starts)))))
                      (if duplicate?
                        (recur (rest starts))
                        (enter known visit key () (rest starts))))))))
            (resume [known finished frames starts]
              (if-let [[visit key accumulator remaining transition] (peek frames)]
                (walk known visit key
                      (fold-child fold accumulator finished transition)
                      remaining (pop frames) starts)
                (next-start known starts)))
            (walk [known visit key accumulator remaining frames starts]
              (loop [known known, visit visit, key key
                     accumulator accumulator, remaining remaining, frames frames]
                (if-let [remaining (when-not (reduced? accumulator) (seq remaining))]
                  (let [transition (decode-edge (first remaining))
                        candidate (prepare-visit visit transition)
                        candidate (if descend
                                    (reduce-kv assoc candidate
                                               (descend accumulator transition candidate))
                                    candidate)
                        child (if refine (refine visit candidate) candidate)
                        child-key (when (and child visit-key) (visit-key child))
                        duplicate? (and child visit-key (contains? known child-key))
                        status (cond
                                 (nil? child) :on-current-path
                                 duplicate? :already-visited
                                 :else :scheduled)
                        event (when events?
                                (traversal/edge-candidate-event
                                 visit transition candidate
                                 (candidate-decision status)))]
                    (if events?
                      (cons event
                            (lazy-seq
                             (if (= :scheduled status)
                               (enter known child child-key
                                      (conj frames
                                            [visit key accumulator
                                             (rest remaining) transition])
                                      starts)
                               (walk known visit key
                                     (if (= :already-visited status)
                                       (fold-child fold accumulator
                                                   (known child-key) transition)
                                       accumulator)
                                     (rest remaining) frames starts))))
                      (if (= :scheduled status)
                        (let [frames (conj frames
                                           [visit key accumulator
                                            (rest remaining) transition])]
                          (recur (remember-visit fold visit-key known
                                                 child-key child)
                                 child child-key
                                 (initial-accumulator fold child)
                                 (lazy-seq (traversal/successors-of space opts child))
                                 frames))
                        (recur known visit key
                               (if (= :already-visited status)
                                 (fold-child fold accumulator
                                             (known child-key) transition)
                                 accumulator)
                               (rest remaining) frames))))
                  (let [finished (finish-visit fold visit accumulator)
                        known (if fold (assoc known key finished) known)]
                    (cons (if events?
                            (traversal/visit-event :exit finished)
                            finished)
                          (lazy-seq (resume known finished frames starts)))))))]
      (lazy-seq (next-start (if fold {} (when visit-key #{})) starts)))))
