(ns state-space.internal.depth-first
  "Depth-first traversal that tracks the return from each visit. It yields
  visits when they complete (post-order), evaluates bottom-up folds, and
  produces the depth-first trace."
  (:require [state-space.internal.options :as options]
            [state-space.internal.traversal :as traversal]))

(defn- check-reserved
  "A fold tells a completed visit from an active one by its :value, and adds
  :via and :back-edge? to successor views, so visits must not bring their own."
  [caller visit]
  (if (or (contains? visit :value)
          (contains? visit :via)
          (contains? visit :back-edge?))
    (options/fail caller
                  "a fold reserves the visit fields :value, :via, and :back-edge?."
                  {:option :fold :visit visit})
    visit))

(defn- initial-accumulator [fold visit]
  (when fold
    ((:init fold) visit)))

(defn- fold-child
  "Steps a parent's accumulator with the view of one successor: the child
  visit, the transition that led to it, and whether the edge points back to
  a visit that has no value yet. The child is a completed visit, the visit
  already known for its key, or a candidate that would repeat a key on the
  current path."
  [fold accumulator child transition]
  (if fold
    ((:step fold)
     accumulator
     (-> child
         (assoc :via transition)
         (assoc :back-edge? (not (contains? child :value)))))
    accumulator))

(defn- finish-visit [fold visit accumulator]
  (if fold
    (assoc visit :value
           ((get fold :finish identity) (unreduced accumulator)))
    visit))

(defn complete
  "Lazily runs a depth-first traversal to completion of each visit. Yields
  completed visits, or the whole trace when trace? is true. An optional fold
  computes a :value for each completed visit from its successors' values.

  The active visit is held in loop locals. Its suspended ancestors are
  stacked as frames of [visit key accumulator remaining-successors
  transition-to-child], so depth never grows the JVM call stack. Starting
  states are consumed one at a time once the frames are empty.

  known records what global deduplication needs: the set of entered keys or,
  when a fold shares results per key, a map from each key to its visit,
  replaced by the completed visit carrying its :value."
  [space starts
   {:keys [caller decode-edge prepare-visit initialize global-key refine]
    :as opts}
   fold trace?]
  (let [descend (:descend fold)
        shared? (boolean (and fold global-key))]
    (letfn [(remember [known key visit]
              (cond shared? (assoc known key visit)
                    global-key (conj known key)
                    :else known))
            (expansion [visit]
              (lazy-seq (traversal/successors-of space opts visit)))
            (descended [accumulator transition candidate]
              (options/preserve-state
               caller :fold (:state transition)
               (options/merge-fields
                caller :fold candidate
                (descend accumulator transition candidate))))
            (enter [known visit key frames starts]
              (let [known (remember known key visit)
                    open #(walk known visit key
                                (initial-accumulator fold visit)
                                (expansion visit) frames starts)]
                (if trace?
                  (cons (traversal/enter-event visit) (lazy-seq (open)))
                  (open))))
            (next-start [known starts]
              (loop [starts starts]
                (when-let [starts (seq starts)]
                  (let [visit (cond->> (initialize (first starts))
                                fold (check-reserved caller))
                        key (when global-key (global-key visit))
                        duplicate? (and global-key (contains? known key))]
                    (cond
                      trace?
                      (cons (traversal/start-event
                             visit (if duplicate?
                                     traversal/already-visited
                                     traversal/accepted))
                            (lazy-seq
                             (if duplicate?
                               (next-start known (rest starts))
                               (enter known visit key () (rest starts)))))

                      duplicate?
                      (recur (rest starts))

                      :else
                      (enter known visit key () (rest starts)))))))
            (resume [known finished frames starts]
              (if-let [[visit key accumulator remaining transition] (peek frames)]
                (walk known visit key
                      (fold-child fold accumulator finished transition)
                      remaining (pop frames) starts)
                (next-start known starts)))
            (walk [known visit key accumulator remaining frames starts]
              (loop [known known, visit visit, key key
                     accumulator accumulator, remaining remaining, frames frames]
                (if-let [remaining (when-not (reduced? accumulator)
                                     (seq remaining))]
                  (let [transition (decode-edge (first remaining))
                        candidate (prepare-visit visit transition)
                        candidate (if descend
                                    (descended accumulator transition candidate)
                                    candidate)
                        candidate (if fold
                                    (check-reserved caller candidate)
                                    candidate)
                        child (if refine (refine visit candidate) candidate)
                        child-key (when (and child global-key) (global-key child))
                        decision (cond
                                   (nil? child) traversal/on-path
                                   (and global-key (contains? known child-key))
                                   traversal/already-visited
                                   :else traversal/accepted)]
                    (if (identical? decision traversal/accepted)
                      (let [frames (conj frames [visit key accumulator
                                                 (rest remaining) transition])]
                        (if trace?
                          (cons (traversal/edge-event visit transition candidate
                                                      decision)
                                (lazy-seq
                                 (enter known child child-key frames starts)))
                          (recur (remember known child-key child)
                                 child child-key
                                 (initial-accumulator fold child)
                                 (expansion child)
                                 frames)))
                      ;; A rejected candidate is not entered, but a fold still
                      ;; steps over its edge. The view is the visit known for
                      ;; the key or, when the candidate would repeat a key on
                      ;; the current path, the candidate itself.
                      (let [view (if child (get known child-key) candidate)]
                        (if trace?
                          (cons (traversal/edge-event visit transition candidate
                                                      decision)
                                (lazy-seq
                                 (walk known visit key
                                       (fold-child fold accumulator view transition)
                                       (rest remaining) frames starts)))
                          (recur known visit key
                                 (fold-child fold accumulator view transition)
                                 (rest remaining) frames)))))
                  (let [finished (finish-visit fold visit accumulator)
                        known (if shared? (assoc known key finished) known)]
                    (cons (if trace?
                            (traversal/exit-event finished)
                            finished)
                          (lazy-seq (resume known finished frames starts)))))))]
      (lazy-seq
       (next-start (cond shared? {} global-key #{} :else nil) starts)))))
