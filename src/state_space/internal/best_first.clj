(ns state-space.internal.best-first
  "Best-first traversal over a persistent priority queue."
  (:require [state-space.internal.options :as options]
            [state-space.internal.traversal :as traversal]))

;; The frontier is a vector [queue pending order]:
;;   queue    sorted map from [priority order] to a pending visit
;;   pending  map from a visit key to its entry's [priority order], kept only
;;            when each key is visited once per search
;;   order    insertion counter; it makes equal priorities first-in, first-out

(def ^:private empty-frontier [(sorted-map) {} 0])

(defn search
  "Lazily yields visits in priority order, or the trace when trace? is true.
  All starts are offered to the frontier before the first visit is selected,
  and all successors of a selected visit before the next one. settled holds
  the keys already selected when each key is visited once per search."
  [space starts
   {:keys [caller priority decode-edge prepare-visit initialize global-key refine]
    :as opts}
   trace?]
  (letfn [(priority-of [visit]
            (let [p (priority visit)]
              (when (nil? p)
                (options/fail caller
                              (str "a visit has no priority. A custom :priority "
                                   "adds no :distance; list the extensions it "
                                   "reads in :extensions.")
                              {:visit visit}))
              p))
          (offer
            ;; Returns the frontier with the visit queued, or the frontier
            ;; itself when the visit is rejected: its key is settled, or
            ;; pending with a priority at least as good. A better visit
            ;; takes the place of the pending one.
            [[queue pending order :as frontier] settled visit]
            (if (nil? global-key)
              [(assoc queue [(priority-of visit) order] visit) pending (inc order)]
              (let [key (global-key visit)]
                (if (contains? settled key)
                  frontier
                  (let [entry [(priority-of visit) order]
                        previous (get pending key)]
                    (cond
                      (nil? previous)
                      [(assoc queue entry visit) (assoc pending key entry) (inc order)]

                      (neg? (compare (nth entry 0) (nth previous 0)))
                      [(-> queue (dissoc previous) (assoc entry visit))
                       (assoc pending key entry)
                       (inc order)]

                      :else frontier))))))
          (decision
            ;; Describes for the trace what offer did with a visit.
            [[queue pending :as before] after settled visit]
            (if (identical? before after)
              (if (contains? settled (global-key visit))
                traversal/already-visited
                traversal/not-better)
              (if-let [previous (when global-key
                                  (get pending (global-key visit)))]
                (assoc traversal/accepted :replaced (get queue previous))
                traversal/accepted)))
          (offer-starts []
            (reduce (fn [frontier state]
                      (offer frontier #{} (initialize state)))
                    empty-frontier
                    starts))
          (offer-successors [frontier settled visit]
            (reduce (fn [frontier successor]
                      (let [candidate (prepare-visit visit (decode-edge successor))
                            child (if refine (refine visit candidate) candidate)]
                        (if child
                          (offer frontier settled child)
                          frontier)))
                    frontier
                    (traversal/successors-of space opts visit)))
          (trace-starts [frontier starts]
            (lazy-seq
             (if-let [starts (seq starts)]
               (let [visit (initialize (first starts))
                     after (offer frontier #{} visit)]
                 (cons (traversal/start-event
                        visit (decision frontier after #{} visit))
                       (trace-starts after (rest starts))))
               (select frontier #{}))))
          (trace-successors [frontier settled visit successors]
            (lazy-seq
             (if-let [successors (seq successors)]
               (let [transition (decode-edge (first successors))
                     candidate (prepare-visit visit transition)
                     child (if refine (refine visit candidate) candidate)
                     after (if child (offer frontier settled child) frontier)]
                 (cons (traversal/edge-event
                        visit transition candidate
                        (if child
                          (decision frontier after settled child)
                          traversal/on-path))
                       (trace-successors after settled visit (rest successors))))
               (select frontier settled))))
          (select [[queue pending order] settled]
            (lazy-seq
             (when-let [[entry visit] (first queue)]
               (let [key (when global-key (global-key visit))
                     frontier [(dissoc queue entry)
                               (if global-key (dissoc pending key) pending)
                               order]
                     settled (if global-key (conj settled key) settled)]
                 (if trace?
                   (cons (traversal/enter-event visit)
                         (trace-successors
                          frontier settled visit
                          (lazy-seq (traversal/successors-of space opts visit))))
                   (cons visit
                         (lazy-seq
                          (select (offer-successors frontier settled visit)
                                  settled))))))))]
    (if trace?
      (trace-starts empty-frontier starts)
      (lazy-seq (select (offer-starts) #{})))))
