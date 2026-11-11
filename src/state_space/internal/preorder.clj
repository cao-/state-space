(ns state-space.internal.preorder
  "Depth-first and breadth-first traversal that yields each visit before its
  successors. Pending work is kept as lazy chunks of candidates, one chunk
  per expanded visit; a stack of chunks gives depth-first order and a queue
  gives breadth-first order."
  (:require [state-space.internal.frontier :as frontier]
            [state-space.internal.traversal :as traversal]))

(defn- explore
  "Yields each pending visit whose key is new, then explores on with its
  candidates pushed as one lazy chunk. Nothing is requested from the space
  until that chunk's first item is."
  [space {:keys [decode-edge prepare-visit global-key refine] :as opts}
   seen pending pop-item push-chunk]
  (lazy-seq
   (loop [pending pending]
     (when-let [[visit pending] (pop-item pending)]
       (let [key (when global-key (global-key visit))]
         (if (and global-key (contains? seen key))
           (recur pending)
           (let [candidates
                 (lazy-seq
                  (traversal/keep-lazy
                   (fn [successor]
                     (let [candidate (prepare-visit visit (decode-edge successor))]
                       (if refine (refine visit candidate) candidate)))
                   (traversal/successors-of space opts visit)))]
             (cons visit
                   (explore space opts
                            (when global-key (conj seen key))
                            (push-chunk pending candidates)
                            pop-item push-chunk)))))))))

(defn- starting-visits [{:keys [initialize]} starts]
  (traversal/map-lazy initialize starts))

(defn dfs [space starts {:keys [global-key] :as opts}]
  (explore space opts
           (when global-key #{})
           (frontier/stack-push (frontier/stack) (starting-visits opts starts))
           frontier/stack-pop frontier/stack-push))

(defn bfs [space starts {:keys [global-key] :as opts}]
  (explore space opts
           (when global-key #{})
           (frontier/queue-push (frontier/queue) (starting-visits opts starts))
           frontier/queue-pop frontier/queue-push))

;; The breadth-first trace queues each candidate with the edge that produced
;; it, as [parent transition candidate]; starts have no parent or transition.

(defn- traced-candidates
  [space {:keys [decode-edge prepare-visit] :as opts} visit]
  (lazy-seq
   (traversal/map-lazy
    (fn [successor]
      (let [transition (decode-edge successor)]
        [visit transition (prepare-visit visit transition)]))
    (traversal/successors-of space opts visit))))

(defn bfs-trace
  [space starts {:keys [initialize global-key refine] :as opts}]
  (letfn [(step [seen pending]
            (lazy-seq
             (when-let [[[parent transition candidate] pending]
                        (frontier/queue-pop pending)]
               (let [visit (if (and refine parent)
                             (refine parent candidate)
                             candidate)
                     key (when (and visit global-key) (global-key visit))
                     decision (cond
                                (nil? visit) traversal/on-path
                                (and global-key (contains? seen key))
                                traversal/already-visited
                                :else traversal/accepted)]
                 (cons (if parent
                         (traversal/edge-event parent transition candidate decision)
                         (traversal/start-event candidate decision))
                       (if (identical? decision traversal/accepted)
                         (lazy-seq
                          (cons (traversal/enter-event visit)
                                (step (when global-key (conj seen key))
                                      (frontier/queue-push
                                       pending
                                       (traced-candidates space opts visit)))))
                         (step seen pending)))))))]
    (step (when global-key #{})
          (frontier/queue-push
           (frontier/queue)
           (traversal/map-lazy (fn [state] [nil nil (initialize state)])
                               starts)))))
