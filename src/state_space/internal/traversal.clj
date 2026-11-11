(ns state-space.internal.traversal
  "Helpers shared by the traversal engines: successor generation, lazy
  one-at-a-time mapping, and trace events.")

(defn successors-of
  "Raw successors of a visit. A visit that :expand? rejects is a leaf, and so
  is one for which the space returns nil."
  [space {:keys [project expand?]} visit]
  (when (expand? visit)
    (space (project visit))))

(defn map-lazy
  "Like map, but invokes f only for the requested item, also on chunked input."
  [f items]
  (lazy-seq
   (when-let [items (seq items)]
     (cons (f (first items))
           (map-lazy f (rest items))))))

(defn keep-lazy
  "Like keep, but invokes f only up to the requested item."
  [f items]
  (lazy-seq
   (when-let [items (seq items)]
     (let [item (f (first items))]
       (if (nil? item)
         (keep-lazy f (rest items))
         (cons item (keep-lazy f (rest items))))))))

;; Trace events. A decision says whether a candidate visit was accepted for
;; visiting and, if not, why.

(def accepted {:accepted? true})

(def already-visited {:accepted? false :reason :already-visited})

(def on-path {:accepted? false :reason :on-path})

(def not-better {:accepted? false :reason :not-better})

(defn start-event [visit decision]
  (reduce-kv assoc {:event :start :visit visit} decision))

(defn edge-event [from transition visit decision]
  (reduce-kv assoc
             {:event :edge :from from :transition transition :visit visit}
             decision))

(defn enter-event [visit]
  {:event :enter :visit visit})

(defn exit-event [visit]
  {:event :exit :visit visit})
