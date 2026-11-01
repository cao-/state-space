(ns state-space.internal.traversal)

(defn initialize-visit [start-callbacks visit]
  (reduce (fn [visit start]
            (reduce-kv assoc visit (start visit)))
          visit
          start-callbacks))

(defn successors-of
  "Raw successors of a visit; a nil result from the space is a leaf, and so
  is any visit that :expand? rejects."
  [space {:keys [project expand?]} visit]
  (when (expand? visit)
    (space (project visit))))

(defn visit-event [phase visit]
  {:event :visit :phase phase :visit visit})

(defn candidate-event [origin visit decision]
  (merge {:event :candidate
          :origin origin
          :visit visit}
         decision))

(defn edge-candidate-event [from transition visit decision]
  (assoc (candidate-event :edge visit decision)
         :from from
         :transition transition))
