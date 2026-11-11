(ns state-space.internal.extensions
  "Route-context extensions. Their public names and documentation live in
  state-space.core.")

(defn accumulate [k init step]
  {:start (fn [visit] {k (init visit)})
   :next (fn [parent transition _visit]
           {k (step (get parent k) transition)})})

(def path
  (accumulate :path
              (fn [{:keys [state]}] [state])
              (fn [path {:keys [state]}] (conj path state))))

(def depth
  (accumulate :depth (constantly 0) (fn [depth _] (inc depth))))

(def trail
  (accumulate :trail
              (fn [{:keys [state]}] [{:state state}])
              conj))

(def distance
  (accumulate :distance
              (constantly 0)
              (fn [distance transition]
                (+ distance (get transition :weight 1)))))
