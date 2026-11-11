(ns state-space.internal.search
  "Connects the public operations to the traversal engines. Each function
  takes the calling function's name for error messages and whether to
  return the trace instead of the operation's ordinary results."
  (:require [state-space.internal.best-first :as best-first]
            [state-space.internal.depth-first :as depth-first]
            [state-space.internal.extensions :as extensions]
            [state-space.internal.options :as options]
            [state-space.internal.preorder :as preorder]
            [state-space.internal.propagation :as propagation]))

(defn- configure [caller allowed starts options]
  (let [options (options/validate caller allowed options)]
    (options/check-starts caller starts)
    options))

(defn dfs [caller space starts options trace?]
  (let [opts (options/prepare
              caller (configure caller options/search-keys starts options))]
    (if trace?
      (depth-first/complete space starts opts nil true)
      (preorder/dfs space starts opts))))

(defn bfs [caller space starts options trace?]
  (let [opts (options/prepare
              caller (configure caller options/search-keys starts options))]
    (if trace?
      (preorder/bfs-trace space starts opts)
      (preorder/bfs space starts opts))))

(defn postorder [caller space starts options trace?]
  (let [opts (options/prepare
              caller (configure caller options/postorder-keys starts options))]
    (depth-first/complete space starts opts (:fold opts) trace?)))

(defn- checked-distance
  "The distance extension for the default order of best-first. That order
  returns least-cost routes only when no transition has a negative weight, so
  a weight that is negative, or not a number, is rejected when it is met."
  [caller]
  (extensions/accumulate
   :distance
   (constantly 0)
   (fn [distance transition]
     (let [weight (get transition :weight 1)]
       (if (and (number? weight) (>= weight 0))
         (+ distance weight)
         (options/fail caller
                       (str "the :weight of a transition must be a non-negative "
                            "number for the default order. Use a postorder fold "
                            "or propagate for negative weights, or a custom "
                            ":priority.")
                       {:option :decode-edge :transition transition}))))))

(defn- with-distance
  "Puts the distance extension first, so later extensions can read :distance."
  [caller options]
  (update options :extensions
          (fn [extensions]
            (into [(checked-distance caller)]
                  (remove #{extensions/distance})
                  extensions))))

(defn- estimated-cost
  "The A* priority: the distance travelled plus the estimate of what remains."
  [caller heuristic]
  (fn [visit]
    (let [estimate (heuristic visit)]
      (if (and (number? estimate) (== estimate estimate))
        (+ (:distance visit) estimate)
        (options/fail caller ":heuristic must return a number."
                      {:option :heuristic :visit visit :value estimate})))))

(defn best-first [caller space starts options trace?]
  (let [{:keys [priority heuristic] :as options}
        (configure caller options/best-first-keys starts options)]
    (when (and priority heuristic)
      (options/fail caller
                    (str ":priority and :heuristic cannot be combined; "
                         "a custom :priority replaces the default ordering.")
                    {:option :heuristic}))
    (let [opts (options/prepare caller (if priority
                                         options
                                         (with-distance caller options)))]
      (best-first/search
       space starts
       (assoc opts :priority
              (cond priority priority
                    heuristic (estimated-cost caller heuristic)
                    :else :distance))
       trace?))))

(defn propagate [caller space initial-values join options]
  (let [options (options/validate caller options/propagate-keys options)]
    (when-not (or (nil? initial-values) (map? initial-values))
      (options/fail caller
                    "initial values must be a map from states to their values."
                    {:argument :initial-values :value initial-values}))
    (when-not (or (fn? join) (var? join) (instance? clojure.lang.MultiFn join))
      (options/fail caller
                    (str "join must be a function of the current value and "
                         "a contribution.")
                    {:argument :join :value join}))
    (propagation/propagate space (or initial-values {}) join
                           (options/prepare caller options))))
