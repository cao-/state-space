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

(defn- with-distance
  "Puts the distance extension first, so later extensions can read :distance."
  [options]
  (update options :extensions
          (fn [extensions]
            (into [extensions/distance]
                  (remove #{extensions/distance})
                  extensions))))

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
                                         (with-distance options)))]
      (best-first/search
       space starts
       (assoc opts :priority
              (cond priority priority
                    heuristic (fn [visit]
                                (+ (:distance visit) (heuristic visit)))
                    :else :distance))
       trace?))))

(defn propagate [caller space initial-values options]
  (let [{:keys [join] :as options}
        (options/validate caller options/propagate-keys options)]
    (when (nil? join)
      (options/fail caller ":join is required." {:option :join}))
    (when-not (or (nil? initial-values) (map? initial-values))
      (options/fail caller
                    "initial values must be a map from states to their values."
                    {:argument :initial-values :value initial-values}))
    (propagation/propagate space (or initial-values {})
                           (options/prepare caller options))))
