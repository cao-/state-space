(ns state-space.test-runner
  (:require [clojure.test :as test]))

(def ^:private test-namespaces
  '[state-space.options-test
    state-space.search-test
    state-space.postorder-test
    state-space.best-first-test
    state-space.propagate-test
    state-space.trace-test
    state-space.scenario-test
    state-space.documentation-examples-test
    state-space.internal.frontier-test])

(defn -main
  "Runs every test namespace, or only those named as arguments."
  [& names]
  (let [selected (if (seq names) (map symbol names) test-namespaces)]
    (apply require selected)
    (let [result (apply test/run-tests selected)]
      (when (pos? (+ (:fail result) (:error result)))
        (System/exit 1)))))
