(ns state-space.best-first-test
  (:require [clojure.test :refer [deftest is testing]]
            [state-space.core :as ss]
            [state-space.trace :as trace]))

(deftest best-first-inspects-the-whole-local-frontier-before-selecting
  (let [decoded (atom [])
        expanded (atom [])
        visits (ss/best-first
                (fn [state]
                  (swap! expanded conj state)
                  (when (= :root state)
                    [{:state :expensive :weight 9}
                     {:state :cheap :weight 1}]))
                [:root]
                {:decode-edge (fn [transition]
                                (swap! decoded conj (:state transition))
                                transition)})]
    (is (= :root (:state (first visits))))
    (is (empty? @expanded))
    (is (empty? @decoded))
    (is (= :cheap (:state (second visits))))
    (is (= [:root] @expanded))
    (is (= [:expensive :cheap] @decoded))))

(deftest best-first-replaces-improvements-without-changing-fifo-ties
  (let [graph {:root [[:goal 9] [:a 1] [:b 2] [:c 3]]
               :a [[:goal 5]]
               :b [[:goal 1]]
               :c [[:goal 0]]
               :goal [[:root 0]]}
        visits (vec (ss/best-first
                     graph [:root :root]
                     {:decode-edge [:state :weight]
                      :extensions [ss/path]}))]
    (is (= [:root :a :b :c :goal] (mapv :state visits)))
    (is (= [0 1 2 3 3] (mapv :distance visits)))
    (is (= [:root :b :goal] (:path (peek visits))))))

(deftest best-first-agrees-with-reference-relaxation
  (let [random (java.util.Random. 481516)]
    (dotimes [_ 60]
      (let [size 12
            graph (into {}
                        (for [source (range size)]
                          [source
                           (vec (for [destination (range size)
                                      :when (zero? (.nextInt random 4))]
                                  {:state destination
                                   :weight (.nextInt random 10)}))]))
            reference
            (nth (iterate
                  (fn [distances]
                    (reduce-kv
                     (fn [result source distance]
                       (reduce (fn [result {:keys [state weight]}]
                                 (update result state
                                         #(if (nil? %)
                                            (+ distance weight)
                                            (min % (+ distance weight)))))
                               result
                               (graph source)))
                     distances
                     distances))
                  {0 0})
                 (dec size))
            visits (vec (ss/best-first graph [0] {:decode-edge identity}))]
        (is (= reference (into {} (map (juxt :state :distance)) visits)))
        (is (= (count reference) (count visits)))))))

(deftest best-first-orders-visits-by-cumulative-distance
  (let [routes {:home [[:slow 5] [:quick 1]]
                :quick [[:goal 2]]
                :slow [[:goal 1]]
                :goal []}
        decode [:state :weight]]
    (is (= [[:home 0] [:slow 1] [:quick 1] [:goal 2]]
           (mapv (juxt :state :distance)
                 (ss/best-first {:home [:slow :quick]
                                 :slow [:goal]
                                 :quick [:goal]
                                 :goal []}
                                [:home]))))
    (is (= [[:home 0] [:quick 1] [:goal 3] [:slow 5]]
           (mapv (juxt :state :distance)
                 (ss/best-first routes [:home]
                                {:decode-edge decode}))))
    (is (= [0 1 3]
           (mapv :state
                 (ss/best-first {0 [3 1] 1 [] 3 []}
                                [0]
                                {:priority :state}))))
    (is (= [:z :a :b]
           (mapv :state
                 (ss/best-first {:z [:b :a] :a [] :b []}
                                [:z]
                                {:priority :state}))))
    (let [without-distance
          (first (ss/best-first {0 []} [0] {:priority :state}))
          with-distance
          (first (ss/best-first {0 []} [0]
                                {:priority :state
                                 :extensions
                                 [ss/distance]}))]
      (is (not (contains? without-distance :distance)))
      (is (= 0 (:distance with-distance))))))

(deftest best-first-selects-the-lowest-pending-not-globally-increasing-priority
  (let [roads {:a [{:state :b :weight 2} {:state :c :weight 5}]
               :b [{:state :a :weight 2} {:state :c :weight 1}]
               :c [{:state :a :weight 5} {:state :b :weight 1}]}
        joining-edge {:start (fn [_] {:joining-edge 0})
                      :next (fn [_ transition _]
                              {:joining-edge (:weight transition)})}]
    (is (= [[:a 0] [:b 2] [:c 1]]
           (mapv (juxt :state :joining-edge)
                 (ss/best-first roads [:a]
                                {:decode-edge identity
                                 :extensions [joining-edge]
                                 :priority :joining-edge}))))))

(deftest best-first-breaks-equal-priorities-in-enqueue-order
  (is (= [:start :first :second :third]
         (mapv :state
               (ss/best-first {:start [:first :second :third]}
                              [:start])))))

(deftest best-first-is-lazy-over-an-infinite-chain
  (let [expanded (atom [])]
    (is (= [0 1 2 3]
           (mapv :state
                 (take 4
                       (ss/best-first (fn [n]
                                        (swap! expanded conj n)
                                        [(inc n)])
                                      [0])))))
    (is (= [0 1 2] @expanded))))

(deftest best-first-defers-starts-until-consumption-and-queues-them-all
  (let [consumed (atom [])
        initialized (atom [])
        expanded (atom [])
        starts (map (fn [state]
                      (swap! consumed conj state)
                      state)
                    [5 1 3])
        visits (ss/best-first
                (fn [state] (swap! expanded conj state) [])
                starts
                {:extensions [{:start (fn [visit]
                                        (swap! initialized conj (:state visit))
                                        {})}]
                 :priority :state})]
    (is (empty? @consumed))
    (is (empty? @initialized))
    (is (empty? @expanded))
    (is (= {:state 1} (first visits)))
    (is (= [5 1 3] @consumed))
    (is (= [5 1 3] @initialized))
    (is (empty? @expanded))
    (is (= [1 3 5] (mapv :state visits)))
    (is (= [5 1 3] @initialized))
    (is (= [1 3 5] @expanded))))

(deftest best-first-defers-start-callback-errors-until-consumption
  (let [error (ex-info "Start initialization failed" {})
        visits (ss/best-first
                {} [:start]
                {:extensions [{:start (fn [_] (throw error))}]})]
    (is (identical? error
                    (try
                      (first visits)
                      (catch clojure.lang.ExceptionInfo actual
                        actual))))))

(deftest best-first-can-use-a-consistent-heuristic
  (let [roads {:home [[:hill 1] [:river 2]]
               :hill [[:goal 5]]
               :river [[:goal 2]]
               :goal []}
        estimate {:home 3 :hill 4 :river 2 :goal 0}
        route (first
               (filter #(= :goal (:state %))
                       (ss/best-first
                        roads [:home]
                        {:decode-edge [:state :weight]
                         :extensions [ss/path]
                         :heuristic (comp estimate :state)})))]
    (is (= {:state :goal
            :distance 4
            :path [:home :river :goal]}
           route))))

(deftest best-first-can-revisit-a-state-with-a-distinct-distance-key
  (let [routes {:start [[:a 3] [:b 1]]
                :a [[:goal 1]]
                :b [[:a 1]]
                :goal []}
        options {:decode-edge [:state :weight]
                 :heuristic (comp {:start 0 :a 0 :b 2 :goal 0} :state)}
        goal (fn [options]
               (first (filter #(= :goal (:state %))
                              (ss/best-first routes [:start] options))))]
    (testing "settling each state once can return a suboptimal route"
      (is (= 4 (:distance (goal options)))))
    (testing "including distance in the key lets A* reconsider the state"
      (is (= 3 (:distance
                (goal (assoc options
                             :visit-key (juxt :state :distance)))))))
    (testing "so does exploring every simple path"
      (is (= 3 (:distance (goal (assoc options :dedupe :path))))))))

(deftest heuristic-orders-by-distance-plus-estimate
  (let [roads {:a [[:b 1] [:c 1]] :b [[:goal 5]] :c [[:goal 1]]}
        estimate {:a 2 :b 5 :c 1 :goal 0}
        options {:decode-edge [:state :weight]}]
    (is (= [[:a 0] [:b 1] [:c 1] [:goal 2]]
           (map (juxt :state :distance) (ss/best-first roads [:a] options))))
    (is (= [[:a 0] [:c 1] [:goal 2] [:b 1]]
           (map (juxt :state :distance)
                (ss/best-first roads [:a]
                               (assoc options :heuristic (comp estimate :state))))))
    (testing "a zero estimate is Dijkstra's order"
      (is (= (ss/best-first roads [:a] options)
             (ss/best-first roads [:a] (assoc options :heuristic (constantly 0))))))
    (testing "the heuristic receives the whole visit"
      (let [seen (atom [])]
        (dorun (ss/best-first {:a [:b]} [:a]
                              {:extensions [ss/path]
                               :heuristic (fn [visit] (swap! seen conj visit) 0)}))
        (is (= [{:state :a :distance 0 :path [:a]}
                {:state :b :distance 1 :path [:a :b]}]
               @seen))))
    (testing "it is equivalent to spelling out the priority"
      (is (= (ss/best-first roads [:a]
                            (assoc options :heuristic (comp estimate :state)))
             (ss/best-first roads [:a]
                            (assoc options
                                   :extensions [ss/distance]
                                   :priority #(+ (:distance %)
                                                 (estimate (:state %))))))))))

(deftest default-distance-comes-first-and-is-not-duplicated
  (let [seen (atom [])
        watch {:start (fn [visit] (swap! seen conj visit) nil)}]
    (is (= [{:state :a :distance 0 :path [:a]}]
           (ss/best-first {} [:a] {:extensions [watch ss/path ss/distance]})))
    (is (= [{:state :a :distance 0}] @seen))))

(deftest a-priority-must-not-be-nil
  (let [visits (ss/best-first {:a [:b]} [:a] {:priority :distance})
        error (try (first visits)
                   (catch clojure.lang.ExceptionInfo error error))]
    (is (re-find #"priority" (ex-message error)))
    (is (= {:state :a} (:visit (ex-data error)))))
  (is (= [:a :b]
         (map :state (ss/best-first {:a [:b]} [:a] {:priority :distance
                                                    :extensions [ss/distance]})))))

(defn- simple-routes [graph start goal]
  (letfn [(routes [node path cost]
            (if (= node goal)
              [[path cost]]
              (mapcat (fn [[child weight]]
                        (when-not (some #{child} path)
                          (routes child (conj path child) (+ cost weight))))
                      (graph node))))]
    (routes start [start] 0)))

(deftest path-deduplication-ranks-every-simple-route
  (let [roads {:a [[:b 1] [:c 5]] :b [[:d 9] [:c 1]] :c [[:d 1] [:a 1]]}
        options {:decode-edge [:state :weight] :extensions [ss/path]}
        routes (fn [options]
                 (->> (ss/best-first roads [:a] options)
                      (filter #(= :d (:state %)))
                      (map (juxt :path :distance))))]
    (is (= [[[:a :b :c :d] 3]] (routes options)))
    (is (= [[[:a :b :c :d] 3] [[:a :c :d] 6] [[:a :b :d] 10]]
           (routes (assoc options :dedupe :path))))
    (testing "walks may repeat states, so ranking them need not end"
      (is (= [[[:a :b :c :d] 3] [[:a :c :d] 6] [[:a :b :c :a :b :c :d] 6]]
             (take 3 (routes (assoc options :dedupe :none)))))))
  (let [random (java.util.Random. 9001)]
    (dotimes [_ 40]
      (let [graph (into {} (for [from (range 6)]
                             [from (vec (for [to (range 6)
                                              :when (and (not= from to)
                                                         (zero? (.nextInt random 3)))]
                                          [to (.nextInt random 6)]))]))
            expected (simple-routes graph 0 5)
            ranked (->> (ss/best-first graph [0] {:dedupe :path
                                                  :decode-edge [:state :weight]
                                                  :extensions [ss/path]})
                        (filter #(= 5 (:state %)))
                        (map (juxt :path :distance)))]
        (is (= (set expected) (set ranked)) (str "Routes in " graph))
        (is (= (count expected) (count ranked)))
        (is (= (sort (map second expected)) (map second ranked)))))))

(deftest best-first-keeps-only-one-pending-candidate-per-key
  (let [graph {:root (mapv (fn [weight] {:state :goal :weight weight})
                           (range 1000 0 -1))}
        edges (filter #(= :edge (:event %))
                      (trace/best-first graph [:root] {:decode-edge identity}))]
    (is (= [[:root 0] [:goal 1]]
           (map (juxt :state :distance)
                (ss/best-first graph [:root] {:decode-edge identity}))))
    (is (every? :accepted? edges))
    (testing "each better arrival displaces exactly the previous one"
      (is (= (map :visit (butlast edges))
             (map :replaced (rest edges)))))))

(deftest default-order-rejects-weights-it-cannot-order-by
  (doseq [weight [-1 -0.5 nil "3" ##NaN]
          search [ss/best-first trace/best-first]
          options [{} {:heuristic (constantly 0)} {:dedupe :path}]]
    (let [results (search {:a [{:state :b :weight weight}]} [:a]
                          (assoc options :decode-edge identity))
          error (try (dorun results)
                     (catch clojure.lang.ExceptionInfo error error))]
      (is (re-find #"non-negative number" (str (ex-message error)))
          (str "accepted weight " (pr-str weight)))
      (is (= {:option :decode-edge :transition {:state :b :weight weight}}
             (select-keys (ex-data error) [:option :transition])))))
  (testing "the weight is checked when the search reaches it"
    (is (= {:state :a :distance 0}
           (first (ss/best-first {:a [[:b -1]]} [:a]
                                 {:decode-edge [:state :weight]})))))
  (testing "zero and fractional weights are fine"
    (is (= [[:a 0] [:b 0] [:c 0.5]]
           (map (juxt :state :distance)
                (ss/best-first {:a [[:b 0]] :b [[:c 0.5]]} [:a]
                               {:decode-edge [:state :weight]})))))
  (testing "a custom priority may add up whatever it likes"
    (is (= [[:a 0] [:b -1]]
           (map (juxt :state :distance)
                (ss/best-first {:a [[:b -1]]} [:a]
                               {:decode-edge [:state :weight]
                                :extensions [ss/distance]
                                :priority :distance}))))))

(deftest a-heuristic-must-return-a-number
  (doseq [estimate [nil :far "3" ##NaN]]
    (let [error (try (dorun (ss/best-first {:a [:b]} [:a]
                                           {:heuristic (constantly estimate)}))
                     (catch clojure.lang.ExceptionInfo error error))]
      (is (re-find #":heuristic must return a number" (str (ex-message error))))
      (is (= {:option :heuristic :visit {:state :a :distance 0}}
             (select-keys (ex-data error) [:option :visit])))
      (is (contains? (ex-data error) :value))))
  (is (= [:a :b]
         (map :state (ss/best-first {:a [:b]} [:a]
                                    {:heuristic (constantly -1/2)})))))

(deftest unit-weights-give-breadth-first-order-on-every-three-state-graph
  (doseq [mask (range 512)
          policy [:search :path]]
    (let [graph (into {} (for [from (range 3)]
                           [from (vec (for [to (range 3)
                                            :when (bit-test mask (+ (* 3 from) to))]
                                        to))]))
          breadth-first (ss/bfs graph [0 1 2 0] {:dedupe policy
                                                 :extensions [ss/depth ss/path]})
          best-first (ss/best-first graph [0 1 2 0] {:dedupe policy
                                                     :extensions [ss/path]})]
      (is (= (map (juxt :path :depth) breadth-first)
             (map (juxt :path :distance) best-first))
          (str "Graph " graph " with " policy)))))
