(ns state-space.search-test
  "Depth-first and breadth-first search, and the behaviour all searches
  share: laziness, identity, deduplication, extensions, and transitions."
  (:require [clojure.test :refer [deftest is testing]]
            [state-space.core :as ss]))

(defn- with-dedupe
  "The search, with a fixed deduplication policy."
  [search policy]
  (fn
    ([space starts] (search space starts {:dedupe policy}))
    ([space starts options] (search space starts (assoc options :dedupe policy)))))

(def ^:private simple-paths (with-dedupe ss/dfs :path))

(def ^:private searches
  [ss/dfs ss/bfs ss/postorder ss/best-first simple-paths])

(deftest searches-defer-user-callbacks-until-consumption
  (doseq [algorithm searches]
    (let [calls (atom [])
          record (fn [kind value] (swap! calls conj kind) value)
          visits (algorithm
                  (fn [_] (record :space [])) [:root]
                  {:project (fn [visit] (record :project (:state visit)))
                   :expand? (fn [_] (record :expand true))
                   :visit-key (fn [visit] (record :key (:state visit)))
                   :extensions [{:start (fn [_] (record :start {}))}]})]
      (is (empty? @calls))
      (is (= :root (:state (first visits))))
      (is (seq @calls)))))

(deftest preorder-searches-do-not-expand-the-last-requested-visit
  (doseq [algorithm [ss/dfs ss/bfs simple-paths ss/best-first]]
    (let [expanded (atom [])
          visits (algorithm
                  (fn [state]
                    (swap! expanded conj state)
                    [(inc state)])
                  [0])]
      (is (= (range 20) (mapv :state (take 20 visits))))
      (is (= (range 19) @expanded)))))

(deftest searches-without-priorities-consume-infinite-starts-incrementally
  (doseq [algorithm [ss/dfs ss/bfs simple-paths ss/postorder]]
    (let [initialized (atom [])
          visits (algorithm
                  {} (range)
                  {:extensions [{:start (fn [{:keys [state]}]
                                          (swap! initialized conj state)
                                          {})}]})]
      (is (= (range 20) (mapv :state (take 20 visits))))
      (is (= (range 20) @initialized)))))

(deftest depth-first-searches-consume-infinite-successors-incrementally
  (doseq [algorithm [ss/dfs simple-paths]]
    (let [decoded (atom [])
          visits (algorithm
                  (fn [state] (when (= :root state) (iterate inc 0)))
                  [:root]
                  {:decode-edge (fn [state]
                                  (swap! decoded conj state)
                                  {:state state})})]
      (is (= (into [:root] (range 19))
             (mapv :state (take 20 visits))))
      (is (= (range 19) @decoded)))))

(deftest bfs-consumes-an-infinite-level-without-expanding-it
  (let [expanded (atom [])
        visits (ss/bfs
                (fn [state]
                  (swap! expanded conj state)
                  (if (= :root state) (range) [:deeper]))
                [:root])]
    (is (= (into [:root] (range 19))
           (mapv :state (take 20 visits))))
    (is (= [:root] @expanded))))

(deftest bfs-defers-expansion-while-earlier-starts-remain
  (let [expanded (atom [])
        visits (ss/bfs
                (fn [state] (swap! expanded conj state) [:child])
                (range))]
    (is (= (range 20) (mapv :state (take 20 visits))))
    (is (empty? @expanded))))

(deftest searches-accept-nil-options-and-nil-extensions
  (doseq [algorithm searches]
    (let [graph {:a [:b] :b []}
          expected (vec (algorithm graph [:a]))]
      (is (= expected (vec (algorithm graph [:a] nil))))
      (is (= expected (vec (algorithm graph [:a] {:extensions nil})))))))

(deftest extension-callbacks-merge-different-map-representations
  (doseq [context [(array-map :score 3)
                   (hash-map :score 3 nil false false nil)
                   (sorted-map :score 3)
                   (into {} (map (fn [n] [n n]) (range 20)))
                   {}]]
    (let [extension {:start (constantly context)
                     :next (fn [_ _ _] context)}
          options {:extensions [extension]}]
      (is (= [(merge {:state :root} context)
              (merge {:state :leaf} context)]
             (vec (ss/dfs {:root [:leaf]} [:root] options))))
      (is (= [(merge {:state :leaf} context)
              (merge {:state :root} context)]
             (vec (ss/postorder {:root [:leaf]} [:root] options)))))))

(deftest searches-preserve-nil-and-false-state-identities
  (doseq [algorithm searches]
    (is (= #{nil false :root}
           (set (map :state (algorithm {:root [nil false]} [:root])))))))

(deftest state-only-and-attributed-decoding-produce-the-same-visits
  (doseq [algorithm searches
          extensions [nil [] [ss/depth]]]
    (let [map-state {:state :embedded :label :state-data}
          graph {:root [nil false map-state] nil [:leaf] false [:leaf]}
          options (cond-> {:extensions extensions}
                    (= algorithm ss/best-first) (assoc :priority (constantly 0)))
          expected (vec (algorithm graph [:root] options))
          decoded (vec (algorithm graph [:root]
                                  (assoc options :decode-edge
                                         (fn [state]
                                           {:state state :label :edge
                                            :weight 3 :depth 999}))))]
      (is (= expected decoded))
      (is (= #{:root nil false map-state :leaf} (set (map :state expected))))
      (is (every? #(not-any? (partial contains? %) [:label :weight]) decoded)))))

(deftest ordered-extensions-see-only-visit-context-and-the-original-transition
  (doseq [algorithm searches
          attributed? [false true]]
    (let [observed (atom [])
          transition {:state :leaf :label :edge :depth 999}
          visits (vec
                  (algorithm
                   {:root [(if attributed? transition :leaf)]} [:root]
                   (cond-> {:extensions
                            [ss/depth
                             {:next (fn [parent edge candidate]
                                      (swap! observed conj [parent edge candidate])
                                      {:from (:state parent)})}]}
                     attributed? (assoc :decode-edge identity)
                     (= algorithm ss/best-first) (assoc :priority (constantly 0)))))]
      (is (= [[{:state :root :depth 0}
               (if attributed? transition {:state :leaf})
               {:state :leaf :depth 1}]]
             @observed))
      (is (= {:state :leaf :depth 1 :from :root}
             (first (filter #(= :leaf (:state %)) visits)))))))

(deftest traversal-results-can-be-consumed-again-after-a-prefix
  (doseq [algorithm searches]
    (let [expanded (atom [])
          visits (algorithm (fn [state]
                              (swap! expanded conj state)
                              (get {:root [:left :right] :left [:leaf]} state))
                            [:root])
          prefix (vec (take 2 visits))
          complete (vec visits)
          calls @expanded]
      (is (= prefix (subvec complete 0 2)))
      (is (= complete (vec visits)))
      (is (= calls @expanded))
      (is (= 4 (count complete))))))

(deftest dfs-walks-depth-first-and-reports-each-state-once
  (is (= [:a :b :d :c]
         (mapv :state
               (ss/dfs {:a [:b :c]
                        :b [:d]
                        :c [:d]
                        :d []}
                       [:a])))))

(deftest bfs-walks-in-level-order
  (is (= [:a :b :c :d :e]
         (mapv :state
               (ss/bfs {:a [:b :c]
                        :b [:d]
                        :c [:e]
                        :d []
                        :e []}
                       [:a])))))

(deftest bfs-visits-all-starts-before-their-successors
  (is (= [:a :b :a-child :b-child]
         (mapv :state
               (ss/bfs {:a [:a-child]
                        :a-child []
                        :b [:b-child]
                        :b-child []}
                       [:a :b])))))

(deftest bfs-first-arrival-has-minimum-edge-count
  (let [graph {:start [:detour :near]
               :detour [:middle]
               :middle [:goal]
               :near [:goal]
               :goal []}
        visits (ss/bfs graph [:start]
                       {:extensions [ss/path
                                     ss/depth]})
        goal (some #(when (= :goal (:state %)) %)
                   visits)]
    (is (= 2 (:depth goal)))
    (is (= [:start :near :goal] (:path goal)))
    (is (= 1 (count (filter #(= :goal (:state %)) visits))))))

(deftest bfs-extensions-add-depth-and-path
  (is (= [{:state :a :depth 0 :path [:a]}
          {:state :b :depth 1 :path [:a :b]}
          {:state :c :depth 1 :path [:a :c]}]
         (vec (ss/bfs {:a [:b :c] :b [] :c []}
                      [:a]
                      {:extensions [ss/depth
                                    ss/path]})))))

(deftest bfs-is-lazy-after-each-visit
  (let [expanded (atom [])]
    (is (= [:start :goal]
           (mapv :state
                 (take 2
                       (ss/bfs (fn [state]
                                 (swap! expanded conj state)
                                 (case state
                                   :start [:goal :later]
                                   []))
                               [:start])))))
    (is (= [:start] @expanded))))

(deftest simple-paths-enumerates-distinct-routes
  (let [paths {:a [:b :c]
               :b [:c]
               :c [:a]}]
    (is (= [:a :b :c :c]
           (mapv :state (simple-paths paths [:a]))))
    (is (= [[:a] [:a :b] [:a :b :c] [:a :c]]
           (mapv :path
                 (simple-paths paths [:a]
                               {:extensions [ss/path]}))))
    (is (= [0 1 2 3]
           (mapv :state
                 (take 4 (simple-paths (fn [n] [(inc n)]) [0])))))))

(deftest first-filter-stops-at-the-first-match
  (let [expanded (atom [])]
    (is (= :goal
           (:state
            (first
             (filter #(= :goal (:state %))
                     (ss/dfs (fn [state]
                               (swap! expanded conj state)
                               (case state
                                 :start [:goal :later]
                                 []))
                             [:start]))))))
    (is (= [:start] @expanded))))

(deftest accumulate-can-track-remaining-fuel
  (let [fuel-extension
        (ss/accumulate :fuel-left (constantly 10)
                       (fn [fuel transition]
                         (- fuel (:fuel-used transition))))]
    (is (= [[:trailhead 10] [:ridge 7]]
           (mapv (juxt :state :fuel-left)
                 (ss/dfs {:trailhead [[:ridge 3]]
                          :ridge []}
                         [:trailhead]
                         {:decode-edge (fn [[state fuel-used]]
                                         {:state state
                                          :fuel-used fuel-used})
                          :extensions [fuel-extension]}))))))

(deftest maps-and-state-functions-can-describe-spaces
  (testing "a missing map entry is a leaf"
    (is (= [:alone]
           (mapv :state (ss/dfs {} [:alone])))))
  (testing "a function can generate successors"
    (is (= [0 1 2 3]
           (mapv :state
                 (ss/dfs (fn [n] (when (< n 3) [(inc n)]))
                         [0])))))
  (testing "an infinite space can be consumed a finite prefix at a time"
    (is (= [0 1 2 3]
           (mapv :state
                 (take 4 (ss/dfs (fn [n] [(inc n)]) [0])))))))

(deftest map-valued-states-are-not-treated-as-transition-maps
  (let [start {:board :start}
        goal {:board :goal}]
    (is (= [start goal]
           (mapv :state (ss/dfs {start [goal] goal []} [start]))))))

(deftest starts-are-explored-in-order
  (is (= [:a :a-child :b :b-child]
         (mapv :state
               (ss/dfs {:a [:a-child]
                        :a-child []
                        :b [:b-child]
                        :b-child []}
                       [:a :b])))))

(deftest starting-visit-extensions-are-realized-on-demand
  (doseq [algorithm [ss/dfs ss/bfs ss/postorder]]
    (let [initialized (atom [])
          first-visit (first (algorithm {}
                                        (range 20)
                                        {:extensions
                                         [{:start (fn [visit]
                                                    (swap! initialized conj
                                                           (:state visit))
                                                    {})}]}))]
      (is (= 0 (:state first-visit)))
      (is (= [0] @initialized)))))

(deftest visit-key-controls-which-visits-are-distinct
  (let [graph {:start [:left :right]
               :left [:goal]
               :right [:goal]
               :goal []}]
    (testing "the default state key keeps the first arrival"
      (is (= [:start :left :goal :right]
             (mapv :state (ss/dfs graph [:start])))))
    (testing "without deduplication every arrival is a visit"
      (is (= [:start :left :goal :right :goal]
             (mapv :state
                   (ss/dfs graph [:start] {:dedupe :none})))))))

(deftest visit-key-can-distinguish-the-same-state-by-context
  (is (= [[:start 0] [:goal 1] [:middle 1] [:goal 2]]
         (mapv (juxt :state :depth)
               (ss/dfs {:start [:goal :middle]
                        :goal []
                        :middle [:goal]}
                       [:start]
                       {:extensions [ss/depth]
                        :visit-key (juxt :state :depth)})))))

(deftest extensions-carry-route-context
  (is (= [{:state :a :depth 0 :path [:a]}
          {:state :b :depth 1 :path [:a :b]}
          {:state :c :depth 2 :path [:a :b :c]}]
         (vec (ss/dfs {:a [:b] :b [:c] :c []}
                      [:a]
                      {:extensions [ss/depth
                                    ss/path]})))))

(deftest custom-extensions-use-start-and-next-callbacks
  (let [steps-extension
        {:start (fn [_visit] {:steps 0})
         :next (fn [parent _transition _visit]
                 {:steps (inc (:steps parent))})}]
    (is (= [{:state :a :steps 0}
            {:state :b :steps 1}]
           (vec (ss/dfs {:a [:b] :b []}
                        [:a]
                        {:extensions [steps-extension]}))))))

(deftest modified-built-in-extensions-use-their-replaced-callbacks
  (let [depth-extension
        (assoc ss/depth
               :next (fn [parent _transition _visit]
                       {:depth (+ 10 (:depth parent))}))]
    (is (= [{:state :a :depth 0}
            {:state :b :depth 10}]
           (vec (ss/dfs {:a [:b] :b []}
                        [:a]
                        {:extensions [depth-extension]})))))
  (is (= [{:state :a :depth 0}
          {:state :b :depth 1}]
         (vec (ss/dfs {:a [:b] :b []}
                      [:a]
                      {:decode-edge (fn [state] {:state state})
                       :extensions [ss/depth]})))))

(deftest start-callbacks-run-before-duplicate-start-rejection
  (doseq [algorithm [ss/dfs ss/bfs ss/postorder ss/best-first]]
    (let [initialized (atom [])
          visits (vec (algorithm {} [:root :root]
                                 {:extensions
                                  [{:start (fn [visit]
                                             (swap! initialized conj (:state visit))
                                             {})}]}))]
      (is (= [:root] (mapv :state visits)))
      (is (= [:root :root] @initialized)))))

(deftest next-callbacks-run-before-duplicates-are-rejected
  (doseq [algorithm searches]
    (let [prepared (atom [])
          visits (vec (algorithm
                       {:root [:child] :child [:root]} [:root]
                       {:extensions
                        [{:next (fn [parent transition visit]
                                  (swap! prepared conj
                                         [(:state parent)
                                          (:state transition)
                                          (:state visit)])
                                  {})}]}))]
      (is (= #{:root :child} (set (map :state visits))))
      (is (= 2 (count visits)))
      (is (= [[:root :child :child] [:child :root :root]]
             @prepared)))))

(deftest extensions-compose-in-order-and-can-replace-custom-fields
  (let [initial {:start (fn [_] {::value 1})
                 :next (fn [parent _ _]
                         {::value (inc (::value parent))})}
        adjust {:start (fn [visit]
                         {::value (* 10 (::value visit))})
                :next (fn [_ _ visit]
                        {::value (* 10 (::value visit))})}]
    (doseq [algorithm searches]
      (let [visits (algorithm {:a [:b]} [:a]
                              {:extensions [initial adjust]})]
        (is (= {:a 10 :b 110}
               (into {} (map (juxt :state ::value)) visits)))))))

(deftest projection-can-give-a-space-the-whole-visit
  (let [successors (fn [{:keys [state depth]}]
                     (if (< depth 2) [(inc state)] []))]
    (is (= [{:state 10 :depth 0}
            {:state 11 :depth 1}
            {:state 12 :depth 2}]
           (vec (ss/dfs successors
                        [10]
                        {:project identity
                         :extensions [ss/depth]}))))))

(deftest expand-predicate-prunes-successors
  (is (= [{:state 0 :depth 0}
          {:state 1 :depth 1}
          {:state 2 :depth 2}]
         (vec (ss/dfs {0 [1]
                       1 [2]
                       2 [3]
                       3 []}
                      [0]
                      {:extensions [ss/depth]
                       :expand? #(< (:depth %) 2)})))))

(deftest decoder-and-trail-preserve-edge-data
  (let [graph {:start [[:next 7]]
               :next []}]
    (is (= [{:state :start
             :trail [{:state :start}]}
            {:state :next
             :trail [{:state :start} {:state :next :weight 7}]}]
           (vec (ss/dfs graph
                        [:start]
                        {:decode-edge [:state :weight]
                         :extensions [ss/trail]}))))))

(deftest search-is-lazy-after-each-visit
  (let [expanded (atom [])]
    (is (= :goal
           (:state
            (some (fn [visit]
                    (when (= :goal (:state visit)) visit))
                  (ss/dfs (fn [state]
                            (swap! expanded conj state)
                            (case state
                              :start [:goal :later]
                              []))
                          [:start])))))
    (is (= [:start] @expanded))))

(deftest dfs-consumes-chunked-successors-one-at-a-time
  (let [decoded (atom [])
        visits (ss/dfs
                (fn [state]
                  (when (= :root state) (range 100)))
                [:root]
                {:decode-edge (fn [state]
                                (swap! decoded conj state)
                                {:state state})})]
    (is (= {:state :root} (first visits)))
    (is (empty? @decoded))
    (is (= {:state 0} (second visits)))
    (is (= [0] @decoded))
    (is (= {:state 1} (nth visits 2)))
    (is (= [0 1] @decoded))))

(deftest dedupe-chooses-how-often-a-key-may-be-visited
  (let [graph {:a [:b :c] :b [:c] :c [:a]}
        paths (fn [search policy]
                (map :path (search graph [:a] {:dedupe policy
                                               :extensions [ss/path]})))]
    (testing ":search visits each key once"
      (is (= [[:a] [:a :b] [:a :b :c]] (paths ss/dfs :search)))
      (is (= [[:a] [:a :b] [:a :c]] (paths ss/bfs :search)))
      (is (= (paths ss/dfs :search) (paths ss/dfs nil))))
    (testing ":path visits every simple path"
      (is (= [[:a] [:a :b] [:a :b :c] [:a :c]] (paths ss/dfs :path)))
      (is (= [[:a] [:a :b] [:a :c] [:a :b :c]] (paths ss/bfs :path)))
      (is (= [[:a :b :c] [:a :b] [:a :c] [:a]] (paths ss/postorder :path)))
      (is (= [[:a] [:a :b] [:a :c] [:a :b :c]] (paths ss/best-first :path))))
    (testing ":none visits every walk"
      (is (= [[:a] [:a :b] [:a :c] [:a :b :c] [:a :c :a] [:a :b :c :a]]
             (take 6 (paths ss/bfs :none))))
      (is (= [:a :b :c :a :b :c]
             (map :state (take 6 (ss/dfs graph [:a] {:dedupe :none}))))))))

(deftest path-deduplication-uses-the-visit-key-and-restarts-for-each-start
  (testing "a custom key decides what counts as a repeat on a path"
    (is (= [[0] [0 1] [0 1 2]]
           (mapv :path
                 (ss/dfs (fn [n] [(inc n)]) [0]
                         {:dedupe :path
                          :visit-key #(mod (:state %) 3)
                          :extensions [ss/path]})))))
  (testing "each start begins its own paths"
    (is (= [[:a] [:a :b] [:b] [:b :a]]
           (mapv :path
                 (ss/dfs {:a [:b] :b [:a]} [:a :b]
                         {:dedupe :path :extensions [ss/path]})))))
  (testing "path bookkeeping stays out of visits"
    (let [visits (ss/dfs {:a [:b] :b [:a]} [:a] {:dedupe :path})]
      (is (= [{:state :a} {:state :b}] visits))
      (is (every? #(= [:state] (keys %)) visits)))))

(deftest breadth-first-simple-paths-agree-with-depth-first-on-every-three-state-graph
  (doseq [mask (range 512)]
    (let [graph (into {} (for [from (range 3)]
                           [from (vec (for [to (range 3)
                                            :when (bit-test mask (+ (* 3 from) to))]
                                        to))]))
          options {:dedupe :path :extensions [ss/path]}
          depth-first (map :path (ss/dfs graph [0 1] options))
          breadth-first (map :path (ss/bfs graph [0 1] options))]
      (is (= (set depth-first) (set breadth-first)))
      (is (= (count depth-first) (count breadth-first)))
      (is (apply distinct? breadth-first))
      (is (every? #(apply distinct? %) breadth-first))
      (is (= (map count breadth-first) (sort (map count breadth-first)))))))

(deftest tuple-successors-decode-by-field-name
  (let [graph {:home [[:park 3 :walk]] :park []}]
    (is (= [{:state :home :trail [{:state :home}]}
            {:state :park
             :trail [{:state :home} {:state :park :minutes 3 :mode :walk}]}]
           (ss/dfs graph [:home] {:decode-edge [:state :minutes :mode]
                                  :extensions [ss/trail]})))
    (is (= (ss/dfs graph [:home] {:decode-edge [:state :minutes :mode]})
           (ss/dfs graph [:home]
                   {:decode-edge (fn [[state minutes mode]]
                                   {:state state :minutes minutes :mode mode})}))))
  (testing "fields may come in any order and number"
    (is (= [:a :b]
           (map :state (ss/bfs {:a [[1 :b]]} [:a]
                               {:decode-edge [:weight :state]}))))
    (is (= [{:state :a :trail [{:state :a}]}
            {:state :b :trail [{:state :a} {:state :b}]}]
           (ss/bfs {:a [[:b]]} [:a] {:decode-edge [:state]
                                     :extensions [ss/trail]})))
    (is (= {:state :b :w 1 :x 2 :y 3}
           (peek (:trail (last (ss/bfs {:a [[:b 1 2 3]]} [:a]
                                       {:decode-edge [:state :w :x :y]
                                        :extensions [ss/trail]})))))))
  (testing "a successor of another shape is reported when it is reached"
    (doseq [successor [:b [:b] [:b 1 2] {:state :b}]]
      (let [visits (ss/dfs {:a [successor]} [:a] {:decode-edge [:state :weight]})]
        (is (= {:state :a} (first visits)))
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"does not match"
                              (doall visits)))))))

(deftest callback-results-are-checked-when-they-are-used
  (testing "a decoder must return a transition"
    (doseq [result [nil :b [:b] {:weight 1}]]
      (is (thrown-with-msg?
           clojure.lang.ExceptionInfo #":decode-edge must return"
           (doall (ss/dfs {:a [:b]} [:a] {:decode-edge (constantly result)}))))))
  (testing "a transition may hold a nil or false state"
    (is (= [:a nil] (map :state (ss/dfs {:a [:b]} [:a]
                                        {:decode-edge (constantly {:state nil})})))))
  (testing "an extension returns a map of fields, or nil for none"
    (is (= [{:state :a} {:state :b}]
           (ss/dfs {:a [:b]} [:a] {:extensions [{:start (constantly nil)
                                                 :next (constantly nil)}]})))
    (doseq [extension [{:start (constantly [:depth 0])}
                       {:next (constantly :depth)}]]
      (is (thrown-with-msg?
           clojure.lang.ExceptionInfo #"must return a map"
           (doall (ss/dfs {:a [:b]} [:a] {:extensions [extension]}))))))
  (testing "an extension cannot replace the state"
    (doseq [extension [{:start (constantly {:state :other})}
                       {:next (constantly {:state :other})}]
            search searches]
      (let [error (try (doall (search {:a [:b]} [:a] {:extensions [extension]}))
                       (catch clojure.lang.ExceptionInfo error error))]
        (is (re-find #"must not replace :state" (ex-message error)))
        (is (= :extensions (:option (ex-data error))))
        (is (contains? (ex-data error) :visit))))
    (is (= [{:state :a} {:state :b}]
           (ss/dfs {:a [:b]} [:a]
                   {:extensions [{:next (fn [_ _ visit]
                                          (select-keys visit [:state]))}]})))))
