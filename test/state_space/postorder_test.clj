(ns state-space.postorder-test
  "Post-order traversal and bottom-up folds."
  (:require [clojure.test :refer [deftest is testing]]
            [state-space.core :as ss]
            [state-space.trace :as trace]))

(deftest postorder-fold-initializes-on-entry-and-steps-once-per-edge
  (let [initialized (atom [])
        edges (atom [])
        visits (ss/postorder
                {:root [:left :right] :left [:shared] :right [:shared]}
                [:root]
                {:fold {:init (fn [{:keys [state]}]
                                (swap! initialized conj state) 1)
                        :step (fn [n child]
                                (swap! edges conj (:state child))
                                (+ n (:value child)))}})]
    (is (= [{:state :shared :value 1}
            {:state :left :value 2}
            {:state :right :value 2}
            {:state :root :value 5}]
           (vec visits)))
    (is (= [:root :left :shared :right] @initialized))
    (is (= [:shared :left :shared :right] @edges))))

(deftest postorder-is-lazy-and-propagates-errors-under-every-policy
  (doseq [policy [:search :path :none]]
    (let [calls (atom [])
          error (ex-info "Successor generation failed" {:state :broken})
          visits (ss/postorder
                  (fn [state]
                    (swap! calls conj [:space state])
                    (case state :root [:leaf :broken] :broken (throw error) []))
                  [:root]
                  {:dedupe policy
                   :decode-edge (fn [state]
                                  (swap! calls conj [:decode state])
                                  {:state state})})]
      (is (empty? @calls))
      (is (= {:state :leaf} (first visits)))
      (is (= [[:space :root] [:decode :leaf] [:space :leaf]] @calls))
      (is (identical? error
                      (try (second visits)
                           (catch clojure.lang.ExceptionInfo actual actual)))))
    (let [decoded (atom [])
          visits (ss/postorder
                  (fn [state] (when (= :root state) (range))) [:root]
                  {:dedupe policy
                   :decode-edge (fn [state]
                                  (swap! decoded conj state)
                                  {:state state})})]
      (is (= [{:state 0} {:state 1}] (vec (take 2 visits))))
      (is (= [0 1] @decoded)))
    (is (empty? (ss/postorder {} [] {:dedupe policy})))))

(deftest postorder-fold-reports-edges-back-to-the-path-without-a-result
  (let [observed (atom [])
        visits (vec (ss/postorder {:root [:root :leaf]}
                                  [:root]
                                  {:fold
                                   {:init (constantly 0)
                                    :step (fn [n child]
                                            (swap! observed conj
                                                   [(:state child) (:on-path? child)
                                                    (contains? child :value)])
                                            (inc n))}}))]
    (is (= [:leaf :root] (mapv :state visits)))
    (is (= [0 2] (mapv :value visits)))
    (is (= [[:root true false] [:leaf false true]] @observed))))

(deftest postorder-does-not-request-successors-when-pruned-immediately
  (let [calls (atom [])
        visits (ss/postorder
                (fn [_] (swap! calls conj :space) (range))
                [:root]
                {:expand? (fn [_] (swap! calls conj :expand) true)
                 :project (fn [visit]
                            (swap! calls conj :project)
                            (:state visit))
                 :fold {:init (fn [_] (reduced :ready))
                        :step (fn [_ _] (throw (Exception. "Unexpected step")))}})]
    (is (= [{:state :root :value :ready}] (vec visits)))
    (is (empty? @calls))))

(deftest postorder-is-stack-safe-on-a-deep-chain
  (let [depth 15000
        visits (ss/postorder (fn [n] (when (< n depth) [(inc n)])) [0])]
    (is (= (range depth -1 -1) (map :state visits)))))

(deftest postorder-consumes-infinite-starts-one-at-a-time
  (let [initialized (atom [])
        visits (ss/postorder
                {} (range)
                {:extensions [{:start (fn [{:keys [state]}]
                                        (swap! initialized conj state)
                                        {})}]})]
    (is (= (range 20) (mapv :state (take 20 visits))))
    (is (= (range 20) @initialized))))

(deftest postorder-consumes-infinite-successors-one-at-a-time
  (let [decoded (atom [])
        expanded (atom [])
        visits (ss/postorder
                (fn [state]
                  (swap! expanded conj state)
                  (when (= :root state) (range)))
                [:root]
                {:decode-edge (fn [state]
                                (swap! decoded conj state)
                                {:state state})})]
    (is (= (range 20) (mapv :state (take 20 visits))))
    (is (= (range 20) @decoded))
    (is (= (into [:root] (range 20)) @expanded))))

(deftest postorder-can-prune-an-infinite-successor-sequence
  (let [decoded (atom [])
        visits (ss/postorder
                (fn [state] (when (= :root state) (range)))
                [:root]
                {:decode-edge (fn [state]
                                (swap! decoded conj state)
                                {:state state})
                 :fold {:init (constantly [])
                        :step (fn [children child]
                                (let [children (conj children (:state child))]
                                  (if (= 3 (count children))
                                    (reduced children)
                                    children)))}})]
    (is (= [{:state 0 :value []}
            {:state 1 :value []}
            {:state 2 :value []}
            {:state :root :value [0 1 2]}]
           (vec visits)))
    (is (= [0 1 2] @decoded))))

(deftest postorder-agrees-with-a-recursive-reference-on-cyclic-graphs
  (let [random (java.util.Random. 271828)]
    (dotimes [_ 60]
      (let [graph (into {}
                        (for [source (range 12)]
                          [source (vec (filter (fn [_] (zero? (.nextInt random 4)))
                                               (range 12)))]))
            known (atom #{})
            expected (atom [])]
        (letfn [(visit [state]
                  (when-not (contains? @known state)
                    (swap! known conj state)
                    (doseq [child (graph state)]
                      (visit child))
                    (swap! expected conj state)))]
          (doseq [start (range 12)]
            (visit start)))
        (is (= @expected
               (mapv :state (ss/postorder graph (range 12)))))))))

(deftest postorder-returns-successors-before-parents
  (is (= [:parse :compile :package]
         (mapv :state
               (ss/postorder {:package [:compile]
                              :compile [:parse]
                              :parse []}
                             [:package])))))

(deftest postorder-is-lazy-between-completed-visits
  (let [expanded (atom [])
        dependencies (fn [task]
                       (swap! expanded conj task)
                       (case task
                         :root [:left :right]
                         []))
        first-visit (first (ss/postorder dependencies [:root]))]
    (is (= :left (:state first-visit)))
    (is (= [:root :left] @expanded))))

(deftest postorder-fold-can-aggregate-a-subtree
  (let [subtree-size
        {:init (constantly 1)
         :step (fn [size child] (+ size (:value child)))}]
    (is (= [[:base 1] [:lib 2] [:config 1] [:app 4]]
           (mapv (juxt :state :value)
                 (ss/postorder {:app [:lib :config]
                                :lib [:base]
                                :base []
                                :config []}
                               [:app]
                               {:fold subtree-size}))))))

(deftest postorder-can-stop-after-a-cached-result
  (let [fold {:init (fn [{:keys [state]}] (when (= state :cached) state))
              :step (fn [selected child]
                      (if-let [source (:value child)]
                        (reduced source)
                        selected))}]
    (is (= [{:state :cached :value :cached}
            {:state :root :value :cached}]
           (vec (ss/postorder {:root [:cached :build]}
                              [:cached :root] {:fold fold}))))))

(deftest postorder-reduced-checks-before-decoding-the-next-successor
  (let [decoded (atom [])
        fold {:init (fn [{:keys [state]}] (= state :cached))
              :step (fn [_ child] (if (:value child) (reduced true) false))}
        visits (ss/postorder {:root [:cached :fallback]
                              :cached []
                              :fallback []}
                             [:root]
                             {:fold fold
                              :decode-edge (fn [state]
                                             (swap! decoded conj state)
                                             {:state state})})]
    (is (= [:cached :root] (mapv :state visits)))
    (is (= [:cached] @decoded))))

(deftest postorder-keeps-accumulators-out-of-route-context
  (let [parents (atom [])
        visits (ss/postorder
                {:root [:left :right]} [:root]
                {:extensions [{:next (fn [parent _ _]
                                       (swap! parents conj parent)
                                       {})}]
                 :fold {:init (constantly 1)
                        :step (fn [size child] (+ size (:value child)))}})]
    (is (= [1 1 3] (mapv :value visits)))
    (is (= [{:state :root} {:state :root}] @parents))))

(deftest postorder-fold-reports-cycle-edges
  (let [edge-report
        {:init (constantly [])
         :step (fn [edges {:keys [state transition on-path?]}]
                 (conj edges [state (:kind transition) on-path?]))}]
    (is (= [[:b [[:a :depends-on true]]]
            [:a [[:b :depends-on false]]]]
           (mapv (juxt :state :value)
                 (ss/postorder {:a [[:b :depends-on]]
                                :b [[:a :depends-on]]}
                               [:a]
                               {:decode-edge (fn [[state kind]]
                                               {:state state :kind kind})
                                :fold edge-report}))))))

(deftest postorder-folds-shared-results-with-parent-local-aggregates
  (let [sum {:init (fn [{:keys [state]}]
                     (get {:ten 10 :shared 1 :other 2} state 0))
             :step (fn [total child] (+ total (:value child)))}]
    (is (= [[:ten 10] [:shared 1] [:warmup 11] [:other 2] [:root 3]]
           (mapv (juxt :state :value)
                 (ss/postorder {:warmup [:ten :shared]
                                :root [:shared :other]}
                               [:warmup :root]
                               {:fold sum}))))))

(deftest postorder-folds-each-edge-with-current-edge-data
  (let [fold {:init (constantly [])
              :step (fn [edges child]
                      (conj edges [(:state child) (:weight (:transition child))
                                   (:on-path? child)]))}]
    (is (= [[:child [[:root 3 true]]]
            [:root [[:child 1 false] [:child 2 false]]]]
           (mapv (juxt :state :value)
                 (ss/postorder {:root [[:child 1] [:child 2]]
                                :child [[:root 3]]}
                               [:root]
                               {:decode-edge [:state :weight]
                                :fold fold}))))))

(deftest postorder-decoded-edge-fields-do-not-leak-into-visits
  (doseq [extensions [nil [] [ss/depth]]]
    (let [visits (vec (ss/postorder
                       {:root [{:state :child :label :edge :weight 3}]}
                       [:root]
                       {:decode-edge identity
                        :extensions extensions
                        :fold {:init (constantly [])
                               :step (fn [edges child]
                                       (conj edges (:transition child)))}}))]
      (is (= [{:state :child :label :edge :weight 3}]
             (:value (last visits))))
      (is (every? #(not-any? (partial contains? %) [:label :weight :transition :on-path?])
                  visits)))))

(deftest postorder-fold-agrees-with-reference-on-every-three-node-directed-graph
  (let [edges (vec (for [from (range 3), to (range 3)] [from to]))]
    (doseq [mask (range 512)]
      (let [graph (reduce (fn [graph [i [from to]]]
                            (if (bit-test mask i)
                              (update graph from conj to)
                              graph))
                          (zipmap (range 3) (repeat []))
                          (map-indexed vector edges))
            entered (atom #{})
            finished (atom {})
            expected (atom [])]
        (letfn [(visit [state]
                  (when-not (contains? @entered state)
                    (swap! entered conj state)
                    (let [value (mapv (fn [child]
                                        (visit child)
                                        [child (not (contains? @finished child))
                                         (get @finished child)])
                                      (graph state))]
                      (swap! finished assoc state value)
                      (swap! expected conj {:state state :value value}))))]
          (doseq [state (range 3)] (visit state)))
        (let [fold {:init (constantly [])
                    :step (fn [children child]
                            (conj children [(:state child) (:on-path? child)
                                            (:value child)]))}
              events (trace/postorder graph (range 3) {:fold fold})]
          (is (= @expected
                 (vec (ss/postorder graph (range 3) {:fold fold})))
              (str "Postorder graph mask " mask))
          (is (= @expected
                 (mapv :visit (filter #(= :exit (:event %)) events))))
          (is (= (+ 9 (reduce + (map count (vals graph))))
                 (count events))))))))

(deftest postorder-finishes-each-key-once-including-early-stops
  (let [finished (atom [])
        visits (ss/postorder
                {:root [:a :b]} [:root :a]
                {:fold {:init (fn [visit] [(:state visit) 0])
                        :step (fn [[state total] child]
                                (reduced [state (+ total (:value child))]))
                        :finish (fn [[state total]]
                                  (swap! finished conj state)
                                  (inc total))}})]
    (is (= [[:a 1] [:root 2]] (mapv (juxt :state :value) visits)))
    (is (= [:a :root] @finished))))

(deftest postorder-fold-can-prune-without-retaining-successors
  (let [decoded (atom [])
        fold {:init (constantly nil)
              :step (fn [_ child] (reduced (:state child)))}
        visits (ss/postorder {:root (range)} [:root]
                             {:decode-edge (fn [state]
                                             (swap! decoded conj state)
                                             {:state state})
                              :fold fold})]
    (is (= [{:state 0 :value nil} {:state :root :value 0}] (vec visits)))
    (is (= [0] @decoded))))

(deftest postorder-fold-handles-wide-fanout-with-a-scalar-accumulator
  (let [handled (atom 0)
        fold {:init (constantly 1)
              :step (fn [size child]
                      (swap! handled inc)
                      (+ size (:value child)))}]
    (is (= 20001
           (:value (last (ss/postorder {::root (range 20000)} [::root]
                                       {:fold fold})))))
    (is (= 20000 @handled))))

(deftest postorder-fold-is-stack-safe-and-lazy
  (let [handled (atom 0)
        fold {:init (constantly 1)
              :step (fn [size child]
                      (swap! handled inc)
                      (+ size (:value child)))}
        visits (ss/postorder #(when (< % 20000) [(inc %)]) [0]
                             {:fold fold})]
    (is (= 20000 (:state (first visits))))
    (is (zero? @handled))
    (is (= 20001 (:value (last visits))))
    (is (= 20000 @handled))))

(deftest postorder-fold-preserves-nil-false-and-structured-values
  (doseq [value [nil false 0 [] {:size 1}]]
    (is (= [value value]
           (mapv :value
                 (ss/postorder {:root [:child]} [:root]
                               {:fold {:init (constantly value)
                                       :step (fn [_ child] (:value child))}}))))))

(deftest postorder-fold-initialization-sees-composed-route-context
  (let [initialized (atom [])
        visits (ss/postorder
                {:root [:child]} [:root]
                {:extensions
                 [ss/depth
                  {:start (fn [visit] {::score (inc (:depth visit))})
                   :next (fn [_ _ visit] {::score (inc (:depth visit))})}]
                 :fold {:init (fn [visit]
                                (swap! initialized conj (:state visit))
                                {::score (::score visit) :nodes 1})
                        :step (fn [value child]
                                (-> value
                                    (update ::score + (::score (:value child)))
                                    (update :nodes + (:nodes (:value child)))))}})]
    (is (empty? @initialized))
    (is (= [[1 {::score 2 :nodes 1}]
            [0 {::score 3 :nodes 2}]]
           (mapv (juxt :depth :value) visits)))
    (is (= [:root :child] @initialized))))

(deftest postorder-fold-completion-handles-reduced-false-and-nil
  (doseq [value [nil false]]
    (let [completed (atom [])
          visits (ss/postorder
                  (fn [_] (throw (Exception. "Unexpected expansion")))
                  [:a :a :b]
                  {:fold {:init (fn [_] (reduced value))
                          :step (fn [_ _] (throw (Exception. "Unexpected step")))
                          :finish (fn [result]
                                    (swap! completed conj result)
                                    result)}})]
      (is (empty? @completed))
      (is (= [{:state :a :value value} {:state :b :value value}]
             (vec visits)))
      (is (= [value value] @completed)))))

(deftest postorder-fold-handles-current-edge-weights-and-unfinished-visits
  (let [sum {:init (constantly 1)
             :step (fn [total child]
                     (if (:on-path? child)
                       total
                       (+ total (* (:weight (:transition child)) (:value child)))))}]
    (is (= [[:b 1] [:a 6]]
           (mapv (juxt :state :value)
                 (ss/postorder {:a [[:b 2] [:b 3]] :b [[:a 9]]}
                               [:a]
                               {:decode-edge [:state :weight]
                                :fold sum}))))))

(deftest postorder-fold-agrees-with-direct-dag-dynamic-programming
  (let [edges (vec (for [from (range 4), to (range (inc from) 4)] [from to]))]
    (doseq [mask (range 64)]
      (let [graph (reduce (fn [graph [i [from to]]]
                            (if (bit-test mask i)
                              (update graph from conj to)
                              graph))
                          (zipmap (range 4) (repeat []))
                          (map-indexed vector edges))
            init (fn [state] (if (empty? (graph state)) 1N 0N))
            expected (reduce (fn [values state]
                               (assoc values state
                                      (reduce +' (init state)
                                              (map values (graph state)))))
                             {} (reverse (range 4)))
            sum {:init (fn [visit] (init (:state visit)))
                 :step (fn [ways child] (+' ways (:value child)))}]
        (is (= expected
               (into {} (map (juxt :state :value))
                     (ss/postorder graph (range 4)
                                   {:fold sum}))))))))

(deftest postorder-decodes-only-the-next-successor-before-yielding
  (let [decoded (atom [])
        first-visit (first (ss/postorder
                            {:root (range 20)}
                            [:root]
                            {:decode-edge (fn [state]
                                            (swap! decoded conj state)
                                            {:state state})}))]
    (is (= 0 (:state first-visit)))
    (is (= [0] @decoded))))

(deftest postorder-fold-composes-with-stable-custom-identity-and-shared-results
  (let [identity-extension {:start (fn [visit] {::id (:state visit)})
                            :next (fn [_ _ visit] {::id (:state visit)})}
        fold {:init (constantly 1)
              :step (fn [size child] (+ size (:value child)))
              :finish #(* 10 %)}
        visits (vec (ss/postorder
                     {:root [:left :right]
                      :left [:shared]
                      :right [:shared]}
                     [:root]
                     {:visit-key ::id
                      :extensions [identity-extension]
                      :fold fold}))]
    (is (= [:shared :left :right :root] (mapv :state visits)))
    (is (= (mapv :state visits) (mapv ::id visits)))
    (is (= [10 110 110 2210] (mapv :value visits)))))

(deftest postorder-context-key-keeps-depth-pruned-results-separate
  (doseq [pruning [:expand? :init]]
    (let [subtree-size
          {:init (fn [visit]
                   (if (and (= pruning :init) (>= (:depth visit) 2))
                     (reduced 1)
                     1))
           :step (fn [size child] (+ size (:value child)))}
          options
          (cond-> {:visit-key (juxt :state :depth)
                   :extensions [ss/depth]
                   :fold subtree-size}
            (= pruning :expand?)
            (assoc :expand? #(< (:depth %) 2)))
          visits (vec (ss/postorder
                       {:root [:detour :shared]
                        :detour [:shared]
                        :shared [:leaf]}
                       [:root]
                       options))]
      (is (= [[2 1] [1 2]]
             (mapv (juxt :depth :value)
                   (filter #(= :shared (:state %)) visits))))
      (is (= [:leaf]
             (mapv :state (filter #(= :leaf (:state %)) visits))))
      (is (= 5 (:value (last visits)))))))

(deftest fold-descent-sees-updated-siblings-before-identity-and-cached-lookups
  (let [calls (atom [])
        options
        {:extensions
         [{:start (fn [_] {:budget 10})
           :next (fn [parent transition _]
                   (swap! calls conj [:next (:budget parent) (:state transition)])
                   {:budget -1})}]
         :visit-key (fn [{:keys [state budget]}]
                      (swap! calls conj [:key state budget])
                      [state budget])
         :fold
         {:init (fn [{:keys [budget]}] budget)
          :descend (fn [budget transition child]
                     (swap! calls conj [:descend budget (:state transition) (:budget child)])
                     {:budget budget})
          :step (fn [budget _] (dec budget))}}
        visits (ss/postorder {:root [:a :b :a :a]} [:root] options)]
    (is (empty? @calls))
    (is (= [[:a 10 10] [:b 9 9] [:a 8 8] [:a 7 7] [:root 10 6]]
           (mapv (juxt :state :budget :value) visits)))
    (is (= [[:descend 10 :a -1] [:descend 9 :b -1]
            [:descend 8 :a -1] [:descend 7 :a -1]]
           (filterv #(= :descend (first %)) @calls))))
  (testing "descent runs on cached edges, without reinitializing the shared child"
    (let [descended (atom [])
          initialized (atom [])
          visits (ss/postorder
                  {:root [:child :child]} [:root]
                  {:fold {:init (fn [{:keys [state]}]
                                  (swap! initialized conj state) 0)
                          :descend (fn [n _ child]
                                     (swap! descended conj [n (:state child)]) {})
                          :step (fn [n _] (inc n))}})]
      (is (= [0 2] (mapv :value visits)))
      (is (= [[0 :child] [1 :child]] @descended))
      (is (= [:root :child] @initialized)))))

(deftest fold-descent-is-lazy-and-suppressed-after-cutoff
  (let [calls (atom [])
        events (trace/postorder
                {:root [:a :unused]} [:root]
                {:fold {:init (constantly 0)
                        :descend (fn [n transition _]
                                   (swap! calls conj [:descend n (:state transition)]) {})
                        :step (fn [_ _] (reduced 1))}})]
    (is (= :start (:event (first events))))
    (is (empty? @calls))
    (is (= :edge (:event (nth events 2))))
    (is (= [[:descend 0 :a]] @calls))
    (is (= [[:root :enter] [:a :enter] [:a :exit] [:root :exit]]
           (mapv (juxt (comp :state :visit) :event)
                 (filter #(#{:enter :exit} (:event %)) events))))
    (is (= [[:descend 0 :a]] @calls)))
  (testing "reduced initialization skips descent entirely"
    (is (= [{:state :root :value false}]
           (vec (ss/postorder {:root [:unused]} [:root]
                              {:fold {:init (constantly (reduced false))
                                      :step (fn [_ _] (throw (Exception. "Unexpected step")))
                                      :descend (fn [_ _ _]
                                                 (throw (Exception. "Unexpected descent")))}}))))))

(deftest fold-descent-can-affect-expansion-and-propagates-errors
  (let [visits (ss/postorder
                (fn [{:keys [state remaining]}]
                  (when (pos? remaining) [(inc state)]))
                [0]
                {:project identity
                 :extensions [{:start (fn [_] {:remaining 3})}]
                 :visit-key (juxt :state :remaining)
                 :fold {:init :remaining
                        :descend (fn [n _ _] {:remaining (dec n)})
                        :step (fn [n _] n)}})]
    (is (= [[3 0] [2 1] [1 2] [0 3]]
           (mapv (juxt :state :value) visits))))
  (let [error (ex-info "Descent failed" {})
        events (trace/postorder {:root [:child]} [:root]
                                {:fold {:init (constantly 0) :step (fn [n _] n)
                                        :descend (fn [_ _ _] (throw error))}})]
    (is (= :start (:event (first events))))
    (is (identical? error
                    (try (nth events 2)
                         (catch clojure.lang.ExceptionInfo actual actual))))))

(defn- alpha-beta-fold [scores]
  {:init (fn [{:keys [state depth alpha beta]}]
           (if (contains? scores state)
             (reduced {:score (scores state)})
             {:max? (even? depth) :alpha alpha :beta beta
              :score (if (even? depth) ##-Inf ##Inf)}))
   :descend (fn [window _ _] (select-keys window [:alpha :beta]))
   :step (fn [{:keys [max?] :as window} {:keys [value]}]
           (let [score ((if max? max min) (:score window) value)
                 window (-> window
                            (assoc :score score)
                            (update (if max? :alpha :beta) (if max? max min) score))]
             (if (>= (:alpha window) (:beta window)) (reduced window) window)))
   :finish :score})

(defn- alpha-beta-options [scores alpha beta]
  {:extensions [ss/depth
                {:start (fn [_] {:alpha alpha :beta beta})}]
   :visit-key (juxt :state :depth :alpha :beta)
   :fold (alpha-beta-fold scores)})

(defn- reference-alpha-beta [graph scores state depth alpha beta]
  (if (contains? scores state)
    (scores state)
    (loop [children (seq (graph state))
           score (if (even? depth) ##-Inf ##Inf)
           alpha alpha, beta beta]
      (if (or (nil? children) (>= alpha beta))
        score
        (let [value (reference-alpha-beta graph scores (first children)
                                          (inc depth) alpha beta)
              score ((if (even? depth) max min) score value)]
          (recur (next children) score
                 (if (even? depth) (max alpha score) alpha)
                 (if (even? depth) beta (min beta score))))))))

(deftest alpha-beta-skips-losing-siblings-and-returns-the-minimax-value
  (let [graph {:root [:a :b :c]
               :a [:a1 :a2 :a3] :b [:b1 :b2 :b3] :c [:c1 :c2 :c3]}
        scores {:a1 3 :a2 12 :a3 8 :b1 2 :b2 4 :b3 6 :c1 14 :c2 5 :c3 2}
        decoded (atom [])
        visits (ss/postorder graph [:root]
                             (assoc (alpha-beta-options scores ##-Inf ##Inf)
                                    :decode-edge (fn [state]
                                                   (swap! decoded conj state)
                                                   {:state state})))
        all (ss/dfs graph [:root])]
    (is (= 3 (:value (last visits))))
    (is (= 11 (count visits)))
    (is (= 13 (count all)))
    (is (= [:a :a1 :a2 :a3 :b :b1 :c :c1 :c2 :c3] @decoded))
    (is (= 7 (count (filter #(contains? scores (:state %)) visits))))
    (is (= 3 (:alpha (first (filter #(= :b (:state %)) visits)))))))

(deftest alpha-beta-agrees-with-reference-on-generated-dags-and-search-windows
  (let [random (java.util.Random. 7221)]
    (dotimes [case-number 150]
      (let [graph (into {} (for [from (range 11)]
                             [from (vec (filter (fn [_] (< (.nextDouble random) 0.4))
                                                (range (inc from) 12)))]))
            scores (into {} (for [state (range 12) :when (empty? (graph state))]
                              [state (- (.nextInt random 21) 10)]))
            exact (reference-alpha-beta graph scores 0 0 ##-Inf ##Inf)]
        (doseq [[alpha beta] [[##-Inf ##Inf] [-3 3] [0 1] [-10 -5] [5 10]]]
          (let [options (alpha-beta-options scores alpha beta)
                result (:value (last (ss/postorder graph [0] options)))
                events (trace/postorder graph [0] options)]
            (is (= (reference-alpha-beta graph scores 0 0 alpha beta) result)
                (str "DAG " case-number ", window " [alpha beta]))
            (is (= result (:value (:visit (last events)))))
            (is (cond (<= exact alpha) (<= result alpha)
                      (>= exact beta) (>= result beta)
                      :else (= exact result)))))))))

(deftest alpha-beta-distinguishes-cached-bounds-under-different-windows
  (let [graph {:root [:a :b] :a [:limit :shared] :b [:shared]
               :shared [:low :high]}
        scores {:limit 5 :low 6 :high 9}
        visits (ss/postorder graph [:root]
                             (alpha-beta-options scores ##-Inf ##Inf))
        shared (filter #(= :shared (:state %)) visits)]
    (is (= 9 (:value (last visits))))
    (is (= [[##-Inf 5 6] [5 ##Inf 9]]
           (mapv (juxt :alpha :beta :value) shared)))
    (testing "a state-only cache would incorrectly reuse the lower bound as exact"
      (is (= 6 (:value
                (last (ss/postorder graph [:root]
                                    (assoc (alpha-beta-options scores ##-Inf ##Inf)
                                           :visit-key :state)))))))))

(deftest fold-descent-remains-stack-safe
  (let [visits (ss/postorder
                (fn [n] (when (< n 20000) [(inc n)])) [0]
                {:extensions [{:start (fn [_] {:n 0})}]
                 :fold {:init :n
                        :descend (fn [n _ _] {:n (inc n)})
                        :step (fn [_ child] (:value child))}})]
    (is (= 20001 (count visits)))
    (is (= 20000 (:value (last visits))))))

(deftest postorder-without-deduplication-visits-every-occurrence
  (let [tree {:root [:branch :branch] :branch [:leaf]}]
    (is (= [:leaf :branch :root]
           (map :state (ss/postorder tree [:root]))))
    (is (= [:leaf :branch :leaf :branch :root]
           (map :state (ss/postorder tree [:root] {:dedupe :none}))))
    (is (= [:leaf :branch :leaf :branch :root]
           (map :state (ss/postorder tree [:root] {:dedupe :path}))))))

(def ^:private subtree-size
  {:init (constantly 1)
   :step (fn [size child] (+ size (:value child)))})

(deftest fold-shares-results-only-when-deduplicating-per-search
  (let [initialized (atom [])
        fold (assoc subtree-size
                    :init (fn [{:keys [state]}] (swap! initialized conj state) 1))
        diamond {:root [:left :right] :left [:shared] :right [:shared]}
        run (fn [policy]
              (reset! initialized [])
              [(mapv (juxt :state :value)
                     (ss/postorder diamond [:root] {:dedupe policy :fold fold}))
               @initialized])]
    (testing "one evaluation per key, reused by every incoming edge"
      (is (= [[[:shared 1] [:left 2] [:right 2] [:root 5]]
              [:root :left :shared :right]]
             (run :search))))
    (testing "one evaluation per occurrence"
      (doseq [policy [:path :none]]
        (is (= [[[:shared 1] [:left 2] [:shared 1] [:right 2] [:root 5]]
                [:root :left :shared :right :shared]]
               (run policy)))))))

(deftest fold-per-path-reports-edges-back-to-the-path
  (let [edges {:init (constantly [])
               :step (fn [seen {:keys [state value on-path?] :as child}]
                       (conj seen [state on-path? (contains? child :value)]))}
        cycle {:a [:b] :b [:a :c] :c [:b]}]
    (is (= [[:c [[:b true false]]]
            [:b [[:a true false] [:c false true]]]
            [:a [[:b false true]]]]
           (mapv (juxt :state :value)
                 (ss/postorder cycle [:a] {:dedupe :path :fold edges})))))
  (testing "the view of an edge back to the path is the candidate, with its route context"
    (let [views (atom [])]
      (dorun (ss/postorder {:a [[:b 1]] :b [[:a 2]]} [:a]
                           {:dedupe :path
                            :decode-edge [:state :weight]
                            :extensions [ss/path]
                            :fold {:init (constantly nil)
                                   :step (fn [_ child] (swap! views conj child) nil)}}))
      (is (= {:state :a :path [:a :b :a]
              :transition {:state :a :weight 2} :on-path? true}
             (first @views)))))
  (testing "the longest simple path from each occurrence"
    (let [longest {:init (constantly 0)
                   :step (fn [best {:keys [value on-path?]}]
                           (if on-path? best (max best (inc value))))}]
      (is (= 3 (:value (last (ss/postorder {:a [:b :c] :b [:c :d] :c [:b :d] :d [:a]}
                                           [:a]
                                           {:dedupe :path :fold longest}))))))))

(deftest fold-without-deduplication-agrees-with-a-recursive-tree-fold
  (let [random (java.util.Random. 4242)]
    (dotimes [_ 40]
      (let [dag (into {} (for [from (range 7)]
                           [from (vec (filter (fn [_] (zero? (.nextInt random 3)))
                                              (range (inc from) 7)))]))
            size (fn size [state] (reduce + 1 (map size (dag state))))]
        (doseq [policy [:path :none]]
          (is (= (size 0)
                 (:value (last (ss/postorder dag [0] {:dedupe policy
                                                      :fold subtree-size}))))))))))

(deftest fold-per-occurrence-is-stack-safe-and-supports-descent
  (let [depth 20000
        visits (ss/postorder (fn [n] (when (< n depth) [(inc n)])) [0]
                             {:dedupe :none
                              :extensions [{:start (fn [_] {:budget 0})}]
                              :fold {:init :budget
                                     :descend (fn [budget _ _] {:budget (inc budget)})
                                     :step (fn [_ child] (:value child))}})]
    (is (= depth (:value (last visits))))
    (is (= (inc depth) (count visits)))))

(deftest fold-reserves-its-view-fields
  (doseq [field [:value :transition :on-path?]
          extension [{:start (fn [_] {field 1})}
                     {:next (fn [_ _ _] {field 1})}]]
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"reserves the visit fields"
         (doall (ss/postorder {:a [:b]} [:a] {:extensions [extension]
                                              :fold subtree-size}))))
    (testing "the fields are free without a fold"
      (is (= 2 (count (ss/postorder {:a [:b]} [:a]
                                    {:extensions [extension]})))))))

(deftest postorder-fold-steps-over-cached-edges-until-it-stops
  (let [decoded (atom [])
        prepared (atom [])
        initialized (atom [])
        visits (ss/postorder
                {:root [:shared :shared :unrequested]} [:shared :root]
                {:decode-edge (fn [state]
                                (swap! decoded conj state)
                                {:state state :label :edge})
                 :extensions [{:next (fn [_ transition _]
                                       (swap! prepared conj transition)
                                       {})}]
                 :fold {:init (fn [{:keys [state]}]
                                (swap! initialized conj state)
                                (if (= state :shared) false []))
                        :step (fn [children child]
                                (let [children (conj children
                                                     [(:state child) (:value child)
                                                      (:on-path? child)])]
                                  (if (= 2 (count children))
                                    (reduced children)
                                    children)))}})]
    (is (= [{:state :shared :value false}
            {:state :root :value [[:shared false false] [:shared false false]]}]
           (vec visits)))
    (is (= [:shared :root] @initialized))
    (is (= [:shared :shared] @decoded))
    (is (= [{:state :shared :label :edge}
            {:state :shared :label :edge}]
           @prepared))))

(deftest fold-checks-candidates-it-does-not-enter
  (testing "a rejected candidate with a reserved field cannot pose as a result"
    (doseq [policy [:search :path]]
      (is (thrown-with-msg?
           clojure.lang.ExceptionInfo #"reserves the visit fields"
           (doall (ss/postorder {:root [:root]} [:root]
                                {:dedupe policy
                                 :extensions [{:next (fn [_ _ _] {:value 99})}]
                                 :fold subtree-size}))))))
  (testing "fields added by :descend are checked as well"
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"reserves the visit fields"
         (doall (ss/postorder {:root [:leaf]} [:root]
                              {:fold (assoc subtree-size
                                            :descend (constantly {:transition :x}))}))))))

(deftest descend-returns-fields-and-leaves-the-state-alone
  (let [run (fn [descend]
              (try (doall (ss/postorder {:root [:actual] :forged [:other]} [:root]
                                        {:fold (assoc subtree-size :descend descend)}))
                   (catch clojure.lang.ExceptionInfo error error)))]
    (doseq [result [nil {} {:budget 1}]]
      (is (= [:actual :root] (map :state (run (constantly result))))))
    (let [error (run (constantly {:state :forged}))]
      (is (re-find #"must not replace :state" (ex-message error)))
      (is (= {:function 'state-space.core/postorder :option :fold}
             (select-keys (ex-data error) [:function :option]))))
    (doseq [result [[:budget 1] :budget 1]]
      (let [error (run (constantly result))]
        (is (re-find #"must return a map" (ex-message error)))
        (is (= :fold (:option (ex-data error))))))))
