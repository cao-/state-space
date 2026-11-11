(ns state-space.trace-test
  "Event streams of the searches."
  (:require [clojure.test :refer [deftest is testing]]
            [state-space.core :as ss]
            [state-space.trace :as trace]))

(defn- lifecycle
  "The :enter and :exit events of a trace."
  [events]
  (filter #(#{:enter :exit} (:event %)) events))

(defn- decisions
  "The :start and :edge events of a trace."
  [events]
  (filter #(#{:start :edge} (:event %)) events))

(defn- phases
  "Each lifecycle event as [state event]."
  [events]
  (mapv (fn [{:keys [event visit]}] [(:state visit) event]) (lifecycle events)))

(defn- visits-at
  "The visits of one kind of lifecycle event."
  [event events]
  (mapv :visit (filter #(= event (:event %)) events)))

(defn- three-state-graph
  "One of the 512 directed graphs on the states 0, 1, and 2."
  [mask]
  (into {} (for [from (range 3)]
             [from (vec (for [to (range 3)
                              :when (bit-test mask (+ (* 3 from) to))]
                          to))])))

(def ^:private searches
  [[ss/dfs trace/dfs]
   [ss/postorder trace/postorder]
   [ss/bfs trace/bfs]
   [ss/best-first trace/best-first]])

(deftest events-have-the-documented-shapes
  (doseq [[_ traced] searches
          policy [:search :path]
          event (traced {:root [:leaf :leaf :root] :leaf []} [:root :root]
                        {:dedupe policy})]
    (case (:event event)
      :start
      (is (= #{:event :visit :accepted?} (set (keys (dissoc event :reason)))))

      :edge
      (is (= #{:event :from :transition :visit :accepted?}
             (set (keys (dissoc event :reason :replaced)))))

      (:enter :exit)
      (is (= #{:event :visit} (set (keys event))))

      (is false (str "Unexpected event " event)))
    (when (contains? event :accepted?)
      (is (boolean? (:accepted? event)))
      (is (= (:accepted? event) (not (contains? event :reason)))))))

(deftest dfs-trace-reports-every-step-in-order
  (is (= [{:event :start :visit {:state :a} :accepted? true}
          {:event :enter :visit {:state :a}}
          {:event :edge :from {:state :a} :transition {:state :b}
           :visit {:state :b} :accepted? true}
          {:event :enter :visit {:state :b}}
          {:event :edge :from {:state :b} :transition {:state :a}
           :visit {:state :a} :accepted? false :reason :on-path}
          {:event :exit :visit {:state :b}}
          {:event :exit :visit {:state :a}}
          {:event :start :visit {:state :b}
           :accepted? false :reason :already-visited}]
         (trace/dfs {:a [:b] :b [:a]} [:a :b])))
  (is (empty? (trace/dfs {} []))))

(deftest dfs-trace-nests-entries-and-exits
  (let [graph {:a [:b :c] :b [:d]}
        options {:extensions [ss/path ss/depth]}
        events (vec (trace/dfs graph [:a :other] options))]
    (is (= [[:a :enter] [:b :enter] [:d :enter] [:d :exit]
            [:b :exit] [:c :enter] [:c :exit] [:a :exit]
            [:other :enter] [:other :exit]]
           (phases events)))
    (is (= (ss/dfs graph [:a :other] options) (visits-at :enter events)))
    (is (= (ss/postorder graph [:a :other] options) (visits-at :exit events)))))

(deftest dfs-trace-follows-identity-sharing-and-cycles
  (is (= [[:a :enter] [:b :enter] [:d :enter] [:d :exit]
          [:b :exit] [:c :enter] [:c :exit] [:a :exit]]
         (phases (trace/dfs {:a [:b :c] :b [:a :d] :c [:d] :d [:d]}
                            [:a :a :d]))))
  (testing "nil and false are ordinary visit keys"
    (is (= [[nil :enter] [false :enter] [false :exit] [nil :exit]]
           (phases (trace/dfs {nil [false] false [nil]} [nil false])))))
  (testing "context-sensitive keys distinguish separate arrivals"
    (is (= [[:d 1] [:d 2] [:b 1] [:a 0]]
           (map (juxt :state :depth)
                (visits-at :exit
                           (trace/dfs {:a [:d :b] :b [:d]} [:a]
                                      {:extensions [ss/depth]
                                       :visit-key (juxt :state :depth)})))))))

(deftest every-policy-pairs-each-occurrence
  (let [occurrence [[:root :enter] [:leaf :enter] [:leaf :exit]
                    [:leaf :enter] [:leaf :exit] [:root :exit]]]
    (doseq [policy [:path :none]]
      (is (= (into occurrence occurrence)
             (phases (trace/dfs {:root [:leaf :leaf]} [:root :root]
                                {:dedupe policy})))))))

(deftest path-policy-traces-each-route-and-rejects-repeats
  (let [graph {:a [:b :c] :b [:a :c] :c [:a]}
        options {:dedupe :path :extensions [ss/path]}
        events (vec (trace/dfs graph [:a] options))]
    (is (= [[[:a] :enter] [[:a :b] :enter] [[:a :b :c] :enter]
            [[:a :b :c] :exit] [[:a :b] :exit] [[:a :c] :enter]
            [[:a :c] :exit] [[:a] :exit]]
           (map (juxt (comp :path :visit) :event) (lifecycle events))))
    (is (= (ss/dfs graph [:a] options) (visits-at :enter events)))
    (is (= (ss/postorder graph [:a] options) (visits-at :exit events)))
    (is (= [[[:a :b :a] :on-path] [[:a :b :c :a] :on-path] [[:a :c :a] :on-path]]
           (map (juxt (comp :path :visit) :reason)
                (remove :accepted? (decisions events)))))))

(deftest pruned-visits-enter-and-exit-without-calling-the-space
  (let [expanded (atom [])
        space (fn [state]
                (swap! expanded conj state)
                (case state :root [:pruned :leaf] :pruned [:hidden] []))
        options {:expand? #(not= :pruned (:state %))}]
    (is (= [[:root :enter] [:pruned :enter] [:pruned :exit]
            [:leaf :enter] [:leaf :exit] [:root :exit]]
           (phases (trace/dfs space [:root] options))))
    (is (= [:root :leaf] @expanded)))
  (doseq [traced [trace/bfs trace/best-first]]
    (is (= [[:root :enter]]
           (phases (traced (fn [_] (throw (Exception. "Unexpected expansion")))
                           [:root] {:expand? (constantly false)}))))))

(deftest callbacks-receive-visits-not-events
  (doseq [[search traced] searches]
    (let [calls (atom [])
          record (fn [kind visit]
                   (is (not (contains? visit :event)))
                   (swap! calls conj kind))
          options {:project (fn [visit] (record :project visit) (:state visit))
                   :expand? (fn [visit] (record :expand visit) true)
                   :visit-key (fn [visit] (record :key visit) (:state visit))
                   :extensions
                   [ss/path
                    {:start (fn [visit] (record :start visit) {})
                     :next (fn [parent _ child]
                             (record :parent parent)
                             (record :child child)
                             {})}]}
          graph {:root [nil false :shared] nil [:root :shared] false [:shared]}
          events (traced graph [:root :root] options)]
      (is (empty? @calls))
      (let [all (vec events)
            traced-calls (dissoc (frequencies @calls) :key)]
        (is (= {:start 2 :child 6 :parent 6 :project 4 :expand 4} traced-calls))
        (is (= all (vec events)))
        (is (= traced-calls (dissoc (frequencies @calls) :key)))
        (reset! calls [])
        (dorun (search graph [:root :root] options))
        (testing "tracing runs the same callbacks as the search itself"
          (is (= traced-calls (dissoc (frequencies @calls) :key))))))))

(deftest dfs-trace-defers-each-step-until-requested
  (let [calls (atom [])
        events (trace/dfs
                (fn [state]
                  (swap! calls conj [:space state])
                  (when (= :root state) [:leaf :later]))
                [:root]
                {:decode-edge (fn [state]
                                (swap! calls conj [:decode state])
                                {:state state})})]
    (is (empty? @calls))
    (is (= {:event :start :visit {:state :root} :accepted? true}
           (first events)))
    (is (= {:event :enter :visit {:state :root}} (second events)))
    (is (empty? @calls))
    (is (= {:event :edge :from {:state :root} :transition {:state :leaf}
            :visit {:state :leaf} :accepted? true}
           (nth events 2)))
    (is (= [[:space :root] [:decode :leaf]] @calls))
    (is (= {:event :enter :visit {:state :leaf}} (nth events 3)))
    (is (= [[:space :root] [:decode :leaf]] @calls))
    (is (= {:event :exit :visit {:state :leaf}} (nth events 4)))
    (is (= [[:space :root] [:decode :leaf] [:space :leaf]] @calls))
    (is (= {:event :edge :from {:state :root} :transition {:state :later}
            :visit {:state :later} :accepted? true}
           (nth events 5)))
    (is (= {:event :enter :visit {:state :later}} (nth events 6)))
    (is (= [[:space :root] [:decode :leaf] [:space :leaf] [:decode :later]]
           @calls))))

(deftest dfs-trace-supports-infinite-starts-successors-and-descent
  (testing "infinite starts are initialized only when their entry is requested"
    (let [initialized (atom [])
          events (trace/dfs {} (range)
                            {:extensions
                             [{:start (fn [{:keys [state]}]
                                        (swap! initialized conj state)
                                        {})}]})]
      (is (= [[0 :enter] [0 :exit] [1 :enter] [1 :exit] [2 :enter]]
             (phases (take 8 events))))
      (is (= [0 1 2] @initialized))))
  (testing "an infinite sequence of leaves produces exits incrementally"
    (let [decoded (atom [])
          events (trace/dfs
                  (fn [state] (when (= :root state) (range))) [:root]
                  {:decode-edge (fn [state]
                                  (swap! decoded conj state)
                                  {:state state})})]
      (is (= [[:root :enter] [0 :enter] [0 :exit] [1 :enter] [1 :exit]]
             (phases (take 8 events))))
      (is (= [0 1] @decoded))))
  (testing "an infinite branch produces only entries"
    (is (= (map #(vector % :enter) (range 100))
           (phases (take 200 (trace/dfs (fn [n] [(inc n)]) [0])))))))

(deftest traces-are-stack-safe-on-deep-chains
  (let [depth 20000
        space (fn [n] (when (< n depth) [(inc n)]))]
    (doseq [traced [trace/dfs trace/postorder]]
      (let [events (traced space [0])]
        (is (= (* 3 (inc depth)) (count events)))
        (is (= (range (inc depth)) (map :state (visits-at :enter events))))
        (is (= (range depth -1 -1) (map :state (visits-at :exit events))))))
    (doseq [traced [trace/bfs trace/best-first]]
      (let [events (traced space [0])]
        (is (= (* 2 (inc depth)) (count events)))
        (is (= (range (inc depth)) (map :state (visits-at :enter events))))))))

(deftest traces-do-not-hide-expansion-errors
  (let [error (ex-info "Successor generation failed" {:state :broken})
        expanded (atom [])
        events (trace/dfs
                (fn [state]
                  (swap! expanded conj state)
                  (case state :root [:leaf :broken] :broken (throw error) []))
                [:root])]
    (is (= [[:root :enter] [:leaf :enter] [:leaf :exit] [:broken :enter]]
           (phases (take 7 events))))
    (is (= [:root :leaf] @expanded))
    (is (identical? error
                    (try (nth events 7)
                         (catch clojure.lang.ExceptionInfo actual actual))))
    (is (= [:root :leaf :broken] @expanded)))
  (doseq [traced [trace/bfs trace/best-first]]
    (is (empty? (traced {} [])))
    (let [error (ex-info "Expansion failed" {})
          events (traced (fn [_] (throw error)) [:root])]
      (is (= [:start :enter] (map :event (take 2 events))))
      (is (identical? error
                      (try (nth events 2)
                           (catch clojure.lang.ExceptionInfo actual actual)))))))

(deftest dfs-trace-matches-a-recursive-reference-on-every-three-state-graph
  (letfn [(reference [graph starts]
            (let [seen (atom #{})]
              (letfn [(visit [state]
                        (when-not (contains? @seen state)
                          (swap! seen conj state)
                          (into [[state :enter]]
                                (concat (mapcat visit (graph state))
                                        [[state :exit]]))))]
                (vec (mapcat visit starts)))))]
    (doseq [mask (range 512)]
      (let [graph (three-state-graph mask)]
        (is (= (reference graph [0 1 2 0])
               (phases (trace/dfs graph [0 1 2 0])))
            (str "Lifecycle for graph " graph))))))

(deftest traces-agree-with-their-searches-on-every-three-state-graph
  (doseq [mask (range 512)
          [search traced] searches
          options [{:extensions [ss/path]}
                   {:extensions [ss/path] :dedupe :path}]]
    (let [graph (three-state-graph mask)
          starts [0 1 2 0]
          events (vec (traced graph starts options))
          accepted (filter :accepted? (decisions events))]
      (is (= (search graph starts options)
             (visits-at (if (= search ss/postorder) :exit :enter) events))
          (str "Trace of graph " graph " with " options))
      (testing "every accepted candidate is entered unless it is replaced"
        (is (= (count (visits-at :enter events))
               (- (count accepted) (count (filter :replaced accepted))))))
      (testing "every edge of an entered visit is reported"
        (is (= (reduce + (map #(count (graph (:state %)))
                              (visits-at :enter events)))
               (count (filter #(= :edge (:event %)) events)))))
      (testing "depth-first exits pair with entries"
        (when (#{ss/dfs ss/postorder} search)
          (is (= (frequencies (visits-at :enter events))
                 (frequencies (visits-at :exit events)))))))))

(deftest postorder-trace-is-the-dfs-trace
  (let [graph {:root [:left :right] :left [:shared] :right [:shared :root]}]
    (doseq [options [{} {:dedupe :path} {:extensions [ss/depth]}]]
      (is (= (trace/dfs graph [:root :root] options)
             (trace/postorder graph [:root :root] options))))))

(deftest fold-values-appear-on-exit-and-are-computed-on-demand
  (let [calls (atom [])
        events (trace/postorder
                {:root [:a :b] :a [:shared] :b [:shared]} [:root]
                {:fold {:init (fn [{:keys [state]}]
                                (swap! calls conj [:init state]) 1)
                        :step (fn [n child]
                                (is (not (contains? child :event)))
                                (swap! calls conj [:step (:state child)])
                                (+ n (:value child)))
                        :finish (fn [n] (swap! calls conj [:finish n]) n)}})]
    (is (empty? @calls))
    (is (= :start (:event (first events))))
    (is (= {:event :enter :visit {:state :root}} (second events)))
    (is (empty? @calls))
    (is (= {:event :edge :from {:state :root} :transition {:state :a}
            :visit {:state :a} :accepted? true}
           (nth events 2)))
    (is (= [[:init :root]] @calls))
    (is (= {:event :enter :visit {:state :a}} (nth events 3)))
    (let [all (vec events)]
      (is (= [[:init :root] [:init :a] [:init :shared] [:finish 1]]
             (take 4 @calls)))
      (is (= [[:shared 1] [:a 2] [:b 2] [:root 5]]
             (map (juxt :state :value) (visits-at :exit all))))
      (is (not-any? #(contains? % :value) (visits-at :enter all)))
      (is (= {:init 4 :step 4 :finish 4} (frequencies (map first @calls)))))))

(deftest fold-traces-show-cycles-early-stops-and-false-values
  (testing "an edge back to an active visit is rejected and has no value"
    (let [views (atom [])
          events (trace/postorder
                  {:root [:root :leaf]} [:root]
                  {:fold {:init (constantly 0)
                          :step (fn [n child] (swap! views conj child) (inc n))}})]
      (is (= [[:root :enter] [:leaf :enter] [:leaf :exit] [:root :exit]]
             (phases events)))
      (is (= [:on-path]
             (keep :reason (decisions events))))
      (is (= [true false] (map :on-path? @views)))
      (is (= [false true] (map #(contains? % :value) @views)))))
  (doseq [value [nil false]]
    (let [calls (atom [])
          events (trace/postorder
                  (fn [_] (throw (Exception. "Unexpected expansion"))) [:root]
                  {:fold {:init (fn [_] (swap! calls conj :init) (reduced value))
                          :step (fn [_ _] (throw (Exception. "Unexpected step")))
                          :finish (fn [v] (swap! calls conj :finish) v)}})]
      (is (= :start (:event (first events))))
      (is (empty? @calls))
      (is (= [{:event :enter :visit {:state :root}}
              {:event :exit :visit {:state :root :value value}}]
             (lifecycle events)))
      (is (= [:init :finish] @calls))))
  (testing "a reduced step requests no later successor"
    (let [decoded (atom [])
          events (trace/postorder
                  {:root [:leaf :unused]} [:root]
                  {:decode-edge (fn [state] (swap! decoded conj state) {:state state})
                   :fold {:init (constantly nil)
                          :step (fn [_ _] (reduced :done))}})]
      (is (= [[:root :enter] [:leaf :enter] [:leaf :exit] [:root :exit]]
             (phases events)))
      (is (= [:leaf] @decoded))
      (is (= :done (:value (:visit (last events))))))))

(deftest bfs-trace-reports-every-step-in-order
  (is (= [[:start :root true nil]
          [:enter :root]
          [:edge :left true nil]
          [:enter :left]
          [:edge :right true nil]
          [:enter :right]
          [:edge :goal true nil]
          [:enter :goal]
          [:edge :goal false :already-visited]]
         (map (fn [{:keys [event visit accepted? reason]}]
                (if (#{:start :edge} event)
                  [event (:state visit) accepted? reason]
                  [event (:state visit)]))
              (trace/bfs {:root [:left :right] :left [:goal] :right [:goal]}
                         [:root]))))
  (testing "an edge names its source and decoded transition"
    (is (= {:event :edge
            :from {:state :root :depth 0}
            :transition {:state :leaf :weight 7}
            :visit {:state :leaf :depth 1}
            :accepted? true}
           (nth (trace/bfs {:root [[:leaf 7]]} [:root]
                           {:decode-edge [:state :weight]
                            :extensions [ss/depth]})
                2)))))

(deftest breadth-and-best-first-traces-follow-each-policy
  (let [graph {:root [:shared :a] :a [:shared :root]}
        dag {:root [:shared :a] :a [:shared]}]
    (doseq [[search traced] [[ss/bfs trace/bfs] [ss/best-first trace/best-first]]
            [graph options] [[graph {:dedupe :path}]
                             [dag {:visit-key (juxt :state :depth)
                                   :extensions [ss/depth]}]]]
      (let [events (traced graph [:root] options)]
        (is (= (search graph [:root] options) (visits-at :enter events)))
        (is (= 2 (count (filter #(= :shared (:state %))
                                (visits-at :enter events)))))))
    (is (= [:on-path]
           (keep :reason (trace/bfs graph [:root] {:dedupe :path}))))
    (is (= [:root :shared :a :shared :root]
           (map :state (visits-at :enter (take 10 (trace/bfs graph [:root]
                                                             {:dedupe :none}))))))))

(deftest breadth-and-best-first-traces-enter-before-expanding
  (doseq [traced [trace/bfs trace/best-first]]
    (let [expanded (atom [])
          decoded (atom [])
          events (traced
                  (fn [state]
                    (swap! expanded conj state)
                    (when (= state :root) [:child :later]))
                  [:root]
                  {:decode-edge (fn [state]
                                  (swap! decoded conj state)
                                  {:state state})})]
      (is (= [:start :enter] (map :event (take 2 events))))
      (is (empty? @expanded))
      (is (empty? @decoded))
      (is (= [:edge :child] ((juxt :event (comp :state :visit)) (nth events 2))))
      (is (= [:root] @expanded))
      (is (= [:child] @decoded))
      (if (= traced trace/bfs)
        (testing "breadth-first enters a child before decoding its sibling"
          (is (= {:event :enter :visit {:state :child}} (nth events 3)))
          (is (= [:child] @decoded)))
        (testing "best-first examines every successor before selecting"
          (is (= [:edge :later]
                 ((juxt :event (comp :state :visit)) (nth events 3))))
          (is (= {:event :enter :visit {:state :child :distance 1}}
                 (nth events 4)))))
      (is (= [:root] @expanded)))))

(deftest bfs-trace-streams-infinite-starts-and-successors
  (testing "infinite starts postpone every expansion"
    (let [expanded (atom [])
          initialized (atom [])
          events (trace/bfs
                  (fn [state] (swap! expanded conj state) []) (range)
                  {:extensions [{:start (fn [{:keys [state]}]
                                          (swap! initialized conj state)
                                          {})}]})]
      (is (= (map #(vector % :enter) (range 10))
             (phases (take 20 events))))
      (is (empty? @expanded))
      (is (= (range 10) @initialized))))
  (testing "infinite successors are entered one at a time"
    (let [decoded (atom [])
          expanded (atom [])
          events (trace/bfs
                  (fn [state]
                    (swap! expanded conj state)
                    (when (= state :root) (range)))
                  [:root]
                  {:decode-edge (fn [state]
                                  (swap! decoded conj state)
                                  {:state state})})]
      (is (= (into [[:root :enter]] (map #(vector % :enter) (range 9)))
             (phases (take 20 events))))
      (is (= [:root] @expanded))
      (is (= (range 9) @decoded)))))

(deftest best-first-trace-shows-queueing-replacement-and-selection
  (let [events (vec (trace/best-first
                     {:root [[:target 10] [:via 1] [:other 1]]
                      :via [[:target 2] [:root 1]]}
                     [:root]
                     {:decode-edge [:state :weight]
                      :extensions [ss/path]}))
        target-edges (filter #(= :target (:state (:visit %))) (decisions events))]
    (is (= [[:start :root] [:enter :root]
            [:edge :target] [:edge :via] [:edge :other]
            [:enter :via]
            [:edge :target] [:edge :root]
            [:enter :other]
            [:enter :target]]
           (map (juxt :event (comp :state :visit)) events)))
    (testing "a better arrival replaces the pending one, which never enters"
      (is (= [[true nil] [true {:state :target :distance 10 :path [:root :target]}]]
             (map (juxt :accepted? :replaced) target-edges)))
      (is (= [{:state :target :distance 3 :path [:root :via :target]}]
             (filter #(= :target (:state %)) (visits-at :enter events)))))
    (testing "an arrival at a selected key is rejected"
      (is (= [[:root :already-visited]]
             (map (juxt (comp :state :visit) :reason)
                  (remove :accepted? (decisions events)))))))
  (testing "an equal or worse arrival at a pending key is rejected"
    (is (= [[1 true nil] [5 false :not-better] [1 false :not-better]]
           (map (juxt (comp :distance :visit) :accepted? :reason)
                (filter #(= :edge (:event %))
                        (trace/best-first {:root [[:t 1] [:t 5] [:t 1]]} [:root]
                                          {:decode-edge [:state :weight]}))))))
  (testing "all starts are queued before the first is selected"
    (is (= [[:start :b true] [:start :a true] [:start :b false] [:start :c true]
            [:enter :b nil] [:enter :a nil] [:enter :c nil]]
           (map (juxt :event (comp :state :visit) :accepted?)
                (trace/best-first {} [:b :a :b :c])))))
  (testing "a custom priority selects the lowest pending visit"
    (is (= [[5 :enter] [1 :enter] [3 :enter]]
           (phases (trace/best-first {5 [3 1]} [5] {:priority :state}))))))

(deftest depth-first-traces-tell-edges-to-the-current-path-from-other-repeats
  (testing "an edge back to a visit still being explored closes a cycle"
    (is (= [[:c :a :on-path] [:d :c :already-visited] [:d :a :on-path]]
           (map (juxt (comp :state :from) (comp :state :visit) :reason)
                (filter :reason
                        (trace/dfs {:a [:b :d] :b [:c] :c [:a] :d [:c :a]}
                                   [:a])))))
    (is (= [[:a :b :c :a]]
           (map (comp :path :visit)
                (filter #(= :on-path (:reason %))
                        (trace/dfs {:a [:b] :b [:c] :c [:a]} [:a]
                                   {:extensions [ss/path]}))))))
  (testing "a repeated start is never on a path"
    (is (= [:already-visited]
           (keep :reason (trace/dfs {:a [:b]} [:a :b])))))
  (testing "breadth-first and best-first know only that a key was visited"
    (doseq [traced [trace/bfs trace/best-first]]
      (is (= [:already-visited]
             (keep :reason (traced {:a [:b] :b [:a]} [:a]))))))
  (letfn [(reference [graph starts]
            (let [state (atom {:active #{} :done #{} :reasons []})]
              (letfn [(visit [node]
                        (swap! state update :active conj node)
                        (doseq [child (graph node)]
                          (cond
                            (contains? (:active @state) child)
                            (swap! state update :reasons conj [node child :on-path])

                            (contains? (:done @state) child)
                            (swap! state update :reasons conj
                                   [node child :already-visited])

                            :else (visit child)))
                        (swap! state #(-> %
                                          (update :active disj node)
                                          (update :done conj node))))]
                (doseq [start starts
                        :when (not (contains? (:done @state) start))]
                  (visit start))
                (:reasons @state))))]
    (doseq [mask (range 512)
            traced [trace/dfs trace/postorder]]
      (let [graph (three-state-graph mask)
            events (traced graph [0 1 2])]
        (is (= (reference graph [0 1 2])
               (map (juxt (comp :state :from) (comp :state :visit) :reason)
                    (filter #(and (= :edge (:event %)) (:reason %)) events)))
            (str "Rejected edges of graph " graph))
        (testing "a graph has a cycle exactly when an edge is on the path"
          (is (= (boolean (some #(= :on-path (:reason %)) events))
                 (boolean (some (fn [start]
                                  (some #(= start (:state %))
                                        (ss/bfs graph (graph start))))
                                (range 3))))))))))

(deftest trace-reasons-agree-with-fold-views
  (doseq [mask (range 512)
          policy [:search :path]]
    (let [graph (three-state-graph mask)
          views (atom [])
          fold {:init (constantly nil)
                :step (fn [_ {:keys [state transition on-path?] :as child}]
                        (swap! views conj [(:state transition) on-path?
                                           (contains? child :value)])
                        nil)}
          events (doall (trace/postorder graph [0 1 2] {:dedupe policy
                                                        :fold fold}))
          rejected (filter #(and (= :edge (:event %)) (:reason %)) events)]
      (is (= (count (filter second @views))
             (count (filter #(= :on-path (:reason %)) rejected)))
          (str "Graph " graph " with " policy))
      (is (every? (fn [[_ on-path? value?]] (not= on-path? value?)) @views)))))
