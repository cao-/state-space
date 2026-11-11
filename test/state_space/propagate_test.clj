(ns state-space.propagate-test
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing]]
            [state-space.core :as ss]))

(deftest propagation-consumes-one-whole-expansion-per-progress-record
  (let [expanded (atom [])
        decoded (atom [])
        visits (ss/propagate
                (fn [state]
                  (swap! expanded conj state)
                  (when (= :root state) [:a :b]))
                {:root 1}
                {:join max
                 :decode-edge (fn [state]
                                (swap! decoded conj state)
                                {:state state})})]
    (is (= {:values {:root 1} :changes []} (first visits)))
    (is (empty? @expanded))
    (is (empty? @decoded))
    (is (= {:values {:root 1 :a 1 :b 1}
            :processed :root
            :changes [{:state :a :value 1} {:state :b :value 1}]}
           (second visits)))
    (is (= [:root] @expanded))
    (is (= [:a :b] @decoded))))

(deftest propagation-defers-initial-worklist-construction
  (let [initial-values {:root 1}
        enumerated (atom 0)
        original-keys keys]
    (with-redefs [clojure.core/keys
                  (fn [m]
                    (when (identical? initial-values m)
                      (swap! enumerated inc))
                    (original-keys m))]
      (let [visits (ss/propagate {} initial-values {:join max})]
        (is (zero? @enumerated))
        (is (= {:values initial-values :changes []} (first visits)))
        (is (zero? @enumerated))
        (is (= :root (:processed (second visits))))
        (is (= 1 @enumerated))
        (is (= 2 (count visits)))
        (is (= 1 @enumerated))))))

(deftest propagation-distinguishes-missing-values-from-nil-and-false
  (let [initial-values (array-map :root :seed :known-nil nil :known-false false)
        visits (ss/propagate
                {:root [{:state :known-nil :value nil}
                        {:state :known-false :value false}
                        {:state :new :value nil}]}
                initial-values
                {:decode-edge identity
                 :join (fn [_ contribution] contribution)})]
    (is (= {:values (assoc initial-values :new nil)
            :processed :root
            :changes [{:state :new :value nil}]}
           (second visits)))
    (is (= [:root :known-nil :known-false :new]
           (mapv :processed (rest visits))))))

(deftest propagation-yields-initial-values-before-expanding
  (let [expanded (atom [])
        progress (ss/propagate (fn [state]
                                 (swap! expanded conj state)
                                 [:next])
                               {:start #{:fact}}
                               {:join set/union})]
    (is (= {:values {:start #{:fact}}
            :changes []}
           (first progress)))
    (is (not (contains? (first progress) :processed)))
    (is (empty? @expanded))
    (is (= {:state :next :value #{:fact}}
           (first (:changes (second progress)))))
    (is (= [:start] @expanded))))

(deftest propagation-processes-nil-and-false-states
  (doseq [state [nil false]]
    (let [processed (atom [])
          progress (ss/propagate (fn [actual]
                                   (swap! processed conj actual)
                                   [])
                                 {state #{:fact}}
                                 {:join set/union})]
      (is (= [state] (mapv :processed (rest progress))))
      (is (not (contains? (first progress) :processed)))
      (is (contains? (second progress) :processed))
      (is (not= (first progress) (second progress)))
      (is (= [state] @processed)))))

(deftest propagation-joins-and-reprocesses-through-a-cycle
  (let [cfg {:entry {:successors [:header]
                     :gen #{[:x :initial]}
                     :kill #{}}
             :header {:successors [:body :exit]
                      :gen #{}
                      :kill #{}}
             :body {:successors [:header]
                    :gen #{[:x :loop]}
                    :kill #{[:x :initial] [:x :loop]}}
             :exit {:successors []
                    :gen #{}
                    :kill #{}}}
        transfer (fn [{:keys [state value]}]
                   (let [{:keys [successors gen kill]} (cfg state)
                         outgoing (into gen (remove kill value))]
                     (map (fn [target]
                            {:state target :value outgoing})
                          successors)))
        progress (ss/propagate transfer
                               {:entry #{}}
                               {:project identity
                                :decode-edge identity
                                :join set/union})
        result (:values (last progress))]
    (is (= #{[:x :initial] [:x :loop]} (:header result)))
    (is (= #{[:x :initial] [:x :loop]} (:body result)))
    (is (= #{[:x :initial] [:x :loop]} (:exit result)))
    (is (= 2 (count (filter #(= :header (:processed %)) progress))))
    (is (= [{:state :header :value #{[:x :initial] [:x :loop]}}]
           (:changes (some #(when (and (= :body (:processed %))
                                       (some (fn [change]
                                               (= :header (:state change)))
                                             (:changes %)))
                              %)
                           progress))))))

(deftest propagation-supports-meet-based-constraint-pruning
  (let [domains {:a #{1 2 3}
                 :b #{1 2 3}
                 :c #{1 2 3}}
        relations {:a [[:b <]]
                   :b [[:a >] [:c <]]
                   :c [[:b >]]}
        revise (fn [{:keys [state value]}]
                 (for [[neighbour relation] (relations state)]
                   {:state neighbour
                    :value (into #{}
                                 (filter (fn [candidate]
                                           (some #(relation % candidate) value)))
                                 (domains neighbour))}))
        result (:values (last (ss/propagate revise
                                            domains
                                            {:project identity
                                             :decode-edge identity
                                             :join set/intersection})))]
    (is (= {:a #{1} :b #{2} :c #{3}}
           result))))

(deftest propagation-requeues-a-state-only-when-its-value-changes
  (let [processed (atom [])
        progress (ss/propagate (fn [{:keys [state]}]
                                 (swap! processed conj state)
                                 [{:state state :value #{:fact}}])
                               {:node #{:fact}}
                               {:project identity
                                :decode-edge identity
                                :join set/union})]
    (is (= [:node] (mapv :processed (rest progress))))
    (is (not (contains? (first progress) :processed)))
    (is (= [:node] @processed))
    (is (= [[]] (mapv :changes (rest progress))))))

(deftest propagation-records-successive-updates-to-the-same-destination
  (let [progress (vec (ss/propagate
                       {:start [{:state :next :value #{:first}}
                                {:state :next :value #{:second}}
                                {:state :next :value #{:first}}]}
                       {:start #{}}
                       {:decode-edge identity
                        :join set/union}))]
    (is (= [{:state :next :value #{:first}}
            {:state :next :value #{:first :second}}]
           (:changes (second progress))))
    (is (= {:start #{} :next #{:first :second}}
           (:values (second progress))))
    (is (= [:start :next] (mapv :processed (rest progress))))
    (is (= [] (:changes (last progress))))
    (is (= (:values (second progress)) (:values (last progress))))))

(deftest propagation-schedules-a-new-state-even-with-an-empty-value
  (let [progress (ss/propagate {:start [:empty]
                                :empty [:done]
                                :done []}
                               {:start #{}}
                               {:join set/union})]
    (is (= #{:start :empty :done}
           (set (keys (:values (last progress))))))
    (is (= [{:state :empty :value #{}}]
           (:changes (second progress))))
    (is (= [:start :empty :done]
           (mapv :processed (rest progress))))))

(deftest propagation-can-disable-expansion-with-the-common-guard
  (let [expanded (atom [])
        progress (ss/propagate (fn [state]
                                 (swap! expanded conj state)
                                 [:child])
                               {:root #{:fact}}
                               {:join set/union
                                :expand? (constantly false)})]
    (is (= 2 (count progress)))
    (is (= {:values {:root #{:fact}}
            :processed :root
            :changes []}
           (second progress)))
    (is (empty? @expanded))))

(deftest a-new-state-takes-its-first-contribution-without-joining
  (let [joins (atom [])
        progress (ss/propagate
                  {:root [{:state :leaf :value 3}
                          {:state :leaf :value 5}
                          {:state :root :value 1}]}
                  {:root 0}
                  {:decode-edge identity
                   :join (fn [current contribution]
                           (swap! joins conj [current contribution])
                           (max current contribution))})]
    (is (= {:root 1 :leaf 5} (:values (last progress))))
    (testing "the first contribution to :leaf is not joined; :root runs twice"
      (is (= [[3 5] [0 1] [5 3] [5 5] [1 1]] @joins)))
    (is (= [{:state :leaf :value 3} {:state :leaf :value 5} {:state :root :value 1}]
           (:changes (second progress))))))

(deftest propagation-needs-no-identity-value-for-its-join
  (testing "minimum cost without an infinite starting value"
    (is (= {:a 0 :b 1 :c 2}
           (:values
            (last (ss/propagate
                   (fn [{:keys [state value]}]
                     (for [[to weight] ({:a [[:b 1] [:c 5]] :b [[:c 1]]} state)]
                       {:state to :value (+ value weight)}))
                   {:a 0}
                   {:project identity :decode-edge identity :join min}))))))
  (testing "a nil contribution is a value like any other"
    (is (= {:root :seed :leaf nil}
           (:values (last (ss/propagate {:root [{:state :leaf :value nil}]}
                                        {:root :seed}
                                        {:decode-edge identity
                                         :join (fn [current _] current)})))))))

(deftest propagation-without-initial-values-has-nothing-to-process
  (doseq [initial-values [nil {}]]
    (is (= [{:values {} :changes []}]
           (ss/propagate {:a [:b]} initial-values {:join max})))))
