(ns state-space.options-test
  "Options and arguments are checked when an operation is called."
  (:require [clojure.test :refer [deftest is testing]]
            [state-space.core :as ss]
            [state-space.trace :as trace]))

(def ^:private graph {:root [:leaf]})

(def ^:private fold
  {:init (constantly 1)
   :step (fn [size child] (+ size (:value child)))})

(def ^:private operations
  "Each operation with its name and a call that only needs options."
  [['state-space.core/dfs #(ss/dfs graph [:root] %)]
   ['state-space.core/bfs #(ss/bfs graph [:root] %)]
   ['state-space.core/postorder #(ss/postorder graph [:root] %)]
   ['state-space.core/best-first #(ss/best-first graph [:root] %)]
   ['state-space.core/propagate
    #(ss/propagate graph {:root 1}
                   (if (or (nil? %) (map? %)) (merge {:join max} %) %))]
   ['state-space.trace/dfs #(trace/dfs graph [:root] %)]
   ['state-space.trace/bfs #(trace/bfs graph [:root] %)]
   ['state-space.trace/postorder #(trace/postorder graph [:root] %)]
   ['state-space.trace/best-first #(trace/best-first graph [:root] %)]])

(def ^:private searches
  (remove #(= 'state-space.core/propagate (first %)) operations))

(defn- failure [call]
  (try (call)
       nil
       (catch clojure.lang.ExceptionInfo error error)))

(deftest unknown-options-are-rejected
  (doseq [[function run] operations
          option [:extension :visit_key :expand :events? :bottom :unknown]]
    (let [error (failure #(run {option nil}))]
      (is (some? error) (str function " accepted " option))
      (is (= {:function function :option option}
             (select-keys (ex-data error) [:function :option])))
      (is (re-find #"unknown option" (ex-message error)))
      (is (re-find (re-pattern (str function)) (ex-message error))))))

(deftest options-of-another-operation-name-their-owner
  (doseq [[run option owner]
          [[#(ss/dfs graph [:root] %) :fold "postorder"]
           [#(ss/bfs graph [:root] %) :priority "best-first"]
           [#(ss/postorder graph [:root] %) :heuristic "best-first"]
           [#(ss/best-first graph [:root] %) :join "propagate"]
           [#(ss/propagate graph {} (assoc % :join max)) :extensions "postorder"]
           [#(ss/propagate graph {} (assoc % :join max)) :visit-key "dfs"]]]
    (let [error (failure #(run {option identity}))]
      (is (= option (:option (ex-data error))))
      (is (re-find (re-pattern (str "belongs to .*" owner)) (ex-message error))))))

(deftest each-operation-accepts-exactly-its-own-options
  (let [common {:extensions [ss/depth] :decode-edge identity :visit-key :state
                :dedupe :search :expand? (constantly true) :project :state}]
    (is (= [{:state :root :depth 0}] (ss/dfs {} [:root] common)))
    (is (= [{:state :root :depth 0}] (ss/bfs {} [:root] common)))
    (is (= [{:state :root :depth 0 :value 1}]
           (ss/postorder {} [:root] (assoc common :fold fold))))
    (is (= [{:state :root :distance 0 :depth 0}]
           (ss/best-first {} [:root] (assoc common :heuristic (constantly 0)))))
    (is (= [{:state :root :depth 0}]
           (ss/best-first {} [:root] (assoc common :priority :depth))))
    (is (= [{:values {:root 1} :changes []}
            {:values {:root 1} :processed :root :changes []}]
           (ss/propagate {} {:root 1}
                         {:join max :decode-edge identity
                          :expand? (constantly true) :project :state})))))

(deftest nil-means-the-default
  (doseq [[function run] searches]
    (is (= (run nil)
           (run {})
           (run {:extensions nil :decode-edge nil :visit-key nil
                 :dedupe nil :expand? nil :project nil}))
        (str function)))
  (is (= (ss/postorder graph [:root]) (ss/postorder graph [:root] {:fold nil})))
  (is (= (ss/best-first graph [:root])
         (ss/best-first graph [:root] {:priority nil :heuristic nil})))
  (is (= (ss/propagate graph {:root 1} {:join max})
         (ss/propagate graph {:root 1}
                       {:join max :decode-edge nil :expand? nil :project nil}))))

(deftest option-values-are-checked
  (doseq [[function run] searches
          [option value] [[:project 1]
                          [:expand? "yes"]
                          [:visit-key 1]
                          [:decode-edge 1]
                          [:decode-edge [:to :weight]]
                          [:decode-edge [:state :weight :state]]
                          [:decode-edge []]
                          [:dedupe :global]
                          [:dedupe true]
                          [:extensions ss/path]
                          [:extensions #{ss/path}]
                          [:extensions [:path]]
                          [:extensions [{:start 1}]]
                          [:extensions [{:next nil}]]
                          [:extensions [{:start identity :finish identity}]]]]
    (let [error (failure #(run {option value}))]
      (is (some? error) (str function " accepted " option " " (pr-str value)))
      (is (= {:function function :option option}
             (select-keys (ex-data error) [:function :option])))))
  (doseq [[run option value] [[#(ss/best-first graph [:root] %) :priority 1]
                              [#(ss/best-first graph [:root] %) :heuristic 1]
                              [#(trace/best-first graph [:root] %) :priority 1]
                              [#(ss/propagate graph {:root 1} %) :join 1]]]
    (is (= option (:option (ex-data (failure #(run {option value}))))))))

(deftest fold-callbacks-are-checked
  (doseq [run [#(ss/postorder graph [:root] %) #(trace/postorder graph [:root] %)]
          invalid [:invalid
                   {}
                   {:step (fn [_ _] nil)}
                   {:init (fn [_] nil)}
                   {:init 1 :step (fn [_ _] nil)}
                   (assoc fold :finish nil)
                   (assoc fold :descend 1)
                   (assoc fold :combine (fn [_ _] nil))]]
    (let [error (failure #(run {:fold invalid}))]
      (is (some? error) (str "accepted fold " (pr-str invalid)))
      (is (= :fold (:option (ex-data error))))))
  (is (= [1 2]
         (map :value (ss/postorder graph [:root]
                                   {:fold (assoc fold
                                                 :finish identity
                                                 :descend (constantly nil))})))))

(deftest best-first-orders-by-priority-or-heuristic-not-both
  (doseq [search [ss/best-first trace/best-first]]
    (let [error (failure #(search graph [:root] {:priority :state
                                                 :heuristic (constantly 0)}))]
      (is (= :heuristic (:option (ex-data error))))
      (is (re-find #"cannot be combined" (ex-message error))))))

(deftest propagate-requires-a-join-and-a-map-of-initial-values
  (is (re-find #":join is required"
               (ex-message (failure #(ss/propagate graph {:root 1})))))
  (doseq [options [nil {} {:join nil}]]
    (let [error (failure #(ss/propagate graph {:root 1} options))]
      (is (= {:function 'state-space.core/propagate :option :join}
             (select-keys (ex-data error) [:function :option])))))
  (doseq [initial-values [[:root] #{:root} :root [[:root 1]]]]
    (let [error (failure #(ss/propagate graph initial-values {:join max}))]
      (is (re-find #"initial values must be a map" (ex-message error)))
      (is (= {:function 'state-space.core/propagate
              :argument :initial-values
              :value initial-values}
             (ex-data error))))))

(deftest options-must-be-a-map
  (doseq [[function run] operations
          options [[:extensions [ss/path]] :dedupe "options" #{:dedupe}]]
    (let [error (failure #(run options))]
      (is (= {:function function :argument :options :value options}
             (ex-data error)))
      (is (re-find #"options must be a map" (ex-message error))))))

(deftest starts-must-be-a-collection-of-states
  (doseq [search [ss/dfs ss/bfs ss/postorder ss/best-first
                  trace/dfs trace/bfs trace/postorder trace/best-first]]
    (doseq [starts [:root 0 "root" {:root 1}]]
      (let [error (failure #(search graph starts))]
        (is (some? error) (str "accepted starts " (pr-str starts)))
        (is (re-find #"starts must be a collection" (ex-message error)))
        (is (= {:argument :starts :value starts}
               (select-keys (ex-data error) [:argument :value])))))
    (doseq [starts [nil [] () #{}]]
      (is (empty? (search graph starts))))
    (doseq [starts [[:root] '(:root) #{:root} (range 1) (to-array [:root])]]
      (is (seq (search graph starts))))))

(deftest checks-run-before-any-callback
  (let [calls (atom [])
        watched {:extensions [{:start (fn [_] (swap! calls conj :start) {})}]
                 :expand? (fn [_] (swap! calls conj :expand?) true)}
        space (fn [_] (swap! calls conj :space) [])]
    (doseq [call [#(ss/dfs space [:root] (assoc watched :unknown 1))
                  #(ss/bfs space [:root] (assoc watched :dedupe :invalid))
                  #(ss/postorder space [:root] (assoc watched :fold {}))
                  #(ss/best-first space [:root] (assoc watched :priority 1))
                  #(ss/dfs space :root watched)
                  #(ss/propagate space {:root 1} {})
                  #(trace/dfs space [:root] (assoc watched :unknown 1))]]
      (is (some? (failure call)))
      (is (empty? @calls)))
    (testing "a valid call runs nothing until its result is consumed"
      (let [visits (ss/dfs space [:root] watched)]
        (is (empty? @calls))
        (is (= [{:state :root}] visits))
        (is (= [:start :expand? :space] @calls))))))
