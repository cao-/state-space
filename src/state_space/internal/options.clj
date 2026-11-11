(ns state-space.internal.options
  "Checks the options of the public operations when they are called, and
  resolves them into the configuration used by the traversal engines."
  (:require [clojure.string :as str]))

(defn fail
  "Throws an ExceptionInfo naming the public function that was called."
  [caller message data]
  (throw (ex-info (str caller ": " message) (assoc data :function caller))))

(def search-keys
  #{:extensions :decode-edge :visit-key :dedupe :expand? :project})

(def postorder-keys (conj search-keys :fold))

(def best-first-keys (conj search-keys :priority :heuristic))

(def propagate-keys #{:join :decode-edge :expand? :project})

(def ^:private operations
  {"dfs" search-keys
   "bfs" search-keys
   "postorder" postorder-keys
   "best-first" best-first-keys
   "propagate" propagate-keys})

(defn- listed [items]
  (str/join ", " (sort (map str items))))

(defn- check-known [caller allowed option]
  (when-not (contains? allowed option)
    (let [owners (for [[operation options] operations
                       :when (contains? options option)]
                   operation)]
      (fail caller
            (str "unknown option " (pr-str option) ". "
                 (if (seq owners)
                   (str "It belongs to " (listed owners) ". ")
                   "")
                 "Supported options: " (listed allowed) ".")
            {:option option :supported allowed}))))

(defn- check-function [caller option value]
  (when-not (ifn? value)
    (fail caller (str (pr-str option) " must be a function.")
          {:option option :value value})))

(defn- check-callbacks [caller option value required optional]
  (when-not (map? value)
    (fail caller (str (pr-str option) " expects a map of callbacks.")
          {:option option :value value}))
  (doseq [callback (keys value)]
    (when-not (or (contains? required callback) (contains? optional callback))
      (fail caller
            (str (pr-str option) " has an unknown callback " (pr-str callback)
                 ". Supported callbacks: " (listed (into required optional)) ".")
            {:option option :callback callback :value value})))
  (doseq [callback required]
    (when-not (ifn? (get value callback))
      (fail caller
            (str (pr-str option) " requires a function at " (pr-str callback) ".")
            {:option option :callback callback :value value})))
  (doseq [callback optional
          :when (contains? value callback)]
    (when-not (ifn? (get value callback))
      (fail caller
            (str (pr-str option) " requires a function at " (pr-str callback)
                 " when it is present.")
            {:option option :callback callback :value value}))))

(def ^:private dedupe-policies #{:search :path :none})

(defn- check-value [caller option value]
  (case option
    :decode-edge
    (if (vector? value)
      (when-not (and (some #{:state} value) (apply distinct? value))
        (fail caller
              ":decode-edge field names must be distinct and include :state."
              {:option option :value value}))
      (check-function caller option value))

    :dedupe
    (when-not (contains? dedupe-policies value)
      (fail caller ":dedupe must be :search, :path, or :none."
            {:option option :value value :supported dedupe-policies}))

    :extensions
    (do
      (when-not (sequential? value)
        (fail caller ":extensions must be an ordered collection of extensions."
              {:option option :value value}))
      (doseq [extension value]
        (check-callbacks caller option extension #{} #{:start :next})))

    :fold
    (check-callbacks caller option value #{:init :step} #{:finish :descend})

    (check-function caller option value)))

(defn validate
  "Checks options against the keys an operation supports. Returns them as a
  map without nil values, so nil means the same as leaving an option out."
  [caller allowed options]
  (when-not (or (nil? options) (map? options))
    (fail caller "options must be a map." {:argument :options :value options}))
  (reduce-kv (fn [checked option value]
               (check-known caller allowed option)
               (if (nil? value)
                 checked
                 (do (check-value caller option value)
                     (assoc checked option value))))
             {}
             options))

(defn check-starts
  "Starting states come as a collection, also when there is only one."
  [caller starts]
  (when (or (string? starts)
            (map? starts)
            (not (or (nil? starts) (seqable? starts))))
    (fail caller
          (str "starts must be a collection of starting states; "
               "wrap a single state in a vector.")
          {:argument :starts :value starts})))

(defn merge-fields
  "Adds the fields a callback returned to a visit. option names the option
  the callback belongs to."
  [caller option visit fields]
  (cond
    (nil? fields) visit
    (map? fields) (reduce-kv assoc visit fields)
    :else (fail caller
                (str "a callback of " (pr-str option)
                     " must return a map of visit fields, or nil.")
                {:option option :visit visit :value fields})))

(defn preserve-state
  "Returns the visit, checking that callbacks left its state alone."
  [caller option state visit]
  (if (let [current (get visit :state)]
        (or (identical? state current) (= state current)))
    visit
    (fail caller
          (str "a callback of " (pr-str option) " must not replace :state.")
          {:option option :state state :visit visit})))

(defn- initializer
  "Builds the function that turns a starting state into a visit."
  [caller start-callbacks]
  (if (empty? start-callbacks)
    (fn [state] {:state state})
    (fn [state]
      (preserve-state
       caller :extensions state
       (reduce (fn [visit start]
                 (merge-fields caller :extensions visit (start visit)))
               {:state state}
               start-callbacks)))))

(defn- preparer
  "Builds the function that turns a parent visit and a transition into the
  candidate visit for the transition's destination. A state-only transition
  already has the shape of a visit and is reused."
  [caller state-only? next-callbacks]
  (let [base (if state-only?
               identity
               (fn [transition] {:state (:state transition)}))]
    (if (empty? next-callbacks)
      (fn [_parent transition] (base transition))
      (fn [parent transition]
        (preserve-state
         caller :extensions (:state transition)
         (reduce (fn [visit next]
                   (merge-fields caller :extensions visit
                                 (next parent transition visit)))
                 (base transition)
                 next-callbacks))))))

(defn- state-only [successor]
  {:state successor})

(defn- checked-decoder [caller decode]
  (fn [successor]
    (let [transition (decode successor)]
      (if (and (map? transition) (contains? transition :state))
        transition
        (fail caller ":decode-edge must return a map containing :state."
              {:option :decode-edge :successor successor :value transition})))))

(defn- tuple-decoder
  "Decodes successors that are tuples of the named fields. Pairs and triples,
  the usual shapes of weighted and labelled edges, are built directly."
  [caller fields]
  (let [arity (count fields)
        [a b c] fields
        build (case arity
                2 (fn [tuple] {a (nth tuple 0) b (nth tuple 1)})
                3 (fn [tuple] {a (nth tuple 0) b (nth tuple 1) c (nth tuple 2)})
                (fn [tuple] (zipmap fields tuple)))]
    (fn [successor]
      (if (and (sequential? successor) (= arity (count successor)))
        (build successor)
        (fail caller
              (str "a successor does not match :decode-edge " (pr-str fields) ".")
              {:option :decode-edge :successor successor :fields fields})))))

(defn- path-refiner
  "Returns a function of a parent visit and a candidate that gives nil when
  the candidate's key already occurs on the parent's path. The keys of a path
  travel as visit metadata, outside the visit's fields and equality."
  [visit-key]
  (fn [parent candidate]
    (let [on-path (or (::path-keys (meta parent)) #{(visit-key parent)})
          key (visit-key candidate)]
      (when-not (contains? on-path key)
        (with-meta candidate
          (assoc (meta candidate) ::path-keys (conj on-path key)))))))

(defn prepare
  "Resolves validated options into the configuration shared by the engines:

    :project :expand? :decode-edge   callbacks with their defaults applied
    :initialize     starting state -> visit
    :prepare-visit  parent visit, transition -> candidate visit
    :global-key     visit -> key, when each key is visited once per search
    :refine         parent, candidate -> candidate or nil, when a key may
                    occur once per path

  Other options pass through unchanged."
  [caller {:keys [project expand? decode-edge visit-key dedupe extensions]
           :as options}]
  (let [visit-key (or visit-key :state)
        dedupe (or dedupe :search)]
    (assoc options
           :caller caller
           :project (or project :state)
           :expand? (or expand? (constantly true))
           :decode-edge (cond
                          (nil? decode-edge) state-only
                          (vector? decode-edge) (tuple-decoder caller decode-edge)
                          :else (checked-decoder caller decode-edge))
           :initialize (initializer caller (into [] (keep :start) extensions))
           :prepare-visit (preparer caller (nil? decode-edge)
                                    (into [] (keep :next) extensions))
           :global-key (when (= :search dedupe) visit-key)
           :refine (when (= :path dedupe) (path-refiner visit-key)))))
