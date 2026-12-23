(ns futon3c.diagramprover.diagnostic-room
  "Project native diagnostics into a Hazel construction, never the reverse.
  Hazel types display evidence but do not authenticate it."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [futon3c.arxana.digest :as digest]
            [futon3c.diagramprover.causal.dag :as dag]
            [futon3c.diagramprover.diagnostic-record :as diagnostic])
  (:import [java.nio.charset StandardCharsets]))

(defn- refuse! [reason details]
  (throw (ex-info "DiagramProver diagnostic room refused" (assoc details :reason reason))))

(defn- edn-text [x]
  (binding [*print-length* nil *print-level* nil *print-meta* false
            *print-dup* false *print-readably* true *print-namespace-maps* false]
    (pr-str x)))

(defn- record-sha256 [record]
  (digest/sha256-hex (.getBytes ^String (edn-text record) StandardCharsets/UTF_8)))

(defn- id-string [id]
  (cond
    (and (string? id) (not (str/blank? id))) id
    (keyword? id) (subs (str id) 1)
    :else (refuse! :invalid-variable-id {:id id})))

(defn- model-dag [{:keys [variables arrows]}]
  (let [rows (cond (vector? variables) variables
                   (map? variables) (map (fn [[k v]] (assoc v :id k)) variables)
                   :else (refuse! :invalid-model-variables {}))
        pairs (map (fn [v] [(id-string (:id v)) v]) rows)
        by-id (into (sorted-map) pairs)]
    (when (not= (count rows) (count by-id))
      (refuse! :duplicate-model-variable {}))
    (when-not (vector? arrows) (refuse! :invalid-model-arrows {}))
    (dag/validate {:variables by-id
                   :arrows (mapv (fn [{:keys [from to]}]
                                   {:from (id-string from) :to (id-string to)}) arrows)})))

(defn- record-id [{:keys [element] :as record} variables]
  (let [native (:diagnostic/variable record)
        historical (:baseline/variable record)
        explicit (some-> (or native historical) id-string)
        lean? (= :lean (:kind element))
        lean-match? (fn [{:keys [lean]}]
                      (and (map? lean) (= (:file lean) (:path element))
                           (= (:declaration lean) (:declaration element))))
        matches (when lean? (into [] (keep (fn [[id v]] (when (lean-match? v) id))) variables))]
    (when (and native historical (not= (id-string native) (id-string historical)))
      (refuse! :conflicting-variable-ids {:id explicit}))
    (cond
      (and explicit (not (contains? variables explicit)))
      (refuse! :unknown-variable {:id explicit})
      (and explicit lean? (not (lean-match? (get variables explicit))))
      (refuse! :variable-element-mismatch {:id explicit :element element})
      explicit explicit
      (= 1 (count matches)) (first matches)
      :else (refuse! :unresolved-variable {:element element :candidates matches}))))

(defn- index-records [records variables]
  (when-not (and (vector? records) (seq records)) (refuse! :expected-record-vector {}))
  (reduce-kv (fn [by-id position record]
               (let [v (diagnostic/validate record)]
                 (when-not (:ok v)
                   (refuse! :invalid-record {:record-position position :refusals (:refusals v)}))
                 (let [id (record-id record variables)]
                   (when (contains? by-id id) (refuse! :duplicate-variable {:id id}))
                   (assoc by-id id record))))
             {} records))

(defn- quote-hazel [^String text]
  ;; HazelString.escaped uses ScanF decimal escapes for uncommon controls;
  ;; JSON's \\u escapes are not that string grammar.
  (str "\""
       (apply str (map (fn [c]
                         (case c
                           \\ "\\\\" \" "\\\"" \newline "\\n" \return "\\r"
                           \tab "\\t" \backspace "\\b"
                           (if (or (< (int c) 32) (= (int c) 127))
                             (format "\\%03d" (int c)) (str c)))) text))
       "\""))

(defn- ident [id]
  ;; Injective over IDs: underscores are escaped too; never depend on order.
  (str/replace id #"[^a-zA-Z0-9]" #(format "_%x_" (.codePointAt ^String % 0))))

(defn- type-name [id] (str "Value_" (ident id)))
(defn- constructor [id] (str "At_" (ident id)))
(defn- evidence-name [id] (str "evidence_" (ident id)))
(defn- arrow-name [id] (str "arrow_" (ident id)))
(defn- node-name [id] (str "node_" (ident id)))
(defn- hole-path [id parents]
  (str (when (seq parents) (str (arrow-name id) "/")) (evidence-name id)))

(def ^:private value-type
  (str "type ObservedValue = + BooleanValue(Bool) + IntegerValue(String) "
       "+ RationalValue(String, String) + KeywordValue(String) + StringValue(String) + EdnValue(String) in\n"))

(defn- known-value [{:keys [type value]}]
  (let [q quote-hazel]
    (case type
      :boolean (str "BooleanValue(" value ")")
      :integer (str "IntegerValue(" (q (str value)) ")")
      :rational (str "RationalValue(" (q (str (if (ratio? value) (numerator value) value)))
                     ", " (q (str (if (ratio? value) (denominator value) 1))) ")")
      :keyword (str "KeywordValue(" (q (str value)) ")")
      :string (str "StringValue(" (q value) ")")
      :edn (str "EdnValue(" (q (edn-text value)) ")"))))

(defn- args [xs] (str/join ", " xs))
(defn- list-text [xs] (str "[" (args (map quote-hazel xs)) "]"))
(defn- param [i] (str "parent_" i))

(defn- render-node [id record {:keys [parents omitted-parents record-sha256]}]
  (let [{:keys [status reason units locator index] :as observed} (:observed record)
        missing? (= :not-retained status)
        t (type-name id)
        name (evidence-name id)
        expr (if missing? "¿" (str (constructor id) "(" (known-value observed) ")"))
        binding (str "let " name " : " t " = " expr " in")
        value (if (seq parents)
                (str (arrow-name id) "(" (args (map #(str (node-name %) ".evidence") parents)) ")")
                name)]
    (str "type " t " = + " (constructor id) "(ObservedValue) in\n"
         (if (seq parents)
           (let [types (args (map type-name parents))
                 params (args (map param (range (count parents))))]
             (str "let " (arrow-name id) " : " (if (next parents) (str "(" types ")") types)
                  " -> " t " =\n  fun " (if (next parents) (str "(" params ")") params)
                  " ->\n    " binding " " name " in\n"))
           (str binding "\n"))
         "let " (node-name id) " = (id=" (quote-hazel id)
         ", record_sha=" (quote-hazel record-sha256)
         ", status=" (quote-hazel (clojure.core/name status))
         (if missing?
           (str ", reason=" (quote-hazel (edn-text reason)))
           (str ", units=" (quote-hazel (edn-text units))
                ", observed_index=" (quote-hazel (edn-text index))
                ", locator=" (quote-hazel (edn-text locator))))
         ", parents=" (list-text parents) ", omitted_parents=" (list-text omitted-parents)
         ", evidence=" value ") in\n")))

(defn project
  "Return {:room <Hazel source> :index {DP id {:hole <binding path or nil>
  :record-sha256 <SHA of the source record's fixed-printer EDN> ...}}}.
  Accept the layered model or normalized causal DAG. A record names a model
  variable via :diagnostic/variable (or existing :baseline/variable), or by an
  unambiguous Lean path/name match. One record per variable in a projection;
  real edges connect only records with the same run references. Missing parents
  outside this record vector are listed explicitly, not invented. Each arrow
  assembles an observed/missing child, not an inferred causal mechanism."
  [records model]
  (let [{:keys [variables] :as graph} (model-dag model)
        by-id (index-records records variables)
        order (filterv by-id (dag/topological-sort graph))
        ids (set order)
        index (into (sorted-map)
                    (for [id order
                          :let [record (by-id id)
                                all (dag/parents graph id)
                                parents (vec (sort (set/intersection ids all)))
                                missing? (= :not-retained (get-in record [:observed :status]))]]
                      (do
                        (doseq [parent parents]
                          (when-not (= (:runs record) (:runs (by-id parent)))
                            (refuse! :causal-unit-mismatch {:from parent :to id})))
                        [id {:hole (when missing? (hole-path id parents))
                             :record-sha256 (record-sha256 record)
                             :parents parents
                             :omitted-parents (vec (sort (set/difference all ids)))}])))]
    {:room (str (when (every? :baseline/variable records)
                  "# Historical missing-evidence baseline; not a readiness gate or a reason to change Lean. #\n")
                "# Generated from source diagnostics. Arrow bodies expose recorded evidence, not causal estimates. #\n"
                value-type
                (apply str (map #(render-node % (by-id %) (index %)) order))
                "(" (args (map #(str (node-name %) "=" (node-name %)) order)) ")\n")
     :index index}))

(defn reread
  "Verify a room and index against the source records and model. Exact
  regeneration is the boundary: even a well-typed edit cannot export evidence.
  Returns the original source records, never values parsed from the room."
  [records model {:keys [room index]}]
  (let [expected (project records model)
        authoritative (:index expected)]
    (doseq [[id entry] authoritative]
      (when-not (= (:record-sha256 entry) (get-in index [id :record-sha256]))
        (refuse! :record-sha256-mismatch {:id id})))
    (when-not (= authoritative index) (refuse! :index-mismatch {}))
    (when-not (= (:room expected) room) (refuse! :room-not-backed-by-source-records {}))
    {:records records}))
