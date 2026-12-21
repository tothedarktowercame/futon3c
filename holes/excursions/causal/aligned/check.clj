(ns check
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.set :as set]
            [clojure.string :as str])
  (:import [java.util.regex Pattern]))

(def allowed-kinds #{"fact" "computed" "verdict" "parameter"})
(def required-cover-ids
  #{:model-adapter/fresh-reading :model-adapter/live-field
    :model-adapter/beliefs-bounded :model-adapter/step-cost
    :model-adapter/boundary :model-adapter/outcome :model-adapter/ruled
    :ruled/a-residual-ids-nodup :ruled/b-nothing-preserves-state
    :ruled/c-no-attempt-on-operator-residual :ruled/d-exhausted-implies-attempt
    :ruled/e-return-implies-operator-return
    :live-field/field-publication-matches :live-field/admitted-unique
    :live-field/excluded-unique :live-field/admitted-excluded-disjoint
    :live-field/complete-published-field :live-field/exclusions-typed
    :live-field/selected-published :live-field/selected-admitted
    :live-field/selected-source-pinned :live-field/reading-from-selected-source
    :live-field/observation-from-selected-source :live-field/demonstration-names-field
    :property/p1-independent-judgment :property/p2-fuel
    :property/p3-split-preserves-belief :property/p4-stale-reading-refused
    :property/p5-operator-residual-returns :property/p6-live-field
    :run/respects-terminal-outcome :requirements/q2 :a0/trial-record-valid
    :join/model-record-represents-trial})

(defn read-json [path] (json/parse-string (slurp path) true))
(defn read-edn [path] (edn/read-string (slurp path)))
(defn fail! [message data] (throw (ex-info message data)))

(defn check-variables! [model levels]
  (let [variables (:variables model)
        ids (map :id variables)
        duplicates (->> ids frequencies (keep (fn [[id n]] (when (> n 1) id))) vec)]
    (when (seq duplicates) (fail! (str "duplicate variable id: " (first duplicates)) {:duplicates duplicates}))
    (doseq [v variables]
      (when-not (seq (:id v)) (fail! "variable has no id" {:variable v}))
      (when-not (seq (:level v)) (fail! (str "variable has no level: " (:id v)) {:variable (:id v)}))
      (when-not (contains? levels (keyword (:level v)))
        (fail! (str "variable has unknown level: " (:id v) " " (:level v)) {:variable (:id v)}))
      (when-not (allowed-kinds (:kind v))
        (fail! (str "variable has invalid kind: " (:id v) " " (:kind v)) {:variable (:id v)}))
      (when-not (or (= "no Lean counterpart" (:lean v))
                    (and (map? (:lean v)) (seq (get-in v [:lean :file]))
                         (seq (get-in v [:lean :declaration]))))
        (fail! (str "variable has malformed Lean reference: " (:id v)) {:variable (:id v)}))
      (when (= "parameter" (:kind v))
        (when-not (seq (:declaring_authority v))
          (fail! (str "parameter has no declaring-authority: " (:id v)) {:variable (:id v)}))
        (when-not (seq (:authority_revision v))
          (fail! (str "parameter has no authority-revision: " (:id v)) {:variable (:id v)}))))
    (set ids)))

(defn check-adoption! [model adoption ids]
  (let [levels (set (:levels adoption))
        allowed (set (map vec (:allowed-cross-level adoption)))
        by-id (into {} (map (juxt :id #(keyword (:level %))) (:variables model)))]
    (when-not (= #{:full-war-machine :lifecycle-on-a0 :generic-only}
                 (set/intersection (set (keys (:profiles adoption)))
                                   #{:full-war-machine :lifecycle-on-a0 :generic-only}))
      (fail! "adoption-order is missing a required named profile" {}))
    (doseq [{:keys [from to]} (:arrows model)]
      (when-not (ids from) (fail! (str "arrow has unknown source: " from) {:from from :to to}))
      (when-not (ids to) (fail! (str "arrow has unknown target: " to) {:from from :to to}))
      (let [edge [(by-id from) (by-id to)]]
        (when (and (not= (first edge) (second edge)) (not (allowed edge)))
          (fail! (str "cross-level arrow not allowed: " from " (" (name (first edge)) ") -> "
                      to " (" (name (second edge)) ")") {:from from :to to :levels edge}))))
    levels))

(defn check-cover! [cover ids]
  (let [entries (:required cover)
        by-id (into {} (map (juxt :id identity)) entries)
        missing (sort (set/difference required-cover-ids (set (keys by-id))))]
    (when (seq missing) (fail! (str "Lean clause missing from lean-cover: " (first missing)) {:missing missing}))
    (doseq [{:keys [id source declaration variables]} entries]
      (when-not (and id (seq source) (seq declaration) (seq variables))
        (fail! (str "malformed Lean cover entry: " id) {:entry id}))
      (doseq [v variables]
        (when-not (ids v)
          (fail! (str "lean-cover names unknown variable: " v " in " id) {:entry id :variable v}))))
    (doseq [{:keys [id fragment]} entries
            :when (= "ruled" (namespace id))]
      (when-not (seq fragment)
        (fail! (str "RuledClauses cover entry has no conjunct fragment: " id) {:entry id})))
    entries))

(defn check-source-roles! [roles]
  (let [xs (:roles roles) ids (map :id xs)]
    (when-not (= :diagramprover/source-roles-v1 (:schema roles))
      (fail! "malformed source-roles schema" {}))
    (doseq [r xs]
      (when-not (and (keyword? (:id r)) (keyword? (:status r)) (seq (:citation r)))
        (fail! (str "malformed source-role: " (or (:id r) "<missing-id>")) {:role r})))
    (when-not (= (count ids) (count (set ids))) (fail! "duplicate source-role id" {}))
    (count xs)))

(def declaration-re
  (fn [declaration]
    (re-pattern (str "(?m)^\\s*(?:def|theorem|structure|inductive|abbrev|class|noncomputable\\s+def)\\s+"
                     "(?:[A-Za-z0-9_'.]+\\.)?" (Pattern/quote declaration) "(?:\\s|\\{|\\(|:|$)"))))

(defn namespace-block [text namespace-name]
  (if-not namespace-name text
    (let [re (re-pattern (str "(?ms)^namespace\\s+" (Pattern/quote namespace-name)
                              "\\s*$\\n(.*?)^end\\s+" (Pattern/quote namespace-name) "\\s*$"))]
      (second (re-find re text)))))

(def next-declaration-re
  #"(?m)^\s*(?:def|theorem|structure|inductive|abbrev|class|noncomputable\s+def)\s+")

(defn declaration-block [text declaration]
  (let [m (re-matcher (declaration-re declaration) text)]
    (when (.find m)
      (let [start (.start m) tail (subs text (.end m)) next (re-matcher next-declaration-re tail)]
        (subs text start (if (.find next) (+ (.end m) (.start next)) (count text)))))))

(defn normalized [s] (some-> s (str/replace #"\s+" " ") str/trim))

(defn git-show [root revision file]
  (let [{:keys [exit out err]} (sh/sh "git" "-C" root "show" (str revision ":" file))]
    (when-not (zero? exit)
      (fail! (str "Lean source unavailable at recorded revision: " file) {:file file :detail (str/trim err)}))
    out))

(defn check-lean! [model cover mathlib-root]
  (when-not (.isDirectory (io/file mathlib-root ".git"))
    (fail! (str "not checked: mathlib4 absent: " mathlib-root) {:status :not-checked :reason :mathlib4-absent}))
  (let [revision (:mathlib4-revision cover)
        refs (concat (keep #(when (map? (:lean %)) (:lean %)) (:variables model))
                     (map #(select-keys % [:source :namespace :declaration :fragment]) (:required cover)))
        refs (distinct (map #(if (:file %) % {:file (:source %) :namespace (:namespace %)
                                              :declaration (:declaration %) :fragment (:fragment %)}) refs))]
    (when-not (re-matches #"[0-9a-f]{40}" (str revision))
      (fail! "lean-cover has no full mathlib4 revision" {:revision revision}))
    (doseq [{:keys [file namespace declaration fragment]} refs]
      (let [text (git-show mathlib-root revision file)
            scope (namespace-block text namespace)]
        (when (and namespace (nil? scope))
          (fail! (str "Lean namespace not found: " namespace " in " file)
                 {:file file :namespace namespace :revision revision}))
        (when-not (re-find (declaration-re declaration) scope)
          (fail! (str "Lean declaration not found: "
                      (when namespace (str namespace ".")) declaration " in " file)
                 {:file file :namespace namespace :declaration declaration :revision revision}))
        (when fragment
          (let [block (declaration-block scope declaration)]
            (when-not (str/includes? (normalized block) (normalized fragment))
              (fail! (str "Lean conjunct fragment not found in " declaration ": " fragment)
                     {:file file :declaration declaration :fragment fragment :revision revision}))))))
    {:revision revision :declarations (count refs)}))

(defn check-spec
  [{:keys [model-path adoption-path cover-path source-roles-path mathlib-root]
    :or {mathlib-root "/home/joe/code/mathlib4"}}]
  (let [model (read-json model-path)
        adoption (read-edn adoption-path)
        cover (read-edn cover-path)
        roles (read-edn source-roles-path)
        ids (check-variables! model (set (:levels adoption)))
        _ (check-adoption! model adoption ids)
        cover-entries (check-cover! cover ids)
        role-count (check-source-roles! roles)
        lean (check-lean! model cover mathlib-root)]
    {:status :ok :model (get-in model [:meta :model_id]) :variables (count ids)
     :arrows (count (:arrows model)) :cover-entries (count cover-entries)
     :source-roles role-count :lean lean}))

(defn -main [& args]
  (let [[model adoption cover roles mathlib] args]
    (when-not (every? some? [model adoption cover roles])
      (binding [*out* *err*]
        (println "usage: check.clj MODEL ADOPTION-ORDER LEAN-COVER SOURCE-ROLES [MATHLIB4]"))
      (System/exit 2))
    (try
      (let [result (check-spec {:model-path model :adoption-path adoption :cover-path cover
                                :source-roles-path roles
                                :mathlib-root (or mathlib "/home/joe/code/mathlib4")})]
        (println (format "MODEL SPEC OK: %s; %d variables, %d arrows, %d Lean clauses, %d source roles; %d Lean references at %s"
                         (:model result) (:variables result) (:arrows result)
                         (:cover-entries result) (:source-roles result)
                         (get-in result [:lean :declarations]) (get-in result [:lean :revision]))))
      (catch clojure.lang.ExceptionInfo e
        (binding [*out* *err*] (println "MODEL SPEC FAILED:" (.getMessage e)))
        (System/exit 1)))))

(when (= *file* (System/getProperty "babashka.file"))
  (apply -main *command-line-args*))
