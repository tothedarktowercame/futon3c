(ns futon3c.diagramprover.diagnostic-record
  "Native EDN WM diagnostic records. Shape checks and evidence lookups are
  separate; neither evaluates a Lean prediction or certifies a producer."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str])
  (:import [java.io IOException PushbackReader StringReader]
           [java.security MessageDigest]
           [java.util HexFormat]))

(def schema :diagramprover/diagnostic-record-v1)

(def ^:private required-fields
  [:schema :element :runs :observed :predicted :comparator :class
   :diagnostic-version :axolotl])

(defn- refusal [field reason] {:field field :reason reason})
(defn- result [refusals]
  (if (seq refusals) {:ok false :refusals (vec refusals)} {:ok true}))
(defn- present? [m k] (and (map? m) (contains? m k) (some? (get m k))))
(defn- text? [x] (and (string? x) (not (str/blank? x))))
(defn- label? [x] (or (keyword? x) (symbol? x) (text? x)))
(defn- hex? [pattern x] (and (string? x) (boolean (re-matches pattern x))))
(defn- revision? [x] (hex? #"[0-9a-f]{40}" x))
(defn- sha256? [x] (hex? #"[0-9a-f]{64}" x))
(defn- exact? [x] (or (integer? x) (ratio? x)))
(defn- repo-path? [x]
  (and (text? x) (not (re-find #"[\\:\x00]" x))
       (not-any? #{"" "." ".."} (str/split x #"/" -1))))
(defn- slot? [x] (and (integer? x) (not (neg? x))))

(defn- read-one-edn [s]
  (with-open [r (PushbackReader. (StringReader. s))]
    (let [eof (Object.)
          opts {:eof eof}
          x (edn/read opts r)]
      (when (or (identical? eof x) (not (identical? eof (edn/read opts r))))
        (throw (ex-info "Expected one EDN form" {})))
      x)))

(defn- round-trips? [x]
  (try (= x (read-one-edn (binding [*print-length* nil *print-level* nil
                                   *print-meta* false *print-namespace-maps* false
                                   *print-readably* true *print-dup* false]
                            (pr-str x))))
       (catch Exception _ false)))

(defn- element-reason [{:keys [kind revision path declaration limit value]
                        :obligation/keys [id] :as element}]
  (cond
    (not (#{:lean :manifest :lock} kind)) :invalid-kind
    (not (present? element :revision)) :missing-revision
    (not (revision? revision)) :invalid-revision
    (not (repo-path? path)) :invalid-path
    (= :lean kind) (when-not (and (text? declaration)
                                  (re-matches #"[\p{L}_][\p{L}\p{N}_'.!?]*" declaration))
                     :invalid-declaration)
    (= :manifest kind) (when-not (qualified-keyword? id) :invalid-obligation-id)
    :else (when-not (and (label? limit) (some? value)) :invalid-limit)))

(defn- run-reason [{:keys [run-id click-id slot record-path record-sha256
                           producer-revision] :as run}]
  (cond
    (not (text? run-id)) :invalid-run-id
    (and (contains? run :click-id) (not (text? click-id))) :invalid-click-id
    (and (contains? run :slot) (not (slot? slot))) :invalid-slot
    (not (and (text? record-path) (not (str/includes? record-path "\u0000")))) :invalid-record-path
    (not (sha256? record-sha256)) :invalid-record-sha256
    ;; Historical runner exports can identify the actual loaded source even
    ;; when they do not identify a producer's Git HEAD.
    (not (or (revision? producer-revision)
             (and (= :loaded-source (:kind producer-revision))
                  (sha256? (:sha256 producer-revision))))) :invalid-producer-revision))

(defn- segment? [x] (or (slot? x) (keyword? x) (text? x)))
(defn- typed-value? [{:keys [type value] :as x}]
  (and (map? x) (contains? x :value)
       (case type
         :boolean (boolean? value)
         :integer (integer? value)
         :rational (exact? value)
         :keyword (keyword? value)
         :string (string? value)
         :edn true
         false)))
(defn- observed-reason [{:keys [status reason index units locator] :as x}]
  (case status
    :not-retained (cond
                    (not (label? reason)) :missing-reason
                    (not= #{:status :reason} (set (keys x))) :not-retained-has-payload)
    :known (cond
             (not (typed-value? x)) :invalid-typed-value
             (not (and (vector? index) (every? segment? index))) :invalid-index
             (not (label? units)) :invalid-units
             (not (and (vector? locator) (qualified-keyword? (first locator))
                       (every? segment? locator))) :invalid-qualified-locator)
    :invalid-status))

(defn- enclosure? [{:keys [lower upper]}]
  (and (exact? lower) (exact? upper) (<= lower upper)))
(defn- predicted? [{:keys [kind units rule reason disposition] :as p}]
  (case kind
    :value (and (typed-value? p) (label? units))
    :bound (and (enclosure? p) (label? units))
    :invariant (label? rule)
    :permitted-disposition (#{:refusal :abstention} disposition)
    :unavailable (label? reason)
    false))
(defn- comparator? [{:keys [kind rule] :as c}]
  (and (label? rule)
       (case kind
         :exact (not-any? #(contains? c %) [:epsilon :delta :cap])
         :within-epsilon (and (every? #(and (exact? %) (not (neg? %)))
                                      (map c (filter #(contains? c %) [:epsilon :delta :cap])))
                              (contains? c :epsilon))
         false)))
(defn- disagreement? [{:keys [kind value units reason observed predicted] :as d}]
  (case kind
    :agreement true
    :mismatch (and (typed-value? observed) (typed-value? predicted)
                   (not= (:value observed) (:value predicted)))
    :exact-difference (and (exact? value) (label? units))
    :enclosure (and (enclosure? d) (label? units))
    :unavailable (and (label? reason) (= #{:kind :reason} (set (keys d))))
    false))
(defn- straddles? [{:keys [lower upper]} epsilon]
  ;; Signed observed-minus-predicted enclosure. Both an acceptable outcome
  ;; (inside the closed tolerance band) and a violation must be possible.
  (let [negative-epsilon (-' epsilon)]
    (and (<= lower epsilon) (>= upper negative-epsilon)
         (or (< lower negative-epsilon) (> upper epsilon)))))
(defn- outcome [{:keys [kind value lower upper] :as disagreement} comparator]
  (let [epsilon (if (= :exact (:kind comparator)) 0 (:epsilon comparator))]
    (case kind
      :agreement :agrees
      :mismatch :disagrees
      :exact-difference (if (<= (-' epsilon) value epsilon) :agrees :disagrees)
      :enclosure (cond
                   (straddles? disagreement epsilon) :indeterminate
                   (<= (-' epsilon) lower upper epsilon) :agrees
                   :else :disagrees)
      nil)))

(defn- diagnostic-version? [{:keys [reader-revision rule-revision]}]
  (and (revision? reader-revision) (revision? rule-revision)))
(defn- axolotl? [{:keys [status producer reference gap-id] :as a}]
  (and (qualified-symbol? producer)
       (case status
         :checked (and (label? reference) (not (contains? a :gap-id)))
         :gap (and (qualified-keyword? gap-id) (= "gap" (namespace gap-id))
                   (not (contains? a :reference)))
         false)))

(defn- class-refusals [{:keys [class class-sub-kind observed predicted disagreement
                               comparator independent-standard] :as record}]
  (let [unretained? (= :not-retained (:status observed))
        unavailable? (= :unavailable (:kind disagreement))
        has-disagreement? (contains? record :disagreement)
        decision (when (and (comparator? comparator) (disagreement? disagreement))
                   (outcome disagreement comparator))]
    (cond-> []
      (and (present? record :class)
           (not (#{:missing-evidence :code-not-conforming :numerically-indeterminate
                   :conforming-objectionable} class)))
      (conj (refusal :class :invalid-class))
      (and unretained? (present? record :class) (not= :missing-evidence class))
      (conj (refusal :class :not-retained-requires-missing-evidence))
      (and (= :missing-evidence class) (not unretained?)
           (not= :unavailable (:kind predicted)))
      (conj (refusal :class :missing-evidence-requires-absent-input))
      (and (or unretained? (= :missing-evidence class)) has-disagreement? (not unavailable?))
      (conj (refusal :disagreement :missing-evidence-cannot-compare))
      (and (not has-disagreement?) (not= :missing-evidence class) (not unretained?))
      (conj (refusal :disagreement :missing))
      (and (= :code-not-conforming class)
           (not (#{:design-departs :implementation-quirk} class-sub-kind)))
      (conj (refusal :class-sub-kind :missing-or-invalid))
      (and (= :conforming-objectionable class) (not (label? independent-standard)))
      (conj (refusal :independent-standard :missing-or-invalid))
      (and (= :conforming-objectionable class) decision (not= :agrees decision))
      (conj (refusal :class :requires-agreement))
      (and (= :code-not-conforming class) decision (not= :disagrees decision))
      (conj (refusal :class :requires-disagreement))
      (and (#{:code-not-conforming :conforming-objectionable :numerically-indeterminate} class)
           (or unavailable? (= :unavailable (:kind predicted))))
      (conj (refusal :class :requires-comparison))
      (and (= :mismatch (:kind disagreement)) (= :within-epsilon (:kind comparator)))
      (conj (refusal :disagreement :discrete-mismatch-requires-exact-comparator))
      (and (= :numerically-indeterminate class) (comparator? comparator)
           (not= :within-epsilon (:kind comparator)))
      (conj (refusal :comparator :indeterminate-requires-numeric-tolerance))
      (and (= :numerically-indeterminate class) (= :within-epsilon (:kind comparator))
           (comparator? comparator)
           (not (and (= :enclosure (:kind disagreement)) (enclosure? disagreement)
                     (straddles? disagreement (:epsilon comparator)))))
      (conj (refusal :disagreement :does-not-straddle-decision)))))

(defn validate
  "Pure shape checks. Returns {:ok true} or {:ok false :refusals [...]};
  nested run errors use [:runs index]. Missing evidence may omit disagreement,
  but never the comparator, prediction status, or explicit Axolotl status."
  [record]
  (if-not (map? record)
    (result [(refusal :record :not-a-map)])
    (let [{:keys [runs]} record
          checks [[:schema #(when-not (= schema %) :invalid-schema)]
                  [:element element-reason]
                  [:runs #(when-not (and (vector? %) (seq %)) :expected-nonempty-vector)]
                  [:observed observed-reason]
                  [:predicted #(when-not (predicted? %) :invalid-prediction)]
                  [:comparator #(when-not (comparator? %) :invalid-comparator)]
                  [:diagnostic-version #(when-not (diagnostic-version? %) :invalid-revision)]
                  [:axolotl #(when-not (axolotl? %) :invalid-axolotl-status)]]]
      (result
       (concat (for [field required-fields :when (not (present? record field))]
                 (refusal field :missing))
               (for [[field check] checks :when (present? record field)
                     :let [reason (check (get record field))] :when reason]
                 (refusal field reason))
               (when (vector? runs)
                 (keep-indexed (fn [i run]
                                 (when-let [reason (run-reason run)]
                                   (refusal [:runs i] reason)))
                               runs))
               (when (and (contains? record :disagreement)
                          (not (disagreement? (:disagreement record))))
                 [(refusal :disagreement :invalid-disagreement)])
               (class-refusals record)
               (when-not (round-trips? record) [(refusal :record :not-lossless-edn)]))))))

(defn- git-blob [repo revision path]
  (when (and repo (.isDirectory (io/file repo)))
    (let [git (fn [& args]
                (let [r (apply shell/sh "git" "-C" (str repo) args)]
                  (when (zero? (:exit r)) (:out r))))
          object (str revision ":" path)]
      (when (and (= "commit\n" (git "cat-file" "-t" revision))
                 (= "blob\n" (git "cat-file" "-t" object)))
        (git "show" object)))))

(defn- lean-decl? [source declaration]
  ;; A source check, not elaboration. Strip line comments, strings and nested
  ;; block comments before looking for the exact written declaration name.
  (let [tokens (re-matcher #"\n|/-|-/|--|\\.|\"|[^\n/\-\\\"]+|." source)
        code (StringBuilder.)]
    (loop [depth 0, mode :code]
      (if-let [token (re-find tokens)]
        (cond
          (= "\n" token) (do (.append code \newline)
                              (recur depth (if (= mode :line) :code mode)))
          (= mode :line) (recur depth mode)
          (= mode :string) (recur depth (if (= "\"" token) :code mode))
          (= "/-" token) (do (.append code \space) (recur (inc depth) :code))
          (pos? depth) (recur (if (= "-/" token) (dec depth) depth) :code)
          (= "--" token) (recur 0 :line)
          (= "\"" token) (do (.append code \space) (recur 0 :string))
          :else (do (.append code ^String token) (recur depth mode)))
        (let [signature #"(?m)^\h*(?:(?:private|protected|noncomputable|partial|unsafe)\h+)*(?:theorem|lemma|def|abbrev|opaque|axiom|structure|inductive|class)\s+([\p{L}_][\p{L}\p{N}_'.!?]*)"]
          (boolean (some #(= declaration (second %)) (re-seq signature (str code)))))))))

(defn- sha256-file [file]
  (let [digest (MessageDigest/getInstance "SHA-256")
        buffer (byte-array 8192)]
    (with-open [input (io/input-stream file)]
      (loop []
        (let [n (.read input buffer)]
          (when (pos? n)
            (.update digest buffer 0 n)
            (recur)))))
    (.formatHex (HexFormat/of) (.digest digest))))

(defn- resolve-element [{:keys [kind revision path declaration] :obligation/keys [id]}
                        {:keys [mathlib4 futon2]}]
  (try
    (if-let [source (git-blob (if (= :lean kind) mathlib4 futon2) revision path)]
      (case kind
        :lean (when-not (lean-decl? source declaration) :declaration-not-found)
        :manifest (try
                    (let [obligations (:obligations (read-one-edn source))]
                      (cond
                        (not (vector? obligations)) :invalid-manifest
                        (not-any? #(= id (:obligation/id %)) obligations) :obligation-not-found))
                    (catch Exception _ :invalid-manifest))
        :lock nil)
      :unresolved-revision-or-path)
    (catch IOException _ :authority-io-error)))

(defn- resolve-run [{:keys [record-path record-sha256]} run-root]
  (try
    (let [path (io/file record-path)
          file (cond (.isAbsolute path) path
                     run-root (io/file run-root record-path))]
      (cond
        (nil? file) :missing-run-root
        (not (.isFile file)) :record-not-found
        (not= record-sha256 (sha256-file file)) :record-sha256-mismatch))
    (catch IOException _ :record-io-error)))

(defn resolve-refs
  "After validate, check pinned source blobs and hash actual run files.
  Authorities: {:mathlib4 <repo> :futon2 <repo> :run-root <dir for relative paths>}.
  Lean names are names as written at their declaration site, not elaborated names.
  For LOCK checks only the pinned note exists; no parsing of prose/value claims."
  [record authorities]
  (let [shape (validate record)]
    (if-not (:ok shape)
      shape
      (result (concat (when-let [reason (resolve-element (:element record) authorities)]
                        [(refusal :element reason)])
                      (keep-indexed (fn [i run]
                                      (when-let [reason (resolve-run run (:run-root authorities))]
                                        (refusal [:runs i :record-sha256] reason)))
                                    (:runs record)))))))
