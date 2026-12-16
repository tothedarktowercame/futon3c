(ns futon3c.giraffe.status-contradictions
  "Typed contradictions between an item's pinned status metadata and the
  pinned status metadata of parents it names.  These observations do not
  alter lifecycle state, readiness, order, or field membership.

  Persistence: each item's comparison is stored in the Giraffe root's
  content-addressed object store under a key made of the rule version, the
  item's source pin and the pins of the parents it names.  A run looks the
  key up first and computes only on a miss, so a parent's edit recomputes
  that parent's children and nothing else.  A stored entry is served only
  when its object hashes to its recorded digest and it carries the key
  asked for; anything else is a miss."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [futon3c.giraffe.missions :as missions]
            [futon3c.giraffe.run-data :as run-data])
  (:import (java.security MessageDigest)))

(def ^:private store-kind "futon3c.giraffe.status-contradictions/comparison")

(defn rule-version
  "Bumped whenever the comparison rules below change. It is part of every
  stored key, so a bump invalidates the whole stored corpus exactly once."
  []
  1)

(defonce ^:private source-cache (atom {}))

;; Process-local front for the store: within one process a repeated key is
;; not recomputed.  A fresh process starts empty and is served by the store.
(defonce ^:private comparison-cache (atom {}))

(defn clear-cache!
  "Test/maintenance seam. Empties the process-local front only; the object
  store keeps its entries."
  []
  (reset! source-cache {})
  (reset! comparison-cache {}))

(defn- sha256 [f]
  (let [digest (MessageDigest/getInstance "SHA-256")]
    (with-open [in (io/input-stream f)]
      (let [buf (byte-array 8192)]
        (loop []
          (let [n (.read in buf)]
            (when (pos? n)
              (.update digest buf 0 n)
              (recur))))))
    (format "%064x" (BigInteger. 1 (.digest digest)))))

(defn- quoted-line [lines pred]
  (first (keep-indexed (fn [i line]
                         (when (pred line) {:line (inc i) :quote line}))
                       lines)))

(defn- status-line [lines]
  (quoted-line lines #(re-find #"(?i)^\s*(?:\*\*)?Status:?\*{0,2}\s*" %)))

(defn- status-text [line]
  (some-> line :quote
          (str/replace #"(?i)^\s*(?:\*\*)?Status:?\*{0,2}\s*" "")
          str/trim))

(defn- status-token [text]
  (some->> text
           (re-find #"(?i)\b(READY-TO-CLOSE|NOT-YET-IMPLEMENTED|IN-PROGRESS|CLOSED|DONE|COMPLETE|CANCELLED|SUPERSEDED|OPEN|IDENTIFY|MAP|DERIVE|ARGUE|VERIFY|INSTANTIATE|SCOPED|READY|ACTIVE|PARTIAL)\b")
           second str/upper-case))

(defn- closed-status? [line]
  (contains? #{:completed :cancelled}
             (missions/status->group (status-text line))))

(defn- open-status? [line]
  (contains? #{:started :unstarted :backlog}
             (missions/status->group (status-text line))))

(defn- parent-refs [lines]
  (vec
   (keep (fn [[i line]]
           ;; Exact metadata fields only. "Parent audit", "Parent excursion"
           ;; and "Parents/links" describe related work, not lifecycle
           ;; ownership. The first item id is the field's value; later ids on
           ;; the same line may belong to a following metadata field.
           (when (re-find #"(?i)^\s*\*\*Parent(?: mission)?\s*:" line)
             (when-let [[_ id]
                        (re-find #"\b([MET]-[A-Za-z0-9][A-Za-z0-9._-]*)" line)]
               {:id (keyword (str/replace id #"\.md$" ""))
                :line (inc i) :quote line})))
         (map-indexed vector lines))))

(defn- header-claims [lines]
  (vec
   (keep-indexed
    (fn [i line]
      (when-let [[_ claimed]
                 (re-find #"(?i)\bparent(?: mission)? status\s+`?([A-Z][A-Z-]*)`?" line)]
        {:status (str/upper-case claimed) :line (inc i) :quote line}))
    ;; Metadata is above the first section. Do not treat later prose as a
    ;; header claim merely because it discusses a parent's history.
    (take-while #(not (re-find #"^\s*##\s" %)) lines))))

(defn- carry-forward? [lines]
  (boolean
   (some #(re-find #"(?i)\b(?:items?\s+(?:moved|carried)|carry-forward).*\bclosed\b" %)
         (take-while #(not (re-find #"^\s*##\s" %)) lines))))

(defn- read-pinned [{:keys [path] expected :sha256 :as pin}]
  (when (and (string? path) (string? expected))
    (if (contains? @source-cache pin)
      (get @source-cache pin)
      (let [f (io/file path)
            parsed (when (and (.isFile f) (= expected (sha256 f)))
                     (let [lines (str/split-lines (slurp f))]
                       {:pin (select-keys pin [:path :sha256])
                        :status (status-line lines)
                        :parents (parent-refs lines)
                        :claims (header-claims lines)
                        :carry-forward? (carry-forward? lines)}))]
        (swap! source-cache assoc pin parsed)
        parsed))))

(defn- cited [parsed line]
  (when parsed
    (merge {:source-pin (:pin parsed)} line)))

(defn- parent-items
  "The items a parsed item names as parents: [{:ref :item}], no parent read."
  [parsed items-by-id]
  (mapv (fn [ref] {:ref ref :item (get items-by-id (:id ref))})
        (:parents parsed)))

(defn comparison-key
  "Rule version, the item's id and source pin, and each named parent's id
  and source pin. Any edit to the item, to a parent it names, or to the
  rule changes this key."
  [item parent-items]
  [(rule-version) (:id item) (:source-pin item)
   (mapv (fn [{:keys [ref item]}] [(:id ref) (:source-pin item)]) parent-items)])

(defn- stored-result
  "Serve a stored comparison only when the object hashes to the digest the
  key row recorded and the entry carries the key asked for."
  [root key-string]
  (when-let [{:keys [sha bytes]} (run-data/keyed-object root store-kind key-string)]
    (when (= sha (run-data/sha256-bytes bytes))
      (let [entry (try (edn/read-string (String. ^bytes bytes "UTF-8"))
                       (catch Exception _ nil))]
        (when (and (map? entry) (= key-string (:key entry)) (contains? entry :result)
                   (vector? (:result entry)))
          (:result entry))))))

(defn- store-result! [conn key-string result]
  (let [bytes (.getBytes ^String (run-data/canonical-edn {:key key-string :result result})
                         "UTF-8")]
    (run-data/put-keyed-object! conn store-kind key-string
                                (run-data/sha256-bytes bytes) bytes)))

(defn- compute-comparison [item parsed parent-data]
  (let [own-status (:status parsed)
            absent (when (and parsed (nil? own-status))
                     [{:kind :status-absent
                       :item {:source-pin (:pin parsed) :line nil :quote nil}
                       :parent nil}])
            open-under
            (when (and (open-status? own-status) (not (:carry-forward? parsed)))
              (for [{:keys [ref parsed]} parent-data
                    :when (closed-status? (:status parsed))]
                {:kind :open-under-closed-parent
                 :item (cited (read-pinned (:source-pin item)) own-status)
                 :parent (assoc (cited parsed (:status parsed)) :id (:id ref))
                 :parent-reference (cited (read-pinned (:source-pin item)) ref)}))
            claim-contradictions
            (for [claim (:claims parsed)
                  {:keys [ref parsed]} parent-data
                  :let [actual (status-token (status-text (:status parsed)))]
                  :when (and actual (not= (:status claim) actual))]
              {:kind :header-claim-contradicted
               :item (assoc (cited (read-pinned (:source-pin item))
                                   (select-keys claim [:line :quote]))
                            :claimed-status (:status claim))
               :parent (assoc (cited parsed (:status parsed))
                              :id (:id ref) :actual-status actual)
               :parent-reference (cited (read-pinned (:source-pin item)) ref)})
        result (vec (concat absent open-under claim-contradictions))]
    result))

(defn- with-parent-parses
  "Read the parents' pinned sources; done only when computing."
  [parent-data]
  (mapv (fn [data] (assoc data :parsed (some-> data :item :source-pin read-pinned)))
        parent-data))

(defn- compare-item
  "Comparison for ITEM. Order: process front, object store, compute. A
  computation is recorded (item id) in the atom COMPUTED."
  [item items-by-id root conn computed]
  (let [parsed (read-pinned (:source-pin item))
        parent-data (parent-items parsed items-by-id)
        key-string (pr-str (comparison-key item parent-data))
        front (find @comparison-cache key-string)
        stored (when-not front (stored-result root key-string))
        result (or (when front (val front))
                   stored
                   (let [r (compute-comparison
                            item parsed (with-parent-parses parent-data))]
                     (when conn (store-result! conn key-string r))
                     (swap! comparison-cache assoc key-string r)
                     (swap! computed conj (:id item))
                     r))]
    result))

(defn- store-connection
  "Writable connection to the root's object store, or nil when STORE? is
  false. Reads do not need a shared connection: stored-result opens its own
  read-only connection. Keeping the read connection out of compare-item also
  prevents a computed cache miss from being written during a read-only probe."
  [root store?]
  (cond
    (and store? run-data/*object-connection*) [run-data/*object-connection* false]
    (nil? root) [nil false]
    store? [(run-data/connect-objects root true) true]
    :else [nil false]))

(defn annotate-input
  "Attach :status-contradictions to every item. All reads verify source pins;
  a mismatched/unreadable pin produces no claim from mutable bytes.

  OPTS {:root :store? :computed}: with :root, comparisons are looked up in
  that Giraffe root's object store and, when :store? is true, misses are
  stored there. COMPUTED is an atom that collects the id of every item whose
  comparison was actually computed in this call (a hit records nothing)."
  ([input] (annotate-input input {}))
  ([input {:keys [root store? computed] :or {computed (atom [])}}]
   (let [[conn own?] (store-connection root store?)
         items-by-id (into {} (map (juxt :id identity)) (:items input))]
     (try
       (update input :items
               (fn [items]
                 (mapv #(assoc % :status-contradictions
                               (compare-item % items-by-id root conn computed))
                       items)))
       (finally
         (when (and own? conn) (.close ^java.sql.Connection conn)))))))
