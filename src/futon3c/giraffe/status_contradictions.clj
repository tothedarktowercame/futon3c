(ns futon3c.giraffe.status-contradictions
  "Typed contradictions between an item's pinned status metadata and the
  pinned status metadata of parents it names.  These observations do not
  alter lifecycle state, readiness, order, or field membership."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [futon3c.giraffe.missions :as missions])
  (:import (java.security MessageDigest)))

(defonce ^:private source-cache (atom {}))
(defonce ^:private comparison-cache (atom {}))

(defn clear-cache!
  "Test/maintenance seam. Normal runs retain pin-keyed parses and comparisons."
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

(defn- compare-item [item items-by-id]
  (let [parsed (read-pinned (:source-pin item))
        parent-data (mapv (fn [ref]
                            (let [parent (get items-by-id (:id ref))]
                              {:ref ref :item parent
                               :parsed (some-> parent :source-pin read-pinned)}))
                          (:parents parsed))
        cache-key [(:id item) (:source-pin item)
                   (mapv (fn [{:keys [ref item]}]
                           [(:id ref) (:source-pin item)]) parent-data)]]
    (if (contains? @comparison-cache cache-key)
      (get @comparison-cache cache-key)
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
        (swap! comparison-cache assoc cache-key result)
        result))))

(defn annotate-input
  "Attach :status-contradictions to every item. All reads verify source pins;
  a mismatched/unreadable pin produces no claim from mutable bytes."
  [input]
  (let [items-by-id (into {} (map (juxt :id identity)) (:items input))]
    (update input :items
            (fn [items]
              (mapv #(assoc % :status-contradictions
                            (compare-item % items-by-id)) items)))))
