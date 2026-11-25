#!/usr/bin/env bb
;; R1 from the Cascade Live record log (M-cascade-live-causal; claude-14, 2026-11-25).
;;
;; The recompute function for scripts/cascade_records.py's log (claude-5, c4467fa1f): reads the
;; union of ~/storage/cascade-live/records/*.jsonl (de-duplicated by id, retractions dropped),
;; the versioned likelihood table A (records/A/A-<v>.json) and the prior, and computes each
;; benefit's slow belief with futon2.aif.r1-belief, the same code the War Machine runs (certified
;; against mathlib4 R1DeepTemporal / R1ArguedRecords; futon2 b389f2fe2, abf2c5fab).
;;
;; A record moves a benefit only through an A row for (its type, that benefit); a verified record
;; reads `seen-given-rung` (present) or its complement (polarity "absent"). Records with no A row
;; are listed under :no-channel and move nothing. Argued records through an A row are read by
;; Pearl's rule with their stated reliability (reading-channel); none exist in A-v1 yet.
;;
;; usage: bb scripts/r1_from_log.bb [benefit:B17 ...]   (default: every benefit with an A row)
(require '[babashka.classpath :as cp]
         '[babashka.process :as process]
         '[cheshire.core :as json]
         '[clojure.java.io :as io]
         '[clojure.string :as str])
(cp/add-classpath (str (System/getProperty "user.home") "/code/futon2/src"))
(require '[futon2.aif.r1-belief :as r1])

(def root (io/file (System/getProperty "user.home") "storage/cascade-live/records"))

(def records-py
  (str (System/getProperty "user.home") "/code/futon3c/scripts/cascade_records.py"))

(defn union
  "The ONE union: cascade_records.py `list` (de-duplicated by id, retractions dropped,
  ordered by event time). Not reimplemented here (claude-5 review of fa68dc16a, point 4)."
  []
  (let [{:keys [exit out err]} (process/shell {:out :string :err :string}
                                              "python3" records-py "--dir" (str root) "list")]
    (when-not (zero? exit)
      (throw (ex-info "cascade_records.py list failed" {:exit exit :err err})))
    (keep #(when-not (str/blank? %) (json/parse-string % true)) (str/split-lines out))))

(defn latest-A []
  ;; Numeric version order: A-v10 is later than A-v9 (claude-5 review, point 1).
  (let [fs (sort-by #(parse-long (second (re-matches #"A-v(\d+)\.json" (.getName %))))
                    (filter #(re-matches #"A-v\d+\.json" (.getName %))
                            (.listFiles (io/file root "A"))))]
    (json/parse-string (slurp (last fs)) true)))

(defn ratio [s] (let [[n d] (str/split (str s) #"/")] (if d (/ (parse-long n) (parse-long d)) (parse-long n))))

(defn prior-for [_benefit]
  (let [f (io/file root "prior.json")]
    (if (.exists f)
      (throw (ex-info "prior.json present but not yet read here; extend r1_from_log.bb" {}))
      (r1/uniform-belief))))

(defn row-for [A type benefit]
  (first (filter #(and (= type (:type %)) (= benefit (:benefit %))) (:rows A))))

(defn likelihood-of [row record]
  (let [seen (into {} (map (fn [[k v]] [(keyword (name k)) (ratio v)])) (:seen-given-rung row))
        absent? (= "absent" (:polarity record))]
    (when (= "argued" (:modality record))
      (throw (ex-info "argued record through an A row: read with r1/reading-channel (not in A-v1)"
                      {:id (:id record)})))
    (into {} (map (fn [k] [k {(:id record) (if absent? (- 1 (seen k)) (seen k))}])) r1/rungs)))

(defn r1-for [records A benefit]
  (let [about (filter #(some #{benefit} (get-in % [:roles :about])) records)
        moving (filter #(row-for A (:type %) benefit) about)
        A' (apply merge-with merge (map #(likelihood-of (row-for A (:type %) benefit) %) moving))
        belief (if (seq moving)
                 (r1/update-belief (prior-for benefit) A' (map :id moving))
                 (prior-for benefit))]
    {:benefit benefit :A-version (:version A)
     :belief (into (sorted-map) (map (fn [[k v]] [k (str v)])) belief)
     ;; :key is an optional label; fall back to the content id (claude-5 review, point 2).
     :moved-by (mapv #(or (:key %) (:id %)) moving)
     :no-channel (mapv #(or (:key %) (:id %)) (remove (set moving) about))}))

(let [records (union) A (latest-A)
      benefits (or (seq *command-line-args*) (distinct (map :benefit (:rows A))))]
  (println (json/generate-string (mapv #(r1-for records A %) benefits) {:pretty true})))
