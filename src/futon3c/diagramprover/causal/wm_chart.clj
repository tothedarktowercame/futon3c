;; DEPRECATED 2026-12-21: reference reader for pre-layered War Machine records. It does not implement adoption A0–A5, lifecycle action semantics, or aligned verdict provenance. Do not extend it or treat its health states as evidence about the new machine. Nothing here is deleted.
(ns futon3c.diagramprover.causal.wm-chart
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(def not-recorded {:status "not-recorded"})

(def main-chain
  "Chronological click stages, unlike the causal DAG's topological order.
   Accounting follows implementation review; applications and their published
   prior follow accounting.  Selection-time next-choice inputs are not stages."
  [:started :wants-censused :selection-made :cascade-built
   :squares-answered :decisions-made :patch-reviewed
   :implementation-commit :want-accounting :applications-computed
   :prior-published])

(def main-chain-record-gaps #{:wants-censused})

(defn main-chain-depth
  "Return the contiguous prefix depth and any later evidence after its first gap."
  [chain present record-gaps]
  (let [effective (vec (remove record-gaps chain))
        first-missing (or (first (keep-indexed (fn [i stage]
                                                 (when-not (true? (get present stage)) i))
                                               effective))
                          (count effective))
        depth-stage (get effective (dec first-missing))
        later (->> (drop first-missing effective)
                   (filter #(true? (get present %)))
                   (mapv name))]
    {:depth {:stage (some-> depth-stage name)
             :index (.indexOf chain depth-stage)}
     :out-of-order-present later
     :record-gaps (mapv name (filter record-gaps chain))}))

(defn recorded-or [x] (if (some? x) x not-recorded))

(def certificate-families
  {:selection {:kind "receipt-only" :eligible :cascade-built
               :paths [[:decision :selection-certificate]]}
   :g {:kind "clojure-mirror" :eligible :cascade-built
       :paths [[:decision :g-certificate]
               [:want-selection :after-selection :entry :g-certificate]]}
   :application-order {:kind "clojure-mirror" :eligible :cascade-built
                       :paths [[:decision :application-order-certificate]]}
   :execution-journal {:kind "receipt-only" :eligible :cascade-built
                       :paths [[:answer-delivery :journal-certificate]]}
   :f-zero-history {:kind "clojure-mirror" :eligible :cascade-built
                    :paths [[:decision :f-certificate]]}
   :r20-apparatus {:kind "clojure-mirror" :eligible :started
                   :paths [[:apparatus-certificates]]}
   :construction-runtime {:kind "lean-checked" :eligible :implementation-commit
                          :paths [[:construction-runtime-certificate]]}
   :wm-profile {:kind "lean-checked" :eligible :implementation-commit
                :paths [[:wm-profile-certificate]]}})

(defn- canonical-certificate [record family]
  (or (get-in record [:certificates family])
      (get-in record [:certificates (name family)])))

(defn- first-path-value [record paths]
  (some (fn [path] (when-let [value (get-in record path)] [path value])) paths))

(defn- lean-exit [receipt]
  (or (get-in receipt [:checker :exit-status])
      (get-in receipt [:checker :exit-code])
      (get-in receipt [:result :exit-status])
      (get-in receipt [:result :exit-code])
      (:exit-status receipt)
      (:exit-code receipt)))

(defn- refused? [receipt]
  (or (= false (:certified? receipt))
      (contains? #{:refused "refused"} (:status receipt))))

(defn- r20-missing [receipt]
  (mapv #(select-keys % [:node :missing :reason])
        (filter #(= :not-recorded (:verdict %)) (:rows receipt))))

(defn certificate-summary
  "Prefer the canonical C5 block; otherwise report legacy per-family evidence."
  [record stage-presence]
  (into (sorted-map)
        (for [[family {:keys [kind eligible paths]}] certificate-families
              :let [eligible? (true? (get stage-presence eligible))
                    canonical (canonical-certificate record family)
                    [path legacy] (when-not canonical (first-path-value record paths))
                    receipt (or canonical legacy)
                    exit (when receipt (lean-exit receipt))
                    refused (and receipt (refused? receipt))
                    produced (cond (not eligible?) "absent"
                                   refused "refused"
                                   receipt "present"
                                   :else "absent")]]
          [(name family)
           {:kind (or (some-> (:kind canonical) name) kind)
            :eligibility (if eligible? "eligible" "not-eligible")
            :produced produced
            :refusal-detail (if (= family :r20-apparatus)
                              (r20-missing receipt)
                              (or (:reason receipt) not-recorded))
            :lean-executed (and (= "lean-checked" (or (some-> (:kind canonical) name) kind))
                                (integer? exit))
            :lean-result (if (integer? exit)
                           (if (zero? exit) "passed" (str "exit-" exit))
                           not-recorded)
            :evidence-path (or (get-in canonical [:artifact :path])
                               (:path canonical)
                               path
                               not-recorded)}])))

(defn prediction-score
  "Predictions are admissible only when their written timestamp precedes the run."
  [predictions started-at]
  (if (and (seq (:items predictions)) (string? (:written predictions))
           (string? started-at) (neg? (compare (:written predictions) started-at)))
    (mapv #(assoc (select-keys % [:id :predict]) :status "not-tested") (:items predictions))
    {:status "no-prior-prediction"}))

(defn terminal-record-files [dir]
  (->> (.listFiles (io/file dir))
       (filter #(re-matches #"tick-run-record-2026-12-(?:1[3-9]|2[0-9]).*\.edn" (.getName %)))
       (remove #(str/includes? (.getName %) ".learning."))
       (filter (fn [f] (str/includes? (slurp f) ":terminal-receipt")))
       vec))

(defn assert-row-count! [rows terminal-files]
  (when-not (= (count rows) (count terminal-files))
    (throw (ex-info "chart row count differs from terminal-run count"
                    {:rows (count rows) :terminal-runs (count terminal-files)})))
  rows)

(defn role-jobs [usage role]
  (filter #(= role (get-in % [:role :agent])) (:jobs usage)))

(defn job-cost [usage role wait-ms]
  (let [jobs (vec (role-jobs usage role))]
    {:jobs (count jobs)
     :input-tokens (if (seq jobs) (reduce + 0 (map #(or (:input-tokens %) 0) jobs)) not-recorded)
     :output-tokens (if (seq jobs) (reduce + 0 (map #(or (:output-tokens %) 0) jobs)) not-recorded)
     :total-tokens (if (seq jobs) (reduce + 0 (map #(or (:total-tokens %) 0) jobs)) not-recorded)
     :wall-ms (recorded-or wait-ms)}))

(defn pins [record mission-path]
  (let [chron (:registered-run/chronology record)
        identity (:effective-run-identity record)]
    {:futon2-commit (recorded-or (get-in chron [:source-revisions-before "futon2"]))
     :mission {:path (recorded-or mission-path)
               :sha256 (recorded-or (:mission-source-sha256 identity))}
     :pattern-library-revision
     (recorded-or (or (get-in chron [:source-revisions-before "futon3-pattern-library"])
                      (:pattern-library-digest chron)))
     :runner-load-identity
     (recorded-or (or (:runner-execution/provenance record)
                      (:runner-execution/identity record)))}))
