#!/usr/bin/env bb
(require '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.pprint :as pprint]
         '[clojure.set :as set])

(def here (.getParentFile (io/file *file*)))
(def cases-file (io/file here "collaboration-benefit-cases-v1.edn"))
(def receipt-file (io/file here "collaboration-benefit-cases-receipt-v1.edn"))

(defn fail! [message data]
  (throw (ex-info message data)))

(defn party-result [obligations status-classes party]
  (let [present (set (keys party))
        missing-fields (set/difference (set obligations) present)
        by-class (fn [class]
                   (count (filter #(contains? (get status-classes class)
                                              (first (get party %)))
                                  obligations)))
        blockers (into (sorted-map)
                       (keep (fn [obligation]
                               (let [[status note] (get party obligation)]
                                 (when (contains? (:not-public-evidence status-classes) status)
                                   [obligation {:status status :note note}]))))
                       obligations)]
    (when (seq missing-fields)
      (fail! "party record omits certificate obligations"
             {:missing missing-fields :party party}))
    {:evidence-counts {:strong (by-class :strong)
                       :bounded (by-class :bounded)
                       :not-public-evidence (by-class :not-public-evidence)
                       :total (count obligations)}
     :publication-blockers blockers
     :mutual-certificate-side-complete? (empty? blockers)}))

(defn case-result [obligations status-classes [case-id case]]
  (let [parties (into (sorted-map)
                      (map (fn [[party-id party]]
                             [party-id (party-result obligations status-classes party)]))
                      (:parties case))
        complete? (every? :mutual-certificate-side-complete? (vals parties))]
    [case-id
     {:standing (:episode-standing case)
      :parties parties
      :mutual-benefit-certified? complete?
      :diagram-path (:path case)
      :source-count (count (:sources case))}]))

(defn assert-planted-control! [obligations status-classes]
  (try
    (party-result obligations status-classes
                  {:beneficiary [:operator-report "plant"]})
    (fail! "incomplete-certificate plant was accepted" {})
    (catch clojure.lang.ExceptionInfo e
      (when-not (= "party record omits certificate obligations" (.getMessage e))
        (throw e)))))

(let [spec (edn/read-string (slurp cases-file))
      obligations (:obligations spec)
      status-classes (:status-classes spec)
      _ (assert-planted-control! obligations status-classes)
      results (into (sorted-map)
                    (map #(case-result obligations status-classes %))
                    (:cases spec))
      receipt
      {:schema :futon.diagramprover/collaboration-benefit-cases-receipt-v1
       :generated-by "bb holes/labs/M-diagramprover/check_collaboration_benefit_cases.clj"
       :inputs "holes/labs/M-diagramprover/collaboration-benefit-cases-v1.edn"
       :formal-rule (get-in spec [:formal-rule :lean])
       :results results
       :checks {:all-certificate-obligations-present true
                :incomplete-plant-rejected true
                :collaborator-claims-have-publication-blockers
                (every? seq (map #(get-in results [% :parties (if (= % :rob-dallas) :rob :murch)
                                                        :publication-blockers])
                                 [:rob-dallas :murch-santa-fe]))
                :no-mutual-certificate-claimed (not-any? :mutual-benefit-certified? (vals results))}
       :interpretation
       "The matrix computes evidence completeness, not probability or magnitude of benefit. It prevents gratitude from becoming an unsupported claim on a collaborator's behalf."}
      pinned (edn/read-string (slurp receipt-file))]
  (when-not (every? true? (vals (:checks receipt)))
    (fail! "collaboration benefit checks failed" {:checks (:checks receipt)}))
  (when-not (= receipt pinned)
    (fail! "pinned collaboration benefit receipt is stale"
           {:computed receipt :pinned pinned}))
  (pprint/pprint receipt))
