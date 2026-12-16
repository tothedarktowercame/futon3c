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
        complete? (every? :mutual-certificate-side-complete? (vals parties))
        cascade (:capacity-cascade case)
        cascade-counts (frequencies (map :status cascade))]
    [case-id
     {:standing (:episode-standing case)
      :causal-benefits (vec (:causal-benefits case))
      :capacity-cascade {:edges (vec cascade)
                         :status-counts cascade-counts}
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

(defn validate-causal-benefit! [benefit]
  (when-not (and (= :participant-confirmed-causal-account (:standing benefit))
                 (= :action-enabling-benefit-not-yet-capability-gain (:formal-fit benefit))
                 (seq (:counterfactual benefit))
                 (seq (get-in benefit [:trigger :words])))
    (fail! "causal benefit lost its known-behaviour boundary" {:benefit benefit})))

(def cascade-statuses
  #{:reported :operator-report :operator-observed :participant-confirmed
    :repository-receipt :prospective})

(defn validate-capacity-cascade! [case-id cascade]
  (when-not (seq cascade)
    (fail! "capacity cascade is empty" {:case case-id}))
  (doseq [{:keys [from to status beneficiaries] :as edge} cascade]
    (when-not (and from to (contains? cascade-statuses status) (seq beneficiaries))
      (fail! "invalid capacity-cascade edge" {:case case-id :edge edge}))))

(defn validate-santa-paid-work-standing! [spec]
  (let [cascade (get-in spec [:cases :murch-santa-fe :capacity-cascade])
        paid (filter #(= :paid-joint-work (:to %)) cascade)]
    (when-not (= [{:from :santa-fe-information-exchange
                   :to :paid-joint-work
                   :status :prospective
                   :beneficiaries [:joe :murch]}]
                 (vec paid))
      (fail! "paid joint work is not a later prospective benefit" {:edges paid}))))

(defn validate-murch-attestation-edge! [spec]
  (let [edges (filter #(= :murch-self-assessed-ability-plus-5-percent (:to %))
                      (get-in spec [:cases :murch-santa-fe :capacity-cascade]))]
    (when-not (= [{:from :santa-fe-information-exchange
                   :to :murch-self-assessed-ability-plus-5-percent
                   :status :operator-report
                   :beneficiaries [:murch]}]
                 (vec edges))
      (fail! "Murch self-assessment is not bound to the Santa Fe exchange" {:edges edges}))))

(def rob-confirmation-note
  "Rob confirmed this in a live call with Joe on 2026-12-16")

(defn validate-rob-confirmation! [spec]
  (let [[status note] (get-in spec [:cases :rob-dallas :parties :rob
                                    :participant-confirmation])
        sources (get-in spec [:cases :rob-dallas :sources])
        source? (some #(and (= :operator-statement (:kind %))
                            (= "2026-12-16" (:at %))
                            (re-find #"transcribing live from a call with Rob" (:claim %)))
                      sources)]
    (when-not (and (= :participant-confirmed status)
                   (= rob-confirmation-note note)
                   source?)
      (fail! "Rob confirmation lost its live-transcription provenance boundary"
             {:status status :note note :source-present? (boolean source?)}))))

(defn assert-rob-confirmation-plants! [spec]
  (doseq [planted [(assoc-in spec [:cases :rob-dallas :parties :rob
                                   :participant-confirmation]
                              [:missing "confirmation pending"])
                   (assoc-in spec [:cases :rob-dallas :parties :rob
                                   :participant-confirmation]
                              [:participant-confirmed "Rob independently confirmed this in writing"])]]
    (try
      (validate-rob-confirmation! planted)
      (fail! "Rob confirmation provenance plant was accepted" {})
      (catch clojure.lang.ExceptionInfo e
        (when-not (= "Rob confirmation lost its live-transcription provenance boundary"
                     (.getMessage e))
          (throw e))))))

(let [spec (edn/read-string (slurp cases-file))
      obligations (:obligations spec)
      status-classes (:status-classes spec)
      _ (assert-planted-control! obligations status-classes)
      _ (doseq [benefit (mapcat :causal-benefits (vals (:cases spec)))]
          (validate-causal-benefit! benefit))
      _ (doseq [[case-id case] (:cases spec)]
          (validate-capacity-cascade! case-id (:capacity-cascade case)))
      _ (validate-santa-paid-work-standing! spec)
      _ (validate-murch-attestation-edge! spec)
      _ (try
          (validate-santa-paid-work-standing!
           (assoc-in spec [:cases :murch-santa-fe :capacity-cascade 3]
                     {:from :working-relationship-before-visit :to :paid-joint-work
                      :status :operator-observed :beneficiaries [:joe :murch]}))
          (fail! "paid-work causal collapse plant was accepted" {})
          (catch clojure.lang.ExceptionInfo e
            (when-not (= "paid joint work is not a later prospective benefit" (.getMessage e))
              (throw e))))
      _ (validate-rob-confirmation! spec)
      _ (assert-rob-confirmation-plants! spec)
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
                :known-action-benefit-preserved
                (= :action-enabling-benefit-not-yet-capability-gain
                   (get-in results [:murch-santa-fe :causal-benefits 0 :formal-fit]))
                :realised-and-prospective-links-distinguished
                (every? #(and (pos? (reduce + 0 (vals (dissoc (get-in results [% :capacity-cascade :status-counts])
                                                               :prospective))))
                               (pos? (get-in results [% :capacity-cascade :status-counts :prospective] 0)))
                        [:rob-dallas :murch-santa-fe])
                :paid-joint-work-is-later-and-prospective true
                :paid-work-causal-collapse-plant-rejected true
                :murch-attestation-is-an-explicit-operator-reported-edge true
                :rob-live-transcription-confirmation-preserved true
                :rob-confirmation-reversion-and-generalisation-plants-rejected true
                :collaborator-claims-have-publication-blockers
                (every? seq (map #(get-in results [% :parties (if (= % :rob-dallas) :rob :murch)
                                                        :publication-blockers])
                                 [:rob-dallas :murch-santa-fe]))
                :no-mutual-certificate-claimed (not-any? :mutual-benefit-certified? (vals results))}
       :interpretation
       "The matrix computes evidence completeness, not probability or magnitude of benefit. It prevents gratitude from becoming an unsupported claim on a collaborator's behalf."}
      write? (some #{"--write"} *command-line-args*)
      pinned (when-not write? (edn/read-string (slurp receipt-file)))]
  (when-not (every? true? (vals (:checks receipt)))
    (fail! "collaboration benefit checks failed" {:checks (:checks receipt)}))
  (when write?
    (spit receipt-file (with-out-str (pprint/pprint receipt))))
  (when (and (not write?) (not= receipt pinned))
    (fail! "pinned collaboration benefit receipt is stale"
           {:computed receipt :pinned pinned}))
  (pprint/pprint receipt))
