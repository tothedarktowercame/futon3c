#!/usr/bin/env bb
(require '[cheshire.core :as json]
         '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.pprint :as pprint]
         '[clojure.set :as set]
         '[futon3c.diagramprover.causal.dag :as dag]
         '[futon3c.diagramprover.causal.diagram :as diagram]
         '[futon3c.diagramprover.causal.identify :as identify])

(def here (.getParentFile (io/file *file*)))
(def spec-file (io/file here "pbloom-collaboration-causal-spec.json"))
(def receipt-file (io/file here "pbloom-collaboration-receipt-v1.edn"))
(def raw (json/parse-string (slurp spec-file) true))
(def model (dag/load-spec spec-file))

(defn fail! [message data]
  (throw (ex-info message data)))

(defn minimal-sets [sets]
  (filterv (fn [candidate]
             (not-any? (fn [other]
                         (and (not= candidate other)
                              (set/subset? other candidate)))
                       sets))
           sets))

(let [estimand (get-in raw [:meta :pbloom_estimand])
      treatment (keyword (:treatment estimand))
      outcome (keyword (:outcome estimand))
      identification (identify/identify model treatment outcome)
      adjustment-sets (:adjustment-sets identification)
      minimal (minimal-sets adjustment-sets)
      rendered (diagram/dag->diagram model)
      variables (set (keys (:variables model)))
      sensors (get-in raw [:measurement_layer :sensors])
      sensor-targets (set (map (comp keyword :observes) sensors))
      observed-statuses (set (map :status sensors))
      required-lean #{"DarkTower.BusinessModels.BenefitShape.Benefits"
                      "DarkTower.BusinessModels.Horizon.LastingBenefit"
                      "DarkTower.BusinessModels.Population.Capability"
                      "DarkTower.BusinessModels.CooperativeCascade.MutualBenefitCertificate"}
      lean-bindings (set (vals (get-in raw [:meta :lean_semantics])))]
  (when-not (= :backdoor (:method identification))
    (fail! "p(bloom) estimand did not identify by declared backdoor model"
           {:identification identification}))
  (when-not (some #{#{:C0}} minimal)
    (fail! "C0 is not a minimal adjustment set" {:minimal minimal}))
  (when-not (diagram/canonical? rendered)
    (fail! "causal graph did not render canonically" {}))
  (when-not (set/subset? sensor-targets variables)
    (fail! "measurement sensor targets unknown variable"
           {:unknown (set/difference sensor-targets variables)}))
  (when-not (set/subset? required-lean lean-bindings)
    (fail! "missing Lean semantic binding"
           {:missing (set/difference required-lean lean-bindings)}))
  (when-not (= "not-estimable-day-0" (:numeric_status estimand))
    (fail! "day-zero model must not claim a numerical estimate" {:estimand estimand}))
  (when-not (and (observed-statuses "absent")
                 (observed-statuses "incomplete"))
    (fail! "day-zero missing observations are not explicit"
           {:statuses observed-statuses}))
  (let [receipt
        {:schema :futon.diagramprover/pbloom-collaboration-receipt-v1
         :generated-by "bb -cp src holes/labs/M-diagramprover/check_pbloom_collaboration.clj"
         :spec "holes/labs/M-diagramprover/pbloom-collaboration-causal-spec.json"
         :query {:treatment treatment
                 :outcome outcome
                 :contrast (:contrast estimand)}
         :diagram {:variables (count variables)
                   :arrows (count (:arrows model))
                   :canonical true}
         :identification {:method (:method identification)
                          :minimal-adjustment-sets minimal
                          :meaning "The causal contrast is structurally identified if C0 is measured."}
         :lean-bindings (vec (sort lean-bindings))
         :day0 {:numeric-status (keyword (:numeric_status estimand))
                :known (get-in raw [:meta :day0_case :known])
                :unknown (get-in raw [:meta :day0_case :unknown])
                :refusal "No probability or p(bloom) delta is emitted without a counterfactual cohort and beneficiary capability observations."}
         :aggregation {:unit [:beneficiary :capability :horizon :harm]
                       :rule (get-in raw [:meta :pbloom_estimand :aggregation_rule])}}
        pinned (edn/read-string (slurp receipt-file))]
    (when-not (= receipt pinned)
      (fail! "pinned p(bloom) receipt is stale"
             {:computed receipt :pinned pinned}))
    (pprint/pprint receipt)))
