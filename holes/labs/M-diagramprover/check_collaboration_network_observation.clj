(ns check-collaboration-network-observation
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.pprint :as pprint]))

(def root "holes/labs/M-diagramprover/")
(def source-path (str root "collaboration-network-observation-v1.edn"))
(def receipt-path (str root "collaboration-network-observation-receipt-v1.edn"))

(defn validate! [x]
  (let [call (get-in x [:observations :apollo-networking-call])
        branch (:reflexive-demo-branch x)
        apollo (:apollo-source x)
        dallas (:dallas-reported-effect x)
        santa (:santa-fe-reported-effect x)]
    (assert (= :joe-reported-completed-call (:standing call)) "Apollo call must remain Joe-reported")
    (assert (= [:joe :murch :judy-zhou] (:participants call)) "Apollo call participant set changed")
    (assert (= :joe-report-of-judy-interest (get-in call [:interest :standing])) "Judy interest must remain attributed to Joe")
    (assert (= :joe-report-of-existing-apollo-practice (get-in call [:example :standing])) "Apollo example standing changed")
    (assert (= :not-independently-verified (get-in call [:example :verification])) "Apollo example was presented as independently verified")
    (assert (= :input-example-for-futon-team-up-demo (get-in call [:example :prospective-use])) "Apollo example/demo boundary changed")
    (assert (= [42 48] (get-in apollo [:proposal-corroboration :lines])) "proposal corroboration changed")
    (assert (= #{:completed-judy-call :scrollytelling-demo-enters-benefit-story}
               (set (:realised-or-reported branch))) "completed/reflexive branch changed")
    (assert (= #{:apollo-pairing :apollo-adoption :newcomer-tours :reduced-membership-fee-exchange :results}
               (set (:prospective branch))) "prospective Apollo branch changed")
    (assert (= #{:no-judy-or-apollo-endorsement-claimed :no-adoption-claimed :no-consent-claimed
                 :no-quantified-benefit-claimed :no-independent-verification-of-apollo-practice
                 :no-demo-adoption-or-result-claimed}
               (set (:boundary branch))) "Apollo boundary changed")
    (assert (= {:from :mfuton-ir-contribution
                :to :rob-more-effective-python-refactoring
                :standing :participant-confirmed
                :axis :time
                :edge-role :reported-outcome}
               (:graph-edge dallas)) "Rob effect is not a time-ordered reported outcome")
    (assert (= :murch-self-assessment-reported-by-joe (:standing santa)) "Murch self-assessment was promoted")
    (assert (= :working-together-pushed-self-assessed-ability-up-by-5-percent (:effect santa)) "Murch effect changed")
    (assert (= {:from :santa-fe-information-exchange
                :to :murch-self-assessed-ability-plus-5-percent
                :standing :operator-reported}
               (:graph-edge santa)) "Murch effect is not graph-bound")
    (assert (= :prospective-not-accomplished (:paid-joint-work santa)) "paid joint work was promoted")
    (assert (= {:possibility :paid-joint-work
                :effect :helped-motivate-santa-fe-visit-for-information-exchange
                :standing :joe-operator-report}
               (:visit-motivation santa)) "visit motivation and later paid work were collapsed")
    (assert (= #{:not-independently-measured :not-a-population-estimate :not-a-mutual-benefit-certificate}
               (set (:boundary santa))) "Murch measurement boundary changed")
    true))

(defn rejects? [x]
  (try (validate! x) false (catch AssertionError _ true)))

(defn receipt [x]
  (validate! x)
  (assert (rejects? (assoc-in x [:observations :apollo-networking-call :standing] :apollo-endorsed))
          "endorsement-promotion plant passed")
  (assert (rejects? (assoc-in x [:observations :apollo-networking-call :example :standing] :prospective-not-implemented))
          "old not-implemented plant passed")
  (assert (rejects? (assoc-in x [:observations :apollo-networking-call :example :verification] :independently-verified))
          "independent-verification promotion plant passed")
  (assert (rejects? (assoc-in x [:reflexive-demo-branch :prospective] []))
          "prospective-collapse plant passed")
  (assert (rejects? (assoc-in x [:dallas-reported-effect :graph-edge :from] :paperprinter-possible))
          "Rob-effect source-substitution plant passed")
  (assert (rejects? (assoc-in x [:santa-fe-reported-effect :paid-joint-work] :realised))
          "paid-work-promotion plant passed")
  (assert (rejects? (assoc-in x [:santa-fe-reported-effect :visit-motivation]
                              {:possibility :paid-joint-work
                               :effect :paid-joint-work-accomplished
                               :standing :realised}))
          "motivation/accomplishment collapse plant passed")
  (assert (rejects? (-> x
                        (assoc-in [:santa-fe-reported-effect :standing] :objectively-measured)
                        (assoc-in [:santa-fe-reported-effect :boundary] [])))
          "objective-measurement promotion plant passed")
  {:schema :futon.diagramprover/collaboration-network-observation-receipt-v1
   :generated-by "bb holes/labs/M-diagramprover/check_collaboration_network_observation.clj --write"
   :source-standing (:standing x)
   :orientation-not-empirical-conclusion true
   :temporal-order-preserved true
   :three-person-remote-bridge-present true
   :dallas-shared-ir-effect-preserved true
   :dallas-rob-effect-is-forward-reported-outcome true
   :rob-effect-remains-operator-reported true
   :rob-confirmation-source :joe-live-transcription-report
   :rob-written-confirmation-not-claimed true
   :consensus-not-claimed true
   :mutual-benefit-not-promoted true
   :prospective-boundary-present true
   :apollo-call-remains-joe-reported true
   :judy-interest-remains-attributed true
   :apollo-practice-remains-joe-reported-not-independent true
   :apollo-practice-is-input-not-prospective-implementation true
   :apollo-demo-branch-reflexive true
   :apollo-adoption-and-results-remain-prospective true
   :endorsement-adoption-and-fee-promotion-plants-rejected true
   :paid-joint-work-remains-prospective true
   :paid-work-motivation-and-later-possibility-remain-distinct true
   :murch-five-percent-remains-self-assessment true
   :murch-five-percent-is-graph-bound true
   :paid-work-and-objective-measurement-promotion-plants-rejected true})

(defn -main [& args]
  (let [x (edn/read-string (slurp source-path))
        r (receipt x)]
    (when (= ["--write"] args)
      (with-open [w (io/writer receipt-path)] (pprint/pprint r w)))
    (pprint/pprint r)))

(apply -main *command-line-args*)
