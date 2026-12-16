(ns futon3c.diagramprover.wm-action-construction
  "DiagramProver structural receipts for a finite WM action-unit roster.

  The host is the enabled occurrence chain bracketed by observation and
  re-observation.  Each generated unit is checked as one DPO rewrite: no-op
  rewrites the observation marker to itself, singleton rewrites its occurrence,
  and co-application rewrites the named member chain.  This establishes
  construction legality and provenance only; it deliberately computes no G."
  (:require [futon2.aif.action-identity :as identity]
            [futon2.aif.wm.action-unit-roster :as roster]
            [futon3c.diagramprover.graph :as graph]
            [futon3c.diagramprover.rewrite :as rewrite]
            [futon3c.diagramprover.rule :as rule]))

(def schema :diagramprover/wm-action-construction-roster-v1)

(defn- chain [values]
  (reduce graph/compose
          (map #(graph/generator % [:wm/action-wire] [:wm/action-wire]) values)))

(defn- refuse! [reason detail]
  (throw (ex-info "DiagramProver WM action construction refused"
                  {:kind :diagramprover/wm-action-construction-refused
                   :reason reason :detail detail})))

(defn- unit-rule [{:keys [kind members unit-id]}]
  (let [lhs-values (if (= :no-op kind) [:wm/observation] members)]
    (rule/make-rule
     (chain lhs-values)
     (chain [[:wm/action-unit unit-id members]])
     {:unit-id unit-id :kind kind :members members})))

(defn produce
  "Return a content-addressed structural receipt for every generated unit.
  Exactly one legal application is required for each unit in the roster."
  [action-roster]
  (when-not (= roster/schema (:schema action-roster))
    (refuse! :action-roster-invalid (:schema action-roster)))
  (let [frontier (:enabled-frontier action-roster)
        host (chain (concat [:wm/observation] frontier [:wm/reobservation]))
        candidates
        (mapv
         (fn [unit]
           (let [applications (vec (rewrite/rule-applications (unit-rule unit) host))]
             (when-not (= 1 (count applications))
               (refuse! :unit-application-not-unique
                        {:unit-id (:unit-id unit)
                         :members (:members unit)
                         :application-count (count applications)}))
             (let [{result :graph match :match} (first applications)]
               {:unit-id (:unit-id unit)
                :kind (:kind unit)
                :members (:members unit)
                :application-count 1
                :lhs-match {:vertex-map (:vertex-map match)
                            :edge-map (:edge-map match)}
                :result-digest (str "sha256:" (identity/digest result))})))
         (:candidates action-roster))
        body {:schema schema
              :claim-scope :structural-construction-not-G-or-enactment
              :source-pin (str "sha256:" (identity/digest action-roster))
              :host-digest (str "sha256:" (identity/digest host))
              :roster-pin (:roster-pin action-roster)
              :candidates candidates}]
    (assoc body :result-digest (str "sha256:" (identity/digest body)))))
