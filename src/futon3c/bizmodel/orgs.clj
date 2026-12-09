(ns futon3c.bizmodel.orgs
  "Other organisations built from the same forms, so that the shapes in
  futon3c.bizmodel.graph can be compared across them. Each serves the same
  kinds of business with the same functions (futon3c.bizmodel.federation's
  table); they differ in who owns what, what is shared, and what a customer
  can take away. Every quantity and every term is invented; these are types
  of organisation, not descriptions of any named one."
  (:require [futon3c.bizmodel.core :as bm]
            [futon3c.bizmodel.federation :as fed]
            [futon3c.bizmodel.graph :as graph]
            [futon3c.bizmodel.tc :as tc]))

(defn suite-vendor
  "An investor-owned vendor of a suite for `kind`: the lock-in contract of
  fed/incumbent, staff on a wage, and investors who put in capital and take
  the residual."
  [kind]
  (let [me (str "the " kind " suite vendor")
        staff (str "staff of " me) investors (str "investors in " me)]
    (bm/compose (str me ", with its customer")
                (fed/customer kind)
                (fed/incumbent kind)
                (bm/model (str me " ownership") :agents [me staff investors]
                          :agreements
                          [(bm/agreement (str "employment at " me)
                                         :stipulates [(bm/commitment staff me :work "operating hours" 1.0)]
                                         :reciprocal [(bm/commitment me staff :transfer "money" 1.0)])
                           (bm/agreement (str "shares in " me)
                                         :stipulates [(bm/commitment investors me :transfer "capital" 1.0)]
                                         :reciprocal [(bm/commitment me investors :transfer "dividends" 1.0)])]
                          :statements
                          [(bm/regulative investors :may "appoint" :Bdir "the board")
                           (bm/regulative me :may "set" :Bdir "the price")]))))

(defn worker-coop
  "A worker co-operative serving `kind` on its own: it runs its own platform, members
  who work for a wage and an equal share, one member one vote, and a customer
  who can leave with their records."
  [kind]
  (let [me (str "the " kind " co-op") mem (str "a member of " me)
        ;; it runs its own platform: the platform's recipes are its own, and it asks nobody for capabilities
        coop (-> (fed/coop kind)
                 (update :intents (fn [is] (vec (remove #(and (contains? % :receiver)
                                                              (.startsWith ^String (:resourceConformsTo %) "capability: "))
                                                        is))))
                 (update :recipes into (map #(assoc % :by me) (:recipes (fed/platform [kind])))))]
    (bm/compose (str me ", on its own")
                (fed/customer kind)
                coop
                (bm/model (str me " membership") :agents [me mem]
                          :agreements
                          [(bm/agreement (str "membership of " me)
                                         :stipulates [(bm/commitment mem me :work "operating hours" 1.0)]
                                         :reciprocal [(bm/commitment me mem :transfer "money" 1.0)
                                                      (bm/commitment me mem :transfer "an equal share of the surplus" 1.0)])]
                          :statements
                          [(bm/regulative mem :may "cast" :Bdir "one vote" :Bind me)
                           (bm/regulative mem :may "appoint" :Bdir "the board")]))))

(defn accelerator
  "An accelerator and a startup it funds: capital for equity that it keeps."
  []
  (let [acc "the accelerator" co "the startup" founders "the startup's founders"]
    (bm/model "an accelerator and its startup" :agents [acc co founders]
              :agreements
              [(bm/agreement "seed investment"
                             :stipulates [(bm/commitment acc co :transfer "capital" 1.0)]
                             :reciprocal [(bm/commitment co acc :transfer "equity, kept" 1.0)])
               (bm/agreement "founding"
                             :stipulates [(bm/commitment founders co :work "operating hours" 1.0)]
                             :reciprocal [(bm/commitment co founders :transfer "founders' equity" 1.0)])]
              :statements
              [(bm/regulative acc :may "appoint" :Bdir "a board member")])))

(defn organisations
  "The organisations compared, each serving `kinds`."
  [kinds]
  [["suite vendors, one per kind" (apply bm/compose "suite vendors" (map suite-vendor kinds))]
   ["worker co-ops, each on its own" (apply bm/compose "separate worker co-ops" (map worker-coop kinds))]
   ["Triangle Cubed's federation" (tc/whole kinds)]
   ["Triangle Cubed's federation, with a levy" (tc/whole kinds :levy 0.5)]
   ["an accelerator and its startup" (accelerator)]])

(defn compare-orgs
  "One signature per organisation."
  [& {:keys [kinds] :or {kinds ["fruit stall" "registry" "school"]}}]
  (vec (for [[label m] (organisations kinds)]
         (assoc (graph/signature m) :organisation label))))
