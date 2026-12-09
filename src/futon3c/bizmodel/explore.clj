(ns futon3c.bizmodel.explore
  "Views of the federation for a front end to walk through
  (emacs/bizmodel-explore.el). Given the kinds of business served so far, say
  what is running, what the checks find, and which kinds could be entered
  next and what each would take.

  Everything here is computed from the composed models in
  futon3c.bizmodel.federation; nothing is stored."
  (:require [cheshire.core :as json]
            [futon3c.bizmodel.core :as bm]
            [futon3c.bizmodel.federation :as fed]
            [futon3c.bizmodel.market :as market])
  (:import (java.util Base64)))

(defn- total [m] (reduce + 0.0 (vals m)))

(defn- strip-cap [s] (subs s (count "capability: ")))

(defn- exits
  "Months of fee to leave the incumbent, and to leave the co-op, for a business of `kind`."
  [kind platform]
  (let [cust (str "a " kind)
        locked (bm/compose "locked" (fed/customer kind) (fed/incumbent kind))
        served (bm/compose "served" (fed/customer kind) (fed/coop kind) platform)]
    {:incumbent (bm/exit-cost locked cust (str "the " kind " suite vendor"))
     :coop (bm/exit-cost served cust (str "the " kind " co-op"))}))

(defn view
  "The federation serving `served` (a vector of kinds, in the order entered).
  `:levy` is what a co-op pays the platform per unit of capability used."
  [served & {:keys [levy]}]
  (let [served (vec served)
        platform (fed/platform served :levy levy)
        federation (apply bm/compose "federation" platform (map fed/coop served))
        units (reduce + 0.0 (map :availableQuantity (bm/offers platform)))
        one-sided (bm/duality federation)
        candidates (for [k (fed/kinds) :when (not (some #{k} served))
                         :let [gap (bm/shortfall (fed/coop k) platform)]]
                     {:kind k
                      :extra (total gap)
                      :whole (reduce + (fed/need-row k))
                      :adds (->> gap (sort-by (comp - val)) (mapv (fn [[s q]] [(strip-cap s) q])))})]
    {:served (vec (for [k served
                        :let [{:keys [incumbent coop]} (exits k platform)]]
                    {:kind k :exit-incumbent (:months incumbent) :exit-coop (:months coop)}))
     :platform {:units units :hours (* fed/team-h units)}
     :levy levy
     :checks {:one-sided (count one-sided)
              :one-sided-example (first one-sided)
              :conflicts (bm/conflicts federation)
              :unenforced (bm/unenforced federation)}
     :candidates (vec (sort-by (juxt :extra :kind) candidates))}))

(defn terms
  "The terms a business of `kind` is under with the incumbent and would be
  under with the co-op, as sentences, with what leaving each costs and why."
  [kind]
  (let [platform (fed/platform [kind])
        {:keys [incumbent coop]} (exits kind platform)
        sentences (fn [m] (mapv bm/say (mapcat :statements (filter #(seq (:statements %)) (:agreements m)))))]
    {:kind kind
     :incumbent {:terms (sentences (fed/incumbent kind)) :months (:months incumbent) :why (:why incumbent)}
     :coop {:terms (sentences (fed/coop kind)) :months (:months coop) :why (:why coop)}}))

(defn market
  "The market scenarios starting from `start`, one row each, with the numbers
  the run read off the models for that first kind."
  [start]
  {:start start
   :derived (select-keys (market/derive-kind start #{})
                         [:fee :price :run-h :own-platform-h :term :unrelieved])
   :horizon (:horizon market/defaults)
   :rows (vec (for [r (market/compare-scenarios :start start)]
                {:scenario (:scenario r) :outcome (:outcome r) :failed-month (:failed-month r)
                 :kinds (count (keep :entered-month (:kinds r)))
                 :second-kind-month (:entered-month (second (:kinds r)))
                 :customers (:customers r) :covers-month (:covers-month r)
                 :fund-low (-> r :fund-low :value) :fund-end (:fund-end r)}))
   :allocation
   (let [r (market/simulate :start start :migrates #{"transaction history" "catalogue and price list"})
         rows (fn [capture] (market/allocate r :capture capture))
         half {"operating the platform" 0.5 "building the platform" 0.5}]
     {:fund (:fund-end r)
      :rows (mapv (fn [full h] {:agent (:agent full) :hours (:hours full) :share (:share full)
                                :amount (:amount full) :share-half (:share h) :amount-half (:amount h)})
                  (rows {}) (rows half))})})

(defn b64
  "`x` as JSON, base64-encoded, so it survives any transport that mangles quotes."
  [x]
  (.encodeToString (Base64/getEncoder) (.getBytes ^String (json/generate-string x) "UTF-8")))
