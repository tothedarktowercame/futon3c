(ns futon3c.bizmodel.benefit
  "Who a run of the market benefits, in the terms of the Lean formalisation
  of benefit (mathlib4 DarkTower/BusinessModels/BenefitShape.lean).

  There, a holder's capability is the set of outcomes they can achieve; an
  act is a benefit to a holder whose capability strictly grows and a harm to
  one who loses something they could do. Here the act is a whole run of the
  market, and each holder's capability before and after is read off the
  contract they are under and what the run did:

    a business   what its provider's contract lets it do (leave, take its
                 records), whether it pays less than the provider's opening
                 fee, and whether its provider is still trading
    a provider   whether it kept every customer and its opening fee
    a member     of a co-op or of the platform team: paid work, pay above the
                 base wage, and a claim on a fund above zero

  Nothing here adds outcomes together. Each outcome of each kind of holder
  is counted separately (Joe's ruling: an item's several benefits are not to
  be combined into one figure).

  Three things the models do not say, and what is assumed instead:
  - what a co-op whose federation's fund ran out owes its clients. A business
    that moved to it is taken to end with no provider and none of the
    outcomes a provider gives.
  - what members did for a living before. Their capability before is empty,
    so a member can gain and cannot be harmed.
  - how many members there are. Members are counted by co-op, not by head."
  (:require [clojure.set :as set]
            [futon3c.bizmodel.federation :as fed]
            [futon3c.bizmodel.market :as market]))

(def served "be served by a provider that is still trading")
(def leave "leave its provider owing no more than a month's fee")
(defn take-record [record] (str "take its " record " with it"))
(def pay-less "pay less than the provider's opening fee")
(def every-customer "keep every customer it started with")
(def opening-fee "charge its opening fee")
(def paid-work "be paid for an hour's work")
(def above-base "be paid more than the base wage")
(def claim "claim a share of a fund above zero")

(def populations
  "The kinds of holder, and the outcomes each can have, in a fixed order."
  (let [records (keys (:withholds fed/incumbent-contract))]
    [{:id "businesses" :label "a business" :counted "businesses"
      :outcomes (vec (concat [served leave] (map take-record records) [pay-less]))}
     {:id "providers" :label "a current provider" :counted "providers"
      :outcomes [every-customer opening-fee]}
     {:id "members" :label "a member of an operating co-op" :counted "co-ops"
      :outcomes [paid-work above-base claim]}
     {:id "team" :label "a member of the platform team" :counted "teams"
      :outcomes [paid-work above-base claim]}]))

(defn under-contract
  "What a business can do under provider model `m`, read off the regulative
  statements of its agreements: it can leave if what it owes for terminating
  is no more than a month's fee, and take each of `records` the provider has
  no permission to withhold."
  [m records]
  (let [ss (filter :A (mapcat :statements (:agreements m)))
        owed (reduce + 0.0 (keep #(when (= "terminate" (:I %)) (get-in % [:O :months])) ss))
        withheld (set (keep #(when (and (= :may (:D %)) (= "withhold" (:I %))) (:Bdir %)) ss))]
    (cond-> (into #{served} (for [r records :when (not (withheld r))] (take-record r)))
      (<= owed 1.0) (conj leave))))

(defn verdict
  "BenefitShape's two definitions on finite sets: a harm if something the
  holder could do is gone, a benefit if their capability strictly grew."
  [before after]
  (cond (seq (set/difference before after)) "harm"
        (seq (set/difference after before)) "benefit"
        :else "unchanged"))

(defn- holding [population holder n before after]
  {:population population :holder holder :count n
   :before (vec (sort before)) :after (vec (sort after))
   :gained (vec (sort (set/difference after before)))
   :lost (vec (sort (set/difference before after)))
   :verdict (verdict before after)})

(defn holdings
  "Every kind of holder in the result `r` of `market/simulate`, with how many
  there are and what each can do before and after the run. Kinds the
  federation never entered are included: their holders are unchanged."
  [r]
  (let [{:keys [contracts migrates wage per-kind]} (:terms r)
        failed? (some? (:failed-month r))
        base (:wage fed/member-contract)
        hours (reduce (fn [m e] (update m (:provider e) (fnil + 0.0) (:resourceQuantity e))) {} (:work r))
        member (fn [org working?]
                 (cond-> #{}
                   working? (conj paid-work)
                   (and working? (> wage base)) (conj above-base)
                   (and working? (pos? (:fund-end r)) (pos? (get hours org 0.0))) (conj claim)))]
    (vec
     (concat
      (mapcat
       (fn [k fees entry]
         (let [kind (:kind k)
               their (merge fed/incumbent-contract (:incumbent contracts) (get-in contracts [:incumbents kind]))
               records (keys (:withholds their))
               vendor (fed/incumbent kind their)
               coop (fed/coop kind (assoc (:client contracts) :migrates migrates))
               org (str "the " kind " co-op")
               moved (get (:customers-by-kind r) kind 0)
               before (under-contract vendor records)
               cut? (< (:end fees) (:opening fees))]
           (cond-> [(holding "businesses" (str "a " kind " that stayed") (- per-kind moved) before
                             (cond-> before cut? (conj pay-less)))
                    (holding "providers" (str "the " kind " provider") 1 #{every-customer opening-fee}
                             (cond-> #{} (zero? moved) (conj every-customer) (not cut?) (conj opening-fee)))]
             (pos? moved)
             (conj (holding "businesses" (str "a " kind " that moved") moved before
                            (if failed?
                              #{}
                              (cond-> (under-contract coop records)
                                (< (:price fees) (:opening fees)) (conj pay-less)))))
             (:entered-month entry)
             (conj (holding "members" (str "a member of " org) 1 #{}
                            (member org (and (not failed?) (pos? moved))))))))
       ;; the result lists only the kinds entered
       (:path r) (:fees r) (concat (:kinds r) (repeat nil)))
      [(holding "team" (str "a member of " market/platform-team) 1 #{}
                (member market/platform-team (not failed?)))]))))

(defn tally
  "From `holdings`: for each population and outcome, how many holders can do
  it before and after, out of how many; and how many holders the run
  benefits, harms and leaves unchanged."
  [hs]
  (vec (for [{:keys [id outcomes]} populations
             :let [mine (filter #(= id (:population %)) hs)
                   n (reduce + 0 (map :count mine))
                   can (fn [k o] (reduce + 0 (for [h mine :when (some #{o} (k h))] (:count h))))
                   by-verdict (fn [v] (reduce + 0 (for [h mine :when (= v (:verdict h))] (:count h))))]]
         {:population id :of n
          :benefited (by-verdict "benefit") :harmed (by-verdict "harm") :unchanged (by-verdict "unchanged")
          :outcomes (vec (for [o outcomes]
                           {:outcome o :before (can :before o) :after (can :after o)}))})))

(defn who-benefits
  "One run (options as in `market/defaults`): its ending, the holdings and the tally."
  [& {:as opts}]
  (let [r (apply market/simulate (mapcat identity opts))
        hs (holdings r)]
    {:outcome (:outcome r) :failed-month (:failed-month r) :customers (:customers r)
     :holdings hs :tally (tally hs)}))
