(ns futon3c.bizmodel.federation
  "The federation of operating co-ops, written in bizmodel forms
  (M-implementation-reconsidered). Every quantity is invented.

  Joe, 2026-12-09: \"The GTM is building a credible operating team that can
  unlock locked in businesses ... if we serve fruit sellers, we could expand
  to kitchens next, by serving just a few more needs.\"

    customer   a business of a kind: asks to use each function at the level
               it needs.
    incumbent  the suite vendor it buys from today, with the contract terms
               that lock it in.
    platform   what the federation operates: a capability per function, kept
               at the highest level any of the kinds served needs.
    coop       the operating co-op for a kind: uses platform capabilities,
               serves customers, and carries the federation's terms.
    ownership  \"ownership follows recorded work\" as IG statements (after
               claude-5's sketch; not Triangle Cubed's actual rule).

  Ported from futon4/holes/labs/M-implementation-reconsidered/bizmodel_federation.py."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [futon3c.bizmodel.core :as bm]))

(def table
  "{:functions [..] :kinds [..] :need [[..] ..]}, from resources/bizmodel/kinds-by-functions.edn."
  (delay (edn/read-string (slurp (io/resource "bizmodel/kinds-by-functions.edn")))))

(def fee "The incumbent's fee per unit of need, per month." 3.0)
(def discount "The co-op's discount below the incumbent's fee." 0.2)
(def team-h "Hours a month per unit of platform level." 40.0)
(def run-h "Hours a month per unit of need, per customer." 1.0)
(def arena "the federation arena")

(defn kinds [] (:kinds @table))
(defn functions [] (:functions @table))

(defn need-row
  "The kind's need for each function, in the order of `functions`."
  [kind]
  (let [i (.indexOf ^java.util.List (kinds) kind)]
    (assert (>= i 0) (str "unknown kind: " kind))
    (nth (:need @table) i)))

(defn- need-of [kind] (map vector (functions) (need-row kind)))

(defn cap [f] (str "capability: " f))

(defn customer [kind]
  (let [me (str "a " kind)]
    (bm/model me :agents [me]
              :intents (for [[f q] (need-of kind)] (bm/request me :use f q)))))

(defn incumbent
  "The vendor, with a contract that locks its customer in."
  [kind]
  (let [me (str "the " kind " suite vendor") cust (str "a " kind)]
    (bm/model me :agents [me]
              :intents (for [[f q] (need-of kind)] (bm/offer me :use f q fee))
              :agreements
              [(bm/agreement
                (str kind " suite contract")
                :statements
                [(bm/regulative cust :must-not "terminate" :Bdir "the suite contract"
                                :Cex "before the term ends"
                                :O (bm/regulative cust :must "pay" :Bdir "the 3 months remaining"
                                                  :Bind me :months 3.0))
                 (bm/regulative me :may "withhold" :Bdir "transaction history")
                 (bm/regulative me :may "withhold" :Bdir "catalogue and price list")])]
              :costs {"transaction history" 4.0 "catalogue and price list" 1.5})))

(defn platform
  "Capabilities at the highest level any of `ks` needs. `:levy` is what a
  co-op pays the platform per unit of capability it uses (nil: nothing is
  asked in return)."
  [ks & {:keys [levy]}]
  (let [me "the federation platform"
        level (if (seq ks)
                (apply map max (map need-row ks))
                (repeat (count (functions)) 0.0))]
    (bm/model me :agents [me]
              :recipes (for [f (functions)]
                         (bm/recipe (str "operate " f) me
                                    [(bm/flow :work "operating hours" team-h)
                                     (bm/flow :consume "hosting" 0.2)
                                     (bm/flow :cite (str "open-source " f " software") 1.0)]
                                    [(bm/flow :produce (cap f) 1.0)]))
              :intents (for [[f l] (map vector (functions) level) :when (pos? l)]
                         (bm/offer me :use (cap f) l levy)))))

(def migrate-h
  "Hours of the operating team's work to move one customer's records across."
  {"transaction history" 6.0 "catalogue and price list" 2.0})

(defn coop
  "The operating co-op for `kind`. `:migrates` is the set of a joining
  customer's records the co-op undertakes to move across itself (the things an
  incumbent may withhold); each adds a term and a recipe."
  [kind & {:keys [migrates]}]
  (let [me (str "the " kind " co-op") cust (str "a " kind)
        n (need-of kind)
        migrates (sort migrates)
        suspend (bm/regulative arena :may "suspend" :Bdir me)]
    (bm/model me :agents [me arena]
              :recipes (cons (bm/recipe (str "serve a " kind) me
                                        (concat (for [[f q] n] (bm/flow :use (cap f) q))
                                                [(bm/flow :work "operating hours"
                                                          (* run-h (reduce + (map second n))))])
                                        [(bm/flow :produce (str kind " service") 1.0)])
                             (for [x migrates]
                               (bm/recipe (str "migrate " x) me
                                          [(bm/flow :work "operating hours" (migrate-h x))]
                                          [(bm/flow :produce (str x ", migrated") 1.0)])))
              :intents (concat (for [[f q] n] (bm/request me :use (cap f) q))
                               (for [[f q] n] (bm/offer me :use f q (* (- 1 discount) fee))))
              :agreements
              [(bm/agreement
                (str kind " service terms")
                :statements
                (concat
                [(bm/regulative cust :must-not "terminate" :Bdir "the service"
                                :Cex "without a month's notice"
                                :O (bm/regulative cust :must "pay" :Bdir "one month's fee"
                                                  :Bind me :months 1.0))
                 (bm/regulative me :must "export" :Bdir "transaction history" :Bind cust
                                :Cac "the customer asks" :O suspend)
                 (bm/regulative me :must-not "withhold" :Bdir "transaction history" :O suspend)
                 (bm/regulative me :must-not "withhold" :Bdir "catalogue and price list"
                                :O suspend)]
                (for [x migrates]
                  (bm/regulative me :must "migrate" :Bdir x :Bind cust
                                 :Cac "the customer joins" :O suspend))))])))

(defn ownership
  "A member may claim a share when a work event of theirs is recorded, must
  not when none is, or else the claim goes to the arena. `promised` is
  {member hours}."
  [coop-name members promised]
  (bm/model "ownership rules" :agents members
            :statements
            (cons (bm/constitutive "a contribution" nil "is" :P "a recorded and accepted work event")
                  (mapcat (fn [mem]
                            [(bm/regulative mem :may "claim" :Bdir "a share" :Bind coop-name
                                            :Cac (str "a work event of " mem " is recorded"))
                             (bm/regulative mem :must-not "claim" :Bdir "a share" :Bind coop-name
                                            :Cac (str "no work event of " mem " is recorded")
                                            :O (bm/regulative coop-name :may "refer" :Bdir "the claim"
                                                              :Bind arena)
                                            :event {:provider mem :action :claim})])
                          members))
            :agreements
            [(bm/agreement "membership"
                           :stipulates (for [mem members]
                                         (bm/commitment mem coop-name :work "operating hours" (promised mem)))
                           :reciprocal (for [mem members]
                                         (bm/commitment coop-name mem :transfer "a share" (promised mem))))]))

(defn expansion-path
  "Kinds in the order entered from `start`, each next one the kind needing the
  least extra on the platform built so far. Returns [{:kind k :extra [per
  function]} ..]."
  [start]
  (loop [k start left (remove #{start} (kinds))
         level (repeat (count (functions)) 0.0) out []]
    (let [extra (fn [kind] (map #(max 0.0 (- %1 %2)) (need-row kind) level))
          out (conj out {:kind k :extra (vec (extra k))})
          level (map max level (need-row k))]
      (if (empty? left)
        out
        (let [extra-next (fn [kind] (reduce + (map #(max 0.0 (- %1 %2)) (need-row kind) level)))
              nxt (apply min-key extra-next (reverse left))]
          (recur nxt (remove #{nxt} left) level out))))))
