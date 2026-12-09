(ns futon3c.bizmodel.tc
  "Triangle Cubed's own rules in bizmodel forms, so they can be composed with
  the federation and checked (M-implementation-reconsidered).

  Source: Murch's modelling notes of December 2026, held privately by Joe;
  only the ideas are used here, restated. Every rule is his design or
  working hypothesis, not something in force: `:status` on each statement is
  :exists, :experiment or :designed as his notes give it, and every quantity
  is his illustration or, where marked, invented here.

    governance       pay (a floor, then a share), credit, the scoring council,
                     appeals and stewards, disclosure, the founder
    data-collective  work records held by a collective and leased, not taken
    spin-out         a venture leaves, owing the part its leavers did not do
    consultancy      the first stage: paid days for clients who then trust
                     the team
    hall             suppliers inside whose first customers are the co-ops
    pipeline         commons item -> experiment -> venture, as definitions

  `open-choices` are the parameters the notes leave undecided; `rules` builds
  the model for one setting of them. `findings` composes everything with a
  federation and reports what the checks say.

  Worked figures from the notes, as functions: `credit-share`, `payout`,
  `price-room`, `exit-terms`, `blend`."
  (:require [futon3c.bizmodel.core :as bm]
            [futon3c.bizmodel.federation :as fed]))

(def tc "Triangle Cubed")
(def founder "the founder")
(def member "a member")
(def council "the agent council")
(def steward "a steward")
(def collective "the data collective")
(def lessee "an outside AI company")
(def share "a share of the pool above the floor")

(defn- R [from status A D I & opts]
  (apply bm/regulative A D I :from from :status status opts))

(defn- C [from status E F P]
  (bm/constitutive E nil F :P P :from from :status status))

;; --- what the notes leave undecided ---------------------------------------------------

(def open-choices
  "Each undecided parameter, the settings the notes mention, and the one used
  when none is given."
  {:visibility {:choices [:all-with-consent :private-by-default] :default :all-with-consent}
   :exit-threshold {:choices [0.51 0.67] :default nil}
   :risk-dial {:choices [:unspecified] :default :unspecified}})

;; --- worked figures -----------------------------------------------------------------

(defn credit-share
  "A member's share of a project's credit at period `p`, having earned `mine`
  of the `issued` units each period for the first `worked` periods. Credit is
  never taken away; it is diluted by what the project goes on issuing."
  [mine issued worked p]
  (/ (* (double mine) (min p worked)) (* (double issued) p)))

(defn payout
  "A floor, then a share: `floor` of `pool` is divided equally, the rest by
  contribution ({who score}). Returns {who {:floor :share :total}}."
  [pool floor contributions]
  (let [n (count contributions)
        total (reduce + 0.0 (vals contributions))
        rest-of (- pool floor)]
    (into {} (for [[who c] contributions
                   :let [f (/ floor n) s (if (pos? total) (* rest-of (/ c total)) 0.0)]]
               [who {:floor f :share s :total (+ f s)}]))))

(def price-stack
  "What an incumbent's price is made of, in the notes' illustrative units."
  {:running 14.0 :original-build 11.0 :shareholders 10.0})

(defn price-room
  "At a price `discount` below the incumbent's, what is left per unit of price
  after running costs, as a fraction of the incumbent's price. With the
  notes' figures the room is all of the build and shareholder layers at no
  discount, and the notes' own example gives the build layer to pay."
  [discount]
  (let [today (reduce + (vals price-stack))]
    {:price (- 1.0 discount)
     :running (/ (:running price-stack) today)
     :for-pay (- 1.0 discount (/ (:running price-stack) today))
     :largest-discount (- 1.0 (/ (:running price-stack) today))
     :notes-example (/ (+ (:running price-stack) (:original-build price-stack)) today)}))

(defn exit-terms
  "A venture worth `value` leaves with those who did `leavers-share` of the
  work on it: they owe the rest."
  [value leavers-share]
  {:value value :leavers-share leavers-share :debt (* value (- 1.0 leavers-share))})

(defn blend
  "A contribution score that is `weight` the algorithm's and the rest the
  council's, each first made to sum to 1. Both are {who score}."
  [algorithm council-view & {:keys [weight] :or {weight 0.5}}]
  (let [norm (fn [m] (let [t (reduce + 0.0 (vals m))]
                       (into {} (for [[k v] m] [k (if (pos? t) (/ v t) 0.0)]))))
        a (norm algorithm) c (norm council-view)]
    (into {} (for [k (distinct (concat (keys a) (keys c)))]
               [k (+ (* weight (get a k 0.0)) (* (- 1.0 weight) (get c k 0.0)))]))))

;; --- the rules ----------------------------------------------------------------------

(defn governance
  "Pay, credit, scoring and control. `:visibility` as in `open-choices`."
  [& {:keys [visibility] :or {visibility :all-with-consent}}]
  (bm/model
   "Triangle Cubed governance" :agents [tc member]
   :agreements
   [(bm/agreement "membership of Triangle Cubed"
                  :stipulates [(bm/commitment member tc :work "contribution" 1.0)]
                  :reciprocal [(bm/commitment tc member :transfer "the floor" 1.0)
                               (bm/commitment tc member :transfer share 1.0)])]
   :statements
   (concat
    [;; pay
     (R :pay :designed tc :must "pay" :Bdir "the floor" :Bind member :Cex "each period")
     (R :pay :designed member :may "claim" :Bdir share :Bind tc
        :Cac "a contribution of theirs is scored")
     (C :pay :designed founder "is" "a member, scored and paid by the same rule")
     (R :risk-dial :designed member :may "trade" :Bdir "part of the floor for a larger share")
     ;; credit
     (C :credit :experiment "a member's credit on a project" "is"
        "their part of all the credit the project has issued")
     (R :credit :designed member :must-not "claim" :Bdir share :Bind tc
        :Cac "the member has left alone")
     (R :credit :designed tc :must "keep" :Bdir "a departed member's credit on record")
     ;; scoring
     (C :scoring :experiment "a contribution score" "is"
        "half a graph algorithm's score and half the council's")
     (C :scoring :experiment council "is" "five to seven open-weight model agents")
     (R :scoring :experiment tc :may "appoint" :Bdir council)
     (R :scoring :experiment council :must "score" :Bdir "contributions" :Cex "each round")
     (R :scoring :experiment council :must "publish" :Bdir "its model versions and instructions")
     (R :appeal :experiment member :may "appeal" :Bdir "a score" :Bind steward
        :Cex "within the appeal window")
     (R :stewards :experiment steward :may "overrule" :Bdir "a score"
        :Cac "written reasons are given")
     (R :stewards :experiment steward :must-not "hold" :Bdir "a stake in the outcome")
     ;; disclosure
     (R :disclosure :experiment council :must-not "disclose" :Bdir "scores"
        :Cac "the round is under way")
     (R :disclosure :experiment council :must "disclose" :Bdir "scores" :Bind steward
        :Cac "the round has ended")
     (R :disclosure :experiment council :must "disclose" :Bdir "scores" :Bind "all members"
        :Cac "three months have passed since the round")
     (R :disclosure :experiment council :must "disclose" :Bdir "scores" :Bind "the public"
        :Cac "six months have passed since the round")
     (R :scoring :experiment tc :must "revise" :Bdir "the scoring rules"
        :Cac "the round has ended")
     (R :outsiders :designed "an outsiders' agent" :must "report" :Bind "the outsiders it speaks for")
     ;; the founder
     (R :founder :designed founder :must "hand over" :Bdir "control" :Bind council)
     (R :founder :designed founder :must-not "take back" :Bdir "control")
     ;; outside and inside revenue
     (C :hall :designed "revenue from outside" "counts for more than"
        "revenue from other teams inside")]
    (case visibility
      :all-with-consent
      [(R :visibility :designed council :may "see" :Bdir "a member's work"
          :Cac "the member consented on joining")
       (R :visibility :designed member :must "consent" :Bdir "to being seen" :Bind tc
          :Cac "the member joins")]
      :private-by-default
      [(R :visibility :designed council :must-not "see" :Bdir "a member's work"
          :Cac "the member has not opened it")
       (R :visibility :designed member :may "open" :Bdir "their work" :Bind council)]))))

(defn data-collective
  "Work records go to a collective its members own; an outside company may
  lease them for `lease` a month and may not take them."
  [& {:keys [lease] :or {lease 100.0}}]
  (bm/model
   "the data collective" :agents [collective member]
   :intents [(bm/offer collective :use "work records" 1.0 lease)]
   :agreements
   [(bm/agreement "custody of work records"
                  :stipulates [(bm/commitment member collective :use "a work record" 1.0)]
                  :reciprocal [(bm/commitment collective member :transfer
                                              "lease income, by whose record it was" 1.0)])]
   :statements
   [(C :vault :designed "a work record" "is" "the trace of one person's work, attributed to them")
    (R :vault :designed collective :must "trace" :Bdir "each record to the person it came from")
    (R :vault :designed member :may "withdraw" :Bdir "their records" :Bind collective)
    (R :vault :designed collective :must "delete" :Bdir "a member's records"
       :Cac "the member asks")
    (C :vault :designed "a customer" "is" "a business that a team inside serves")
    (R :vault :designed "a customer" :may "claim" :Bdir "rights in records of their data")
    (R :vault :designed lessee :must-not "copy" :Bdir "work records")
    (R :vault :designed member :may "keep" :Bdir "membership of the collective"
       :Cac "the member has left alone")]))

(defn data-lessee []
  (bm/model lessee :agents [lessee]
            :intents [(bm/request lessee :use "work records" 1.0)]))

(defn spin-out
  "`venture`, valued at `value`, leaves with those who did `leavers-share` of
  the work on it. `:threshold` is the part of those who worked on it that
  must vote for it; the notes have not settled it."
  [venture value leavers-share & {:keys [threshold]}]
  (let [leavers (str "the leavers of " venture)
        stayers (str "the teams that stay after " venture " leaves")
        {:keys [debt]} (exit-terms value leavers-share)]
    (bm/model
     (str "spin-out of " venture) :agents [tc leavers]
     :agreements
     [(bm/agreement (str venture " leaves")
                    :stipulates [(bm/commitment tc leavers :transfer venture 1.0)]
                    :reciprocal [(bm/commitment leavers tc :transfer "money" debt)])]
     :statements
     [(C :exit :designed stayers "are" "the members who worked on it and do not leave")
      (R :exit :designed leavers :may "take" :Bdir venture
         :Cac (if threshold
                (str "at least " (long (Math/round (* 100.0 threshold)))
                     "% of those who worked on it vote for it")
                "enough of those who worked on it vote for it (how many is undecided)"))
      (R :exit :designed tc :must "obtain" :Bdir "an independent valuation"
         :Cac "the vote has passed")
      (R :exit :designed leavers :may "repay" :Bdir "the debt from margin on services bought inside")
      (R :exit :designed tc :must-not "compete" :Bdir (str "with " venture))
      (R :exit :designed tc :must-not "claim" :Bdir (str "equity in " venture))
      (R :exit :designed stayers :may "use" :Bdir "the shared code as it stood")])))

(def day-h "Hours in a consulting day." 8.0)

(defn consultancy
  "The first stage. `clients` businesses each take `days` consulting days a
  month at `rate` a day (rate and days invented here)."
  [clients & {:keys [days rate] :or {days 2.0 rate 12.0}}]
  (let [me "the consultancy"]
    (apply bm/compose "consulting"
           (bm/model me :agents [me]
                     :recipes [(bm/recipe "a consulting day" me
                                          [(bm/flow :work "operating hours" day-h)]
                                          [(bm/flow :produce "consulting days" 1.0)])]
                     :intents [(bm/offer me :deliver-service "consulting days" (* clients days) rate)])
           (for [i (range clients) :let [c (str "consulting client " (inc i))]]
             (bm/model c :agents [c]
                       :intents [(bm/request c :deliver-service "consulting days" days)])))))

(defn hall
  "Suppliers inside whose customers are the co-ops serving `served`: each
  co-op asks each supplier for its service. Returns the composed model."
  [served services & {:keys [price] :or {price 5.0}}]
  (apply bm/compose "down the hall"
         (concat
          (for [s services :let [me (str "the " s " team")]]
            (bm/model me :agents [me]
                      :intents [(bm/offer me :deliver-service s (double (count served)) price)]))
          (for [k served :let [co (str "the " k " co-op")]]
            (bm/model co :agents [co]
                      :intents (for [s services] (bm/request co :deliver-service s 1.0)))))))

(defn pipeline []
  (bm/model
   "from commons to venture" :agents [tc]
   :statements
   [(C :pipeline :exists "a commons item" "is" "an idea, code or tool any member may use")
    (C :pipeline :exists "an experiment" "is" "a commons item that members have started to use")
    (C :pipeline :designed "a venture" "is"
       "an experiment that outside customers pay for and that can stand alone")
    (R :pipeline :designed "a venture" :may "leave" :Bdir tc :Cac "the vote has passed")]))

(defn rules
  "Everything above as one model, for one setting of the open choices, with
  `venture` spun out as the example."
  [& {:keys [visibility exit-threshold venture value leavers-share]
      :or {visibility :all-with-consent venture "the fruit stall co-op" value 1000000.0
           leavers-share 0.6}}]
  (bm/compose "Triangle Cubed's rules"
              (governance :visibility visibility)
              (data-collective) (data-lessee)
              (spin-out venture value leavers-share :threshold exit-threshold)
              (pipeline)))

;; --- checks ---------------------------------------------------------------------------

(defn- reg? [s] (contains? s :A))

(defn- parties [m]
  (set (concat (mapcat (juxt :provider :receiver) (:intents m))
               (for [a (:agreements m) c (concat (:stipulates a) (:stipulatesReciprocal a))
                     x [(:provider c) (:receiver c)]] x))))

(defn unappointed
  "Actors the rules give a duty or a power who sign nothing and whom nothing
  defines or lets anyone appoint."
  [m]
  (let [ss (bm/all-statements m)
        signed (disj (parties m) nil)
        defined (set (keep :E (remove reg? ss)))
        appointed (set (keep #(when (= "appoint" (:I %)) (:Bdir %)) (filter reg? ss)))]
    (vec (distinct (remove (some-fn signed defined appointed) (map :A (filter reg? ss)))))))

(defn whole
  "Triangle Cubed's rules composed with a federation serving `served`: one
  platform, a co-op, a customer and a membership per kind."
  [served & {:keys [levy] :as choice}]
  (let [choice (dissoc choice :levy)]
    (apply bm/compose "Triangle Cubed and its federation"
           (apply rules (mapcat identity choice))
           (fed/platform served :levy levy)
           (concat (map fed/customer served)
                   (map #(fed/coop % {:notice 0.0}) served)
                   (map #(fed/membership (str "the " % " co-op")) served)))))

(defn- tagged [check ss]
  (mapv (fn [s] {:check check :statement (bm/say s) :from (some-> (:from s) name)
                 :status (some-> (:status s) name)})
        ss))

(defn findings
  "Triangle Cubed's rules composed with a federation serving `served`, and
  what each check says. `:rows` has one row per finding; `:counts` the number
  of statements and of each kind of finding."
  [served & {:keys [levy] :as choice}]
  (let [choice (dissoc choice :levy)
        whole (apply whole served (mapcat identity (assoc choice :levy levy)))
        one-sided (->> (bm/duality whole)
                       (group-by #(first (.split ^String % ": ")))
                       (map (fn [[pair names]] (str pair " (" (count names) " agreements)"))))
        ss (bm/all-statements whole)
        regs (filter reg? ss)
        duties (remove #(= :may (:D %)) regs)
        ours (filter :from ss)
        no-or-else (filter #(nil? (:O %)) duties)
        bare (filter #(and (= :must (:D %)) (nil? (:O %)) (nil? (:Cac %)) (nil? (:Cex %))) duties)
        roles (unappointed whole)]
    {:served (vec served)
     :choice (merge (into {} (for [[k v] open-choices] [k (:default v)])) choice)
     :counts {:statements (count ss) :from-the-notes (count ours)
              :duties (count duties) :duties-from-the-notes (count (filter :from duties))
              :no-or-else (count no-or-else) :no-or-else-from-the-notes (count (filter :from no-or-else))
              :agreements (count (:agreements whole))
              :one-sided (count (bm/duality whole)) :conflicts (count (bm/conflicts whole))}
     :rows (vec (concat
                 (tagged "no or-else" (filter :from no-or-else))
                 (tagged "no time, condition or consequence" (filter :from bare))
                 (for [r roles] {:check "nobody appoints or defines" :statement r :from nil :status nil})
                 (for [n one-sided] {:check "nothing given in return" :statement n :from nil :status nil})
                 (for [[a b] (bm/conflicts whole)]
                   {:check "conflict" :statement (str a "  <>  " b) :from nil :status nil})))
     :unmet (mapv #(select-keys % [:receiver :resourceConformsTo :resourceQuantity]) (bm/requests whole))}))

(def named-open
  "The questions the notes themselves leave open, and whether a check here
  can reach each: the check's name, or nil with what the forms lack."
  [{:question "who chooses the stewards" :check "nobody appoints or defines"}
   {:question "when the founder hands over control, and what stops a taking back"
    :check "no time, condition or consequence"}
   {:question "when a paycheck can be promised" :check "no or-else"}
   {:question "the exit vote threshold" :check nil
    :lacks "an open choice, carried as a setting; the checks do not rank settings"}
   {:question "whether consent to being seen is free when pay depends on it" :check nil
    :lacks "a way to say one statement's condition is forced by another's consequence"}
   {:question "who holds the keys to sealed scores" :check nil
    :lacks "custody of a resource by a named actor (the council is assumed here)"}
   {:question "who may license a conversation two people shared" :check nil
    :lacks "a record with more than one source"}
   {:question "where a customer's data ends and a worker's record begins" :check nil
    :lacks "one resource being part of another"}])
