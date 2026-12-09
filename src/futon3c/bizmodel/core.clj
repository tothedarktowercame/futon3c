(ns futon3c.bizmodel.core
  "Business models as data that compose (M-implementation-reconsidered).

  Joe, 2026-12-09: \"business models would compose, effectively, business
  models would just be 'a form of software'.\"

  A MODEL is a plain map, so it can be written and read as EDN:

    :agents      names. Two models that name the same agent mean the same
                 agent; that is how composition joins them.
    :recipes     ValueFlows RecipeProcess {:name :by :hasRecipeInput
                 :hasRecipeOutput}; each flow a RecipeFlow {:action
                 :resourceConformsTo :resourceQuantity}, per unit of the
                 first output.
    :intents     ValueFlows Intent. With a :provider it is an offer
                 (:availableQuantity, optional :price); with a :receiver it
                 is a request (:resourceQuantity). These are the model's
                 interface: what it exports and what it imports.
    :agreements  ValueFlows Agreement {:name :stipulates
                 :stipulatesReciprocal} (vectors of Commitment), plus the IG
                 statements that are its terms (:statements).
    :statements  Institutional Grammar 2.0. Regulative: :A attributes, :D
                 deontic (:must :must-not :may), :I aim, :Bdir and :Bind
                 objects, :Cac activation condition, :Cex execution
                 constraint, :O or else (a nested statement). Constitutive:
                 :E constituted entity, :M modal, :F constitutive function,
                 :P constituting properties.
    :costs       {resource months-of-fee-to-rebuild-it}, used for lock-in.

  Class and property names are ValueFlows' (valueflo.ws/specification/all_vf.html,
  read 2026-12-09); component symbols are IG 2.0's (arXiv:2008.08937, as
  tabulated in arXiv:2505.13393). The action names are from memory of the
  ValueFlows action list. The split into actions that use a resource up and
  actions that leave it in place is this namespace's reading, not ValueFlows'.

  Ported from futon4/holes/labs/M-implementation-reconsidered/bizmodel.py,
  which remains the reference for the numbers in the tests."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]))

(def left-in-place
  "Actions after which the resource is still there."
  #{:use :cite :deliver-service})

(def ^:private eps 1e-9)

;; --- forms -------------------------------------------------------------------

(defn flow
  ([action spec] (flow action spec 1.0))
  ([action spec qty] {:action action :resourceConformsTo spec :resourceQuantity qty}))

(defn recipe [name by inputs outputs]
  {:name name :by by :hasRecipeInput (vec inputs) :hasRecipeOutput (vec outputs)})

(defn offer
  ([provider action spec qty] (offer provider action spec qty nil))
  ([provider action spec qty price]
   {:provider provider :action action :resourceConformsTo spec :availableQuantity qty :price price}))

(defn request [receiver action spec qty]
  {:receiver receiver :action action :resourceConformsTo spec :resourceQuantity qty})

(defn commitment [provider receiver action spec qty]
  {:provider provider :receiver receiver :action action
   :resourceConformsTo spec :resourceQuantity qty})

(defn regulative
  "An IG 2.0 regulative statement. Options: :Bdir :Bind :Cac :Cex :O, and
  :months (on an or-else: months of fee to pay) or :event (a pattern that
  `run-record` matches against events)."
  [A D I & {:as opts}]
  (assert (#{:must :must-not :may} D) (str "deontic must be :must, :must-not or :may, got " D))
  (merge {:A A :D D :I I :Bdir nil :Bind nil :Cac nil :Cex nil :O nil} opts))

(defn constitutive [E M F & {:as opts}]
  (merge {:E E :M M :F F :P nil :Cac nil :O nil} opts))

(defn agreement [name & {:keys [stipulates reciprocal statements]}]
  {:name name :stipulates (vec stipulates) :stipulatesReciprocal (vec reciprocal)
   :statements (vec statements)})

(defn model [name & {:keys [agents recipes intents agreements statements costs]}]
  {:name name :agents (vec agents) :recipes (vec recipes) :intents (vec intents)
   :agreements (vec agreements) :statements (vec statements) :costs (into {} costs)})

(defn offers [m] (filterv #(contains? % :provider) (:intents m)))

(defn requests [m] (filterv #(contains? % :receiver) (:intents m)))

(defn all-statements [m]
  (into (vec (:statements m)) (mapcat :statements) (:agreements m)))

(defn- regulative? [s] (contains? s :A))

(defn say
  "An IG statement as a sentence."
  [s]
  (if (contains? s :E)
    (str/trim (str/replace (str (:E s) " " (or (:M s) "") " " (:F s) " " (or (:P s) "")) "  " " "))
    (let [deontic ({:must "must" :must-not "must not" :may "may"} (:D s))
          parts [(:A s) deontic (:I s) (:Bdir s)
                 (when (:Bind s) (str "to " (:Bind s)))
                 (when (:Cac s) (str "when " (:Cac s)))
                 (:Cex s)]]
      (str (str/join " " (remove nil? parts))
           (when (:O s) (str ", or else " (say (:O s))))))))

(defn- g
  "A number as Python's ':g' prints it: six significant figures, no trailing zeros."
  [x]
  (-> (bigdec (double x))
      (.round (java.math.MathContext. 6))
      (.stripTrailingZeros)
      (.toPlainString)))

;; --- composition ---------------------------------------------------------------

(defn- wire
  "The agreement made when offer `o` meets `take` of request `r`."
  [o r take]
  (let [spec (:resourceConformsTo r) prov (:provider o) recv (:receiver r)
        price (:price o)
        paid? (and price (not (zero? price)))
        give (commitment prov recv (:action r) spec take)
        pay (when paid? [(commitment recv prov :transfer "money" (* price take))])
        terms (cond-> [(regulative prov :must "provide" :Bdir (str (g take) " " spec) :Bind recv
                                   :Cex "each month"
                                   :O (regulative recv :may "obtain" :Bdir spec :Cex "elsewhere"))]
                paid? (conj (regulative recv :must "pay" :Bdir (str (g (* price take)) " for " spec)
                                        :Bind prov :Cex "each month"
                                        :O (regulative prov :may "stop providing" :Bdir spec))))]
    (agreement (str prov " -> " recv ": " spec) :stipulates [give] :reciprocal pay :statements terms)))

(defn- meet
  "Meet request `r` from the offers. Returns the state with any agreements
  made, what is left of each offer, and `r`'s unmet remainder if any."
  [offs state r]
  (let [need (:resourceQuantity r)
        in-place? (contains? left-in-place (:action r))
        step (fn [{:keys [got] :as st} [i o]]
               (if (or (not= [(:action o) (:resourceConformsTo o)] [(:action r) (:resourceConformsTo r)])
                       (= (:provider o) (:receiver r))
                       (>= got (- need eps)))
                 st
                 (let [take (if in-place?
                              (max 0.0 (- (min need (:availableQuantity o)) got))
                              (min (- need got) (get-in st [:left i])))]
                   (if (<= take eps)
                     st
                     (cond-> (-> st
                                 (update :got + take)
                                 (update :agreements conj (wire o r take)))
                       (not in-place?) (update-in [:left i] - take))))))
        st (reduce step (assoc state :got 0.0) (map-indexed vector offs))]
    (cond-> (dissoc st :got)
      (< (:got st) (- need eps))
      (update :open conj (assoc r :resourceQuantity (- need (:got st)))))))

(defn compose
  "Join models. A request is met by an offer of the same action and resource
  from another agent. A resource that the action leaves in place serves every
  request up to the level offered; one that is used up is shared out until it
  is gone. Each meeting becomes an Agreement with its Commitment, the payment
  promised in return if the offer has a price, and the IG statements that
  hold them. Requests nobody meets stay as requests of the composite."
  [name & models]
  (let [m (reduce (fn [m part]
                    (-> m
                        (update :agents into (remove (set (:agents m)) (:agents part)))
                        (update :recipes into (:recipes part))
                        (update :intents into (:intents part))
                        (update :agreements into (:agreements part))
                        (update :statements into (:statements part))
                        (update :costs merge (:costs part))))
                  (model name) models)
        offs (offers m)
        st (reduce (partial meet offs)
                   {:left (into {} (map-indexed (fn [i o] [i (:availableQuantity o)])) offs)
                    :agreements [] :open []}
                   (requests m))]
    (-> m
        (update :agreements into (:agreements st))
        (assoc :intents (into offs (:open st))))))

(defn extend-model
  "A new model: `base` plus more. `:agent [old new]` renames an agent
  wherever its name appears as a value. A request for something the base
  already asks for replaces it if larger."
  [base name & {:keys [agent intents recipes statements costs]}]
  (let [m (if agent
            (let [[old new] agent] (walk/postwalk #(if (= % old) new %) base))
            base)
        same? (fn [i j] (and (contains? i :receiver) (contains? j :receiver)
                             (= (map j [:receiver :action :resourceConformsTo])
                                (map i [:receiver :action :resourceConformsTo]))))
        add (fn [its i]
              (if-let [idx (first (keep-indexed (fn [k j] (when (same? i j) k)) its))]
                (update-in its [idx :resourceQuantity] max (:resourceQuantity i))
                (conj its i)))]
    (-> m
        (assoc :name name)
        (update :intents #(reduce add (vec %) intents))
        (update :recipes into recipes)
        (update :statements into statements)
        (update :costs merge costs))))

(defn shortfall
  "What `provider` would have to add to serve `customer`: {resource quantity}."
  [customer provider]
  (let [mine (set (map (juxt :receiver :resourceConformsTo) (requests customer)))]
    (into {}
          (comp (filter #(mine [(:receiver %) (:resourceConformsTo %)]))
                (map (juxt :resourceConformsTo :resourceQuantity)))
          (requests (compose "probe" customer provider)))))

;; --- requirements down the recipes -------------------------------------------------

(defn requirements
  "Everything a month's `demand` ({resource quantity}) calls for, down the
  recipes. Returns {:bought {..} :levels {..}}: :bought are resources no
  recipe here makes, added up; :levels are resources that are only used,
  needed once at the highest level any use asks for. Recipes must not form a
  cycle."
  [m demand]
  (let [made-by (into {} (map (fn [r] [(-> r :hasRecipeOutput first :resourceConformsTo) r])) (:recipes m))
        need (fn need [st spec qty seen]
               (assert (not (contains? seen spec)) (str "recipes form a cycle through " spec))
               (if-let [r (made-by spec)]
                 (let [per (-> r :hasRecipeOutput first :resourceQuantity)]
                   (reduce (fn [st f]
                             (if (contains? left-in-place (:action f))
                               (update-in st [:levels (:resourceConformsTo f)]
                                          (fnil max 0.0) (:resourceQuantity f))
                               (need st (:resourceConformsTo f)
                                     (/ (* qty (:resourceQuantity f)) per) (conj seen spec))))
                           st (:hasRecipeInput r)))
                 (update-in st [:bought spec] (fnil + 0.0) qty)))
        st (reduce-kv (fn [st spec qty] (need st spec qty #{})) {:bought {} :levels {}} demand)]
    ;; what it takes to keep each level up
    (loop [st st done {}]
      (let [todo (filter (fn [[s l]] (< (get done s 0.0) (- l eps))) (:levels st))]
        (if (empty? todo)
          st
          (let [[st done] (reduce (fn [[st done] [spec lvl]]
                                    [(if (made-by spec)
                                       (need st spec (- lvl (get done spec 0.0)) #{})
                                       st)
                                     (assoc done spec lvl)])
                                  [st done] todo)]
            (recur st done)))))))

;; --- checks --------------------------------------------------------------------------

(defn duality
  "REA duality: names of agreements in which something is promised and nothing
  is promised back."
  [m]
  (into [] (comp (filter #(and (seq (:stipulates %)) (empty? (:stipulatesReciprocal %))))
                 (map :name))
        (:agreements m)))

(defn conflicts
  "Pairs of regulative statements that oblige (or permit) and forbid the same
  agent the same thing, under the same activation condition or with one of
  them unconditional. Each pair is given as two sentences."
  [m]
  (let [ss (filterv regulative? (all-statements m))]
    (vec (for [i (range (count ss)) j (range (inc i) (count ss))
               :let [s (ss i) t (ss j)]
               :when (and (= (map s [:A :I :Bdir]) (map t [:A :I :Bdir]))
                          (#{#{:must :must-not} #{:may :must-not}} (hash-set (:D s) (:D t)))
                          (or (= (:Cac s) (:Cac t)) (nil? (:Cac s)) (nil? (:Cac t))))]
           [(say s) (say t)]))))

(defn unenforced
  "Obligations and prohibitions with no or-else, as sentences."
  [m]
  (into [] (comp (filter #(and (regulative? %) (not= :may (:D %)) (nil? (:O %)))) (map say))
        (all-statements m)))

(defn exit-cost
  "What `agent` pays to leave its agreements with `counterparty`, in months of
  fee, read off the terms: or-elses carrying :months attached to terminating,
  plus the cost (from :costs) of rebuilding anything the counterparty may
  withhold. Returns {:months n :why [sentences]}."
  [m agent counterparty]
  (reduce (fn [acc s]
            (let [o (:O s)]
              (cond-> acc
                (and (= (:A s) agent) (= (:I s) "terminate") o (:months o))
                (-> (update :months + (:months o)) (update :why conj (say s)))

                (and (= (:A s) counterparty) (= (:D s) :may) (= (:I s) "withhold"))
                (-> (update :months + (get (:costs m) (:Bdir s) 0.0)) (update :why conj (say s))))))
          {:months 0.0 :why []}
          (filter regulative? (mapcat :statements (:agreements m)))))

;; --- rules over a record ------------------------------------------------------------------

(defn- matches? [event pattern]
  (every? (fn [[k v]] (= (get event k) v)) pattern))

(defn run-record
  "Read a record of EconomicEvents against the model. Returns
  {:commitments [..] :statements [..]}: each commitment with the quantity that
  happened and how far it fell short; each statement that names an :event
  pattern with :status \"kept\" or \"broken\" and the or-else a breach sets
  off. A statement whose :Cac is not among `facts` is \"idle\"."
  ([m events] (run-record m events #{}))
  ([m events facts]
   (let [facts (set facts)]
     {:commitments
      (vec (for [a (:agreements m)
                 c (concat (:stipulates a) (:stipulatesReciprocal a))
                 :let [pat (select-keys c [:provider :receiver :action :resourceConformsTo])
                       done (transduce (comp (filter #(matches? % pat))
                                             (map #(get % :resourceQuantity 0.0)))
                                       + 0.0 events)]]
             {:agreement (:name a) :commitment c :happened done
              :short (max 0.0 (- (:resourceQuantity c) done))}))
      :statements
      (vec (for [s (all-statements m)
                 :when (and (regulative? s) (contains? s :event))]
             (if (and (:Cac s) (not (facts (:Cac s))))
               {:statement (say s) :status "idle" :or-else nil}
               (let [happened? (boolean (some #(matches? % (:event s)) events))
                     broken? (or (and (= :must (:D s)) (not happened?))
                                 (and (= :must-not (:D s)) happened?))]
                 {:statement (say s) :status (if broken? "broken" "kept")
                  :or-else (when (and broken? (:O s)) (say (:O s)))}))))})))
