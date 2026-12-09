(ns futon3c.bizmodel.causal
  "A causal diagram of the federation model, checked against the model itself
  with the DiagramProver causal engine (futon3c.diagramprover.causal).

  The diagram says which assumptions can reach which stage of the run. The
  engine derives from it every claim of the form 'this assumption cannot
  affect that stage' (d-separation). Because the market run is a program,
  each claim is then tested exhaustively: every assumption has two settings,
  every combination is run, and a claim of no effect fails if flipping the
  assumption changes the stage in even one combination. Each arrow is tested
  the other way: it must change its target in at least one combination.

  `board` returns the runs, the diagram, the checks and each assumption's
  effect, as data for a notebook (marimo-zone/notebooks/tc-causal.py). The
  picture there is a Galton board: every combination is a ball, every stage a
  row of pegs, and the bins are how the run ends."
  (:require [clojure.string :as str]
            [futon3c.bizmodel.benefit :as benefit]
            [futon3c.bizmodel.federation :as fed]
            [futon3c.bizmodel.market :as market]
            [futon3c.diagramprover.causal.dag :as dag]
            [futon3c.diagramprover.causal.dsep :as dsep]
            [futon3c.diagramprover.causal.open-theory :as ot]
            [futon3c.diagramprover.causal.scm :as scm]))

(def both #{"transaction history" "catalogue and price list"})

(def assumptions
  "Each assumption, its two settings (the first is bit 0), and how a setting
  enters the run's options. `:kind` is :design (Triangle Cubed chooses it),
  :team or :environment. `:claim` is the claim in Murch's notes it bears on."
  [{:id :migrate_history :kind :design :label "co-op migrates transaction history"
    :settings ["no" "yes"] :claim "adoption"
    :apply (fn [o v] (cond-> o (= v 1) (update :migrates conj "transaction history")))}
   {:id :migrate_catalogue :kind :design :label "co-op migrates catalogue and price list"
    :settings ["no" "yes"] :claim "adoption"
    :apply (fn [o v] (cond-> o (= v 1) (update :migrates conj "catalogue and price list")))}
   {:id :discount :kind :design :label "discount below the provider's fee"
    :settings [0.15 0.25] :claim "price"
    :apply (fn [o v] (assoc-in o [:contracts :client :discount] ([0.15 0.25] v)))}
   {:id :wage :kind :design :label "wage per hour"
    :settings [1.0 1.3] :claim "price"
    :apply (fn [o v] (assoc-in o [:contracts :member :wage] ([1.0 1.3] v)))}
   {:id :shared_platform :kind :design :label "one shared platform"
    :settings ["a platform per kind" "shared"] :claim "internal market"
    :apply (fn [o v] (assoc o :shared-platform? (= v 1)))}
   {:id :consulting :kind :design :label "consulting clients among the first kind"
    :settings [0 30] :claim "staging"
    :apply (fn [o v] (cond-> o (= v 1) (assoc :consulting {:clients 30})))}
   {:id :credibility :kind :team :label "starting credibility of the team"
    :settings [0.4 0.8] :claim "adoption"
    :apply (fn [o v] (assoc o :c0 ([0.4 0.8] v)))}
   {:id :provider_term :kind :environment :label "months owed for leaving the provider early"
    :settings [3.0 12.0] :claim nil
    :apply (fn [o v] (assoc-in o [:contracts :incumbent :term] ([3.0 12.0] v)))}
   {:id :start_cash :kind :environment :label "starting cash"
    :settings [3000.0 6000.0] :claim "staging"
    :apply (fn [o v] (assoc o :start-cash ([3000.0 6000.0] v)))}])

(def stages
  "The rows of pegs, in the order the run reaches them. Each is read off a run."
  [{:id :built :label "first platform paid for"
    :read (fn [r] (not= 1 (:failed-month r)))}
   {:id :moves :label "a business moves in the first month"
    :read (fn [r] (pos? (:customers (first (:series r)))))}
   {:id :covers :label "the kinds entered cover their costs, without consulting income"
    :read (fn [r] (boolean (some #(>= (:own-surplus %) 0) (:series r))))}
   {:id :second :label "a second kind is entered"
    :read (fn [r] (some? (:entered-month (second (:kinds r)))))}
   {:id :all_kinds :label "every kind is entered"
    :read (fn [r] (= (count (:path r)) (count (keep :entered-month (:kinds r)))))}
   {:id :survives :label "the fund lasts the ten years"
    :read (fn [r] (nil? (:failed-month r)))}])

(def bins ["fund runs out" "alive, one kind" "alive, some kinds" "alive, every kind"])

(defn- bin-of [pegs]
  (cond (not (:survives pegs)) 0
        (:all_kinds pegs) 3
        (:second pegs) 2
        :else 1))

(def arrows
  "The diagram. Each arrow carries the mechanism in the model that makes it.
  Leaving an arrow out is a claim too, and those are the ones tested hardest."
  [;; the first platform
   [:start_cash :built "the first platform is paid for out of starting cash"]
   [:wage :built "building is priced in hours of work"]
   ;; whether anyone moves at the start
   [:migrate_history :moves "an unmigrated record stays in the cost of leaving"]
   [:migrate_catalogue :moves "an unmigrated record stays in the cost of leaving"]
   [:discount :moves "the saving a business weighs against the cost of leaving"]
   [:credibility :moves "the saving is discounted by how far the team is believed"]
   [:consulting :moves "consulting clients believe the team more than strangers do"]
   ;; whether the kinds entered pay their way
   [:built :covers "a run that cannot pay for its platform ends in month 1"]
   [:moves :covers "customers are the only income apart from consulting"]
   [:discount :covers "the margin on each customer"]
   [:wage :covers "the margin on each customer, and the platform's cost"]
   [:credibility :covers "how many move, and how soon"]
   [:provider_term :covers "how many can ever be won"]
   [:migrate_history :covers "how many can ever be won; migration is paid for in hours"]
   [:migrate_catalogue :covers "how many can ever be won; migration is paid for in hours"]
   [:consulting :covers "consulting income keeps the fund alive until customers come"]
   [:start_cash :covers "cash has to last until the first kind pays its way"]
   ;; expansion
   [:covers :second "a kind is entered only when the kinds before it pay their way"]
   [:start_cash :second "the next platform is paid for from the fund"]
   [:wage :second "building is priced in hours of work"]
   [:shared_platform :second "a shared platform needs only what the next kind adds"]
   [:consulting :second "consulting income goes into the fund"]
   [:discount :second "the margin that fills the fund"]
   [:credibility :second "customers won, so margin into the fund"]
   [:provider_term :second "customers won, so margin into the fund"]
   [:migrate_history :second "customers won, so margin into the fund"]
   [:migrate_catalogue :second "customers won, so margin into the fund"]
   [:second :all_kinds "kinds are entered one at a time"]
   [:shared_platform :all_kinds "each further kind costs its extra, or a whole platform"]
   [:start_cash :all_kinds "the fund pays for every entry"]
   [:wage :all_kinds "building and running are priced in hours"]
   [:discount :all_kinds "the margin that fills the fund"]
   [:consulting :all_kinds "consulting income goes into the fund"]
   [:credibility :all_kinds "customers won in each kind"]
   [:provider_term :all_kinds "customers won in each kind"]
   [:migrate_history :all_kinds "customers won in each kind"]
   [:migrate_catalogue :all_kinds "customers won in each kind"]
   ;; survival
   [:built :survives "a run that cannot pay for its platform ends in month 1"]
   [:covers :survives "a federation that never pays its way runs its fund down"]
   [:consulting :survives "consulting income can carry a firm with no customers"]
   [:start_cash :survives "how long the fund lasts"]
   [:wage :survives "the platform's cost each month"]
   [:second :survives "each kind entered adds platform cost before it adds customers"]
   [:discount :survives "the margin on each customer"]
   [:credibility :survives "how soon customers come"]
   [:provider_term :survives "how many can be won"]
   [:migrate_history :survives "how many can be won"]
   [:migrate_catalogue :survives "how many can be won"]])

(def removed
  "Arrows that were in the first draft of the diagram and failed their test:
  no combination of the other assumptions lets the source change the target."
  [[:provider_term :moves "months still owed add to the cost of leaving"
    "Each business has a different part of its term left, some close to none, so the term never decides whether anyone moves at the start. It decides how many do."]
   [:shared_platform :survives "a platform per kind costs more each month"
    "A kind is entered only when the fund holds a reserve for its platform, so a platform per kind slows the spread and never empties the fund."]])

(defn diagram
  "The diagram as a validated DiagramProver causal DAG."
  ([] (diagram arrows))
  ([arrow-list]
   (dag/validate
    {:variables (into (sorted-map)
                      (concat (for [a assumptions] [(:id a) {:id (:id a) :kind (name (:kind a)) :label (:label a)}])
                              (for [s stages] [(:id s) {:id (:id s) :kind "stage" :label (:label s)}])))
     :arrows (mapv (fn [[from to why]] {:from from :to to :mechanism why}) arrow-list)})))

;; --- the runs -------------------------------------------------------------------------

(defn- world-opts [bits base]
  (reduce (fn [o [a v]] ((:apply a) o v))
          (merge {:migrates #{}} base)
          (map vector assumptions bits)))

(defn- all-bits [n]
  (for [i (range (bit-shift-left 1 n))]
    (mapv #(if (bit-test i %) 1 0) (range n))))

(def first-holders
  "The holders the reduced model speaks of: those of the first kind entered, and the platform team."
  (let [kind (:start market/defaults)]
    {(str "a " kind " that moved") :mover
     (str "a " kind " that stayed") :stayer
     (str "the " kind " provider") :provider
     (str "a member of the " kind " co-op") :member
     (str "a member of " market/platform-team) :team}))

(def ^:private runs
  (memoize
   (fn [base]
     (vec (pmap (fn [bits]
                  (let [r (apply market/simulate (mapcat identity (world-opts bits base)))
                        pegs (into {} (for [s stages] [(:id s) (boolean ((:read s) r))]))
                        hs (benefit/holdings r)]
                    {:bits bits :pegs pegs :bin (bin-of pegs)
                     :who (benefit/tally hs)
                     ;; the holders of the first kind and the platform team, for the reduced model
                     :first (into {} (for [h hs :when (and (pos? (:count h)) (first-holders (:holder h)))]
                                       [(first-holders (:holder h)) (set (:after h))]))
                     :customers (:customers r) :fund (:fund-end r)
                     :kinds (count (keep :entered-month (:kinds r)))}))
                (all-bits (count assumptions)))))))

(defn- pairs
  "For assumption index `i`: every pair of runs that differ in it alone, [at-0 at-1]."
  [worlds i]
  (let [by (into {} (map (juxt :bits identity)) worlds)]
    (for [w worlds :when (zero? ((:bits w) i))]
      [w (by (assoc (:bits w) i 1))])))

(defn- flips
  "In how many pairs flipping assumption `i` changes `(f run)`."
  [worlds i f]
  (count (filter (fn [[a b]] (not= (f a) (f b))) (pairs worlds i))))

(declare checks)

(defn check-diagram
  "`checks` for the runs under `base` against a diagram made of `arrow-list`."
  [arrow-list & {:as base}]
  (checks (runs (or base {})) (diagram arrow-list)))

(defn checks
  "The diagram against the runs. For every assumption and stage the engine
  says whether the diagram separates them (no path from one to the other).
  A separated pair must show no effect in any combination; an arrow from an
  assumption must show an effect in at least one. Arrows between stages are
  tested as necessary conditions where the mechanism says so."
  [worlds g]
  (let [index (into {} (map-indexed (fn [i a] [(:id a) i]) assumptions))
        direct (set (map (juxt :from :to) (:arrows g)))
        n-pairs (/ (count worlds) 2)]
    (vec (concat
          (for [a assumptions s stages
                :let [sep (dsep/d-separated? g (:id a) (:id s) #{})
                      k (flips worlds (index (:id a)) #(get-in % [:pegs (:id s)]))
                      arrow? (contains? direct [(:id a) (:id s)])]
                :when (or sep arrow?)]
            {:from (name (:id a)) :to (name (:id s))
             :claim (if sep "no effect (the diagram separates them)" "an arrow")
             :changed k :of n-pairs
             :holds (if sep (zero? k) (pos? k))})
          (for [[from to] [[:built :covers] [:covers :second] [:second :all_kinds]]
                :let [bad (count (filter #(and (get-in % [:pegs to]) (not (get-in % [:pegs from]))) worlds))]]
            {:from (name from) :to (name to) :claim "the first is necessary for the second"
             :changed bad :of (count worlds) :holds (zero? bad)})))))

(defn effects
  "Each assumption's effect on how the run ends: in how many of the pairs
  that differ in it alone the bin changes, and in which direction when the
  assumption goes from its first setting to its second."
  [worlds]
  (vec (map-indexed
        (fn [i a]
          (let [ps (pairs worlds i)
                better (count (filter (fn [[x y]] (> (:bin y) (:bin x))) ps))
                worse (count (filter (fn [[x y]] (< (:bin y) (:bin x))) ps))]
            {:id (name (:id a)) :label (:label a) :kind (name (:kind a)) :claim (:claim a)
             :settings (:settings a) :pairs (count ps) :better better :worse worse
             :bins-at-first (frequencies (map (comp :bin first) ps))
             :bins-at-second (frequencies (map (comp :bin second) ps))}))
        assumptions)))

(defn board
  "Everything the notebook draws. `base` options apply to every run."
  [& {:as base}]
  (let [worlds (runs (or base {}))
        g (diagram)]
    {:assumptions (mapv #(-> (select-keys % [:id :label :kind :settings :claim])
                             (update :id name) (update :kind name))
                        assumptions)
     :stages (mapv #(-> (select-keys % [:id :label]) (update :id name)) stages)
     :bins bins
     :arrows (mapv (fn [[f t why]] {:from (name f) :to (name t) :mechanism why}) arrows)
     :worlds (mapv (fn [w] {:bits (:bits w) :bin (:bin w) :customers (:customers w)
                            :kinds (:kinds w) :fund (:fund w)
                            :pegs (mapv #(get (:pegs w) (:id %)) stages)})
                   worlds)
     :checks (checks worlds g)
     :removed (vec (for [[f t why found] removed
                         :let [k (first (filter #(and (= (name f) (:from %)) (= (name t) (:to %))
                                                      (= "an arrow" (:claim %)))
                                                (checks worlds (diagram (conj arrows [f t why])))))]]
                     {:from (name f) :to (name t) :mechanism why :found found
                      :changed (:changed k) :of (:of k)}))
     :effects (effects worlds)}))

;; --- who benefits ---------------------------------------------------------------------
;;
;; The board above sorts runs by whether the federation is alive. The same
;; runs sorted by who can do what at the end (futon3c.bizmodel.benefit).

(def who-measures
  "Every [population outcome], in the order of `benefit/populations`."
  (vec (for [p benefit/populations o (:outcomes p)] [(:id p) o])))

(defn- measure
  "How many holders of `population` can do `outcome` at the end of run `w`."
  [w [population outcome]]
  (let [t (first (filter #(= population (:population %)) (:who w)))]
    (:after (first (filter #(= outcome (:outcome %)) (:outcomes t))))))

(defn- population-of [w id] (first (filter #(= id (:population %)) (:who w))))

(defn who-board
  "The runs read for who benefits. For each population and outcome: in how
  many runs every holder, some holder or no holder can do it at the end, and
  for each assumption in how many of the 256 pairs that differ in it alone
  the number of holders who can rises or falls. `:against` counts, for each
  assumption and pair of populations, the pairs of runs in which the second
  setting raises some outcome of one and lowers some outcome of the other.
  `:by-ending` sets the two readings of a run side by side."
  [& {:as base}]
  (let [worlds (runs (or base {}))
        ids (mapv :id benefit/populations)
        delta (fn [[x y] m] (compare (measure y m) (measure x m)))]
    {:populations (mapv #(select-keys % [:id :label :counted :outcomes]) benefit/populations)
     :measures (vec (for [[p o :as m] who-measures
                          :let [of (fn [w] (:of (population-of w p)))
                                start (:before (first (filter #(= o (:outcome %))
                                                              (:outcomes (population-of (first worlds) p)))))]]
                      {:population p :outcome o :before start
                       :every (count (filter #(and (pos? (of %)) (= (of %) (measure % m))) worlds))
                       :some (count (filter #(< 0 (measure % m) (of %)) worlds))
                       :none (count (filter #(zero? (measure % m)) worlds))}))
     :effects (vec (for [[i a] (map-indexed vector assumptions)
                         :let [ps (pairs worlds i)]
                         [p o :as m] who-measures]
                     {:assumption (name (:id a)) :population p :outcome o
                      :rises (count (filter #(pos? (delta % m)) ps))
                      :falls (count (filter #(neg? (delta % m)) ps))}))
     :against (vec (for [[i a] (map-indexed vector assumptions)
                         :let [ps (pairs worlds i)
                               moved (fn [pr p sign] (some #(= sign (delta pr %))
                                                           (filter #(= p (first %)) who-measures)))]
                         up ids down ids
                         :let [n (count (filter #(and (moved % up 1) (moved % down -1)) ps))]
                         :when (pos? n)]
                     {:assumption (name (:id a)) :raises up :lowers down :pairs n}))
     :by-ending (vec (for [[b label] (map-indexed vector bins)
                           :let [ws (filter #(= b (:bin %)) worlds)]]
                       {:ending label :runs (count ws)
                        :populations
                        (vec (for [p ids
                                   :let [ts (map #(population-of % p) ws)]]
                               {:population p
                                :runs-with-harm (count (filter #(pos? (:harmed %)) ts))
                                :runs-with-benefit (count (filter #(pos? (:benefited %)) ts))
                                :harmed (reduce + 0 (map :harmed ts))
                                :benefited (reduce + 0 (map :benefited ts))
                                :of (reduce + 0 (map :of ts))}))}))}))

;; --- a reduced structural causal model ------------------------------------------------
;;
;; The diagram above says which assumptions can reach which stage. A structural
;; model says how: one equation per variable. The equations below were read off
;; the exact Boolean form of each stage over the 512 runs and then cut down to
;; the terms that carry a mechanism one can name. The engine's grammar allows
;; one operation per equation, so a few variables exist only to hold a
;; sub-expression. Every exogenous variable is an assumption at its second
;; setting, except that `wage` true is the higher wage.

(def reduced-parts
  "The reduced model, part by part. Each part is an open causal theory in
  DiagramProver's sense (futon3c.diagramprover.causal.open-theory): it owns
  the variables it has a mechanism for and takes the rest as inputs. The
  parts are the parts of the business model: whoever sets a term owns the
  mechanism that term enters. Each mechanism is [variable equation
  what-it-says exact?]; `exact?` marks equations that reproduce the full
  model in every run. `:interface` lists the names a part shares with others."
  [{:id :membership :label "the co-op's contract with its members"
    :mechanisms [[:low_wage "not wage" "the wage is the lower one" true]]
    :inputs [:wage] :interface [:low_wage :wage]}
   {:id :funding :label "paying for the first platform"
    :mechanisms [[:built "start_cash or low_wage"
                  "the first platform is paid for: enough cash, or building is cheap enough" true]]
    :inputs [:start_cash :low_wage] :interface [:low_wage :built]}
   {:id :team :label "the operating team's standing with clients"
    :mechanisms [[:believed "credibility or consulting"
                  "some businesses believe the team: it is credible, or they are its consulting clients" true]]
    :inputs [:credibility :consulting] :interface [:believed :consulting]}
   {:id :offer :label "the co-op's contract with a client, against the provider's"
    :mechanisms [[:easy "migrate_catalogue or discount" "holds a sub-expression" true]
                 [:pull "easy or believed" "holds a sub-expression" true]
                 [:via_history "migrate_history and pull"
                  "with history migrated, any one further inducement moves a business" true]
                 [:good_offer "migrate_catalogue and discount" "holds a sub-expression" true]
                 [:via_catalogue "good_offer and believed"
                  "without history migrated, it takes the catalogue, the deeper discount and belief together" true]
                 [:moves "via_history or via_catalogue" "a business moves in the first month" true]]
    :inputs [:migrate_history :migrate_catalogue :discount :believed] :interface [:believed :moves]}
   {:id :consultancy :label "the consultancy as the first stage"
    :mechanisms [[:carried "consulting and low_wage"
                  "consulting income covers the platform, at the lower wage" false]]
    :inputs [:consulting :low_wage] :interface [:consulting :low_wage :carried]}
   {:id :federation :label "the federation's fund"
    :mechanisms [[:pays "built and moves"
                  "the federation pays its way and spreads: it could build, and customers came" false]
                 [:survives "pays or carried" "the fund lasts the ten years" false]]
    :inputs [:built :moves :carried] :interface [:built :moves :carried :survives]}
   {:id :holders :label "what the holders of the first kind can do at the end"
    :mechanisms [[:working "moves and survives"
                  "the first co-op has clients and the federation is still trading" false]
                 [:failed "not survives" "the fund runs out" false]
                 [:stranded "moves and failed"
                  "businesses moved to a co-op whose federation then ran out of money" false]
                 [:fee_cut "working" "the provider has cut its fee to keep the customers it has left" false]
                 [:kept_customers "not moves" "the provider has lost no customer" true]
                 [:kept_fee "not fee_cut" "the provider still charges its opening fee" false]
                 [:members_above "wage and working" "the co-op's members are paid above the base wage" false]
                 [:team_above "wage and survives" "the platform team is paid above the base wage" false]]
    :inputs [:moves :survives :wage] :interface [:moves :survives :wage]}])

(def outcome-names
  "A Lean constructor name for each outcome in futon3c.bizmodel.benefit."
  (array-map benefit/served "served" benefit/leave "leave"
             (benefit/take-record "transaction history") "takeHistory"
             (benefit/take-record "catalogue and price list") "takeCatalogue"
             benefit/pay-less "payLess" benefit/every-customer "everyCustomer"
             benefit/opening-fee "openingFee" benefit/paid-work "paidWork"
             benefit/above-base "aboveBase" benefit/claim "claim"))

(def reduced-holders
  "The reduced model's holders: those of the first kind entered, and the
  platform team. `:before` is what each can do before the run. `:after`
  gives, for each outcome the holder may have at the end, the variable of
  the reduced model that says whether they do (true: always). `:exists` is
  the variable that says whether there is such a holder at all."
  (let [takes (map benefit/take-record (keys (:withholds fed/incumbent-contract)))]
    [{:id :mover :label "a business of the first kind that moved" :exists :moves
      :before [benefit/served]
      :after (into (array-map) (for [o (concat [benefit/served benefit/leave] takes [benefit/pay-less])]
                                 [o :working]))}
     {:id :stayer :label "a business of the first kind that stayed" :exists true
      :before [benefit/served]
      :after (array-map benefit/served true benefit/pay-less :fee_cut)}
     {:id :provider :label "the first kind's provider" :exists true
      :before [benefit/every-customer benefit/opening-fee]
      :after (array-map benefit/every-customer :kept_customers benefit/opening-fee :kept_fee)}
     {:id :member :label "a member of the first co-op" :exists true
      :before []
      :after (array-map benefit/paid-work :working benefit/above-base :members_above benefit/claim :working)}
     {:id :team :label "a member of the platform team" :exists true
      :before []
      :after (array-map benefit/paid-work :survives benefit/above-base :team_above benefit/claim :survives)}]))

(def reduced-equations
  "Every mechanism of every part, in order."
  (vec (mapcat :mechanisms reduced-parts)))

(defn- open-theory [{:keys [id mechanisms inputs interface]}]
  (ot/theory id (into {} (for [[v e] mechanisms] [(name v) e])) :inputs inputs :interface interface))

(defn glue-parts
  "DiagramProver's gluing of the parts whose ids are not in `omit`: the
  engine's result, with :inputs the names no remaining part owns."
  [& {:keys [omit]}]
  (ot/glue (mapv open-theory (remove #((set omit) (:id %)) reduced-parts))))

(defn parts-view
  "For each part: what it owns, and what the rest of the model has to take
  from outside if that part is left out (the names it alone supplied)."
  []
  (let [all (:inputs (glue-parts))]
    (vec (for [p reduced-parts
               :let [g (glue-parts :omit [(:id p)])]]
           {:part (name (:id p)) :label (:label p)
            :owns (mapv (comp name first) (:mechanisms p))
            :inputs (mapv name (:inputs p))
            :glues-without-it (:glued? g)
            :then-needed-from-outside (mapv name (sort (remove (set all) (:inputs g))))}))))

(def reduced-leaves-out
  "Assumptions with no place in the reduced model, and what is lost with each."
  [[:provider_term "decides the ending in 24 of 256 pairs in the full model"]
   [:shared_platform "decides how far the federation spreads in 11 of 256 pairs; the reduced model does not tell 'some kinds' from 'every kind'"]])

(def reduced-endings ["fund runs out" "alive, one kind" "pays its way and spreads"])

(defn reduced-dag
  "The reduced model as a DiagramProver causal DAG carrying its structural
  equations: the gluing of the parts."
  []
  (let [g (glue-parts)]
    (when-not (:glued? g) (throw (ex-info "the parts of the reduced model do not glue" g)))
    (:dag g)))

(defn- reduced-model [] (scm/validate (reduced-dag)))

(defn- assignment
  "The exogenous assignment of the reduced model for a run's settings."
  [model bits]
  (let [by-id (zipmap (map :id assumptions) bits)]
    (into {} (for [x (:exogenous model)] [x (= 1 (by-id x))]))))

(defn- ending [values] (cond (not (:survives values)) 0 (:pays values) 2 :else 1))

(defn- full-ending [w] ({0 0 1 1 2 2 3 2} (:bin w)))

(def ^:private stage-of
  "The reduced model's variable for a stage of the full run."
  {:built :built :moves :moves :pays :covers :survives :survives})

(defn reduced-fit
  "The reduced model against every run: for each variable that has a
  counterpart in the run, in how many runs they agree, and the endings
  cross-tabulated (rows the reduced model, columns the run)."
  [& {:as base}]
  (let [model (reduced-model)
        worlds (runs (or base {}))
        pairs (for [w worlds] [(scm/evaluate model (assignment model (:bits w))) w])]
    {:runs (count worlds)
     :variables (vec (for [[v peg] stage-of]
                       {:variable (name v) :stage (name peg)
                        :agree (count (filter (fn [[vals w]] (= (boolean (vals v)) (get-in w [:pegs peg]))) pairs))}))
     :endings reduced-endings
     :ending-agree (count (filter (fn [[vals w]] (= (ending vals) (full-ending w))) pairs))
     :table (vec (for [r (range 3)]
                   (vec (for [c (range 3)]
                          (count (filter (fn [[vals w]] (and (= r (ending vals)) (= c (full-ending w)))) pairs))))))}))

(defn reduced-who-fit
  "The reduced model's holders against every run. For each holder and
  outcome: in how many runs the reduced model and the run agree on whether
  the holder can do it at the end (a holder who does not exist can do
  nothing). `:verdicts` does the same for the run being a benefit or a harm
  to the holder, by BenefitShape's definitions."
  [& {:as base}]
  (let [model (reduced-model)
        worlds (runs (or base {}))
        vals-of (memoize (fn [bits] (scm/evaluate model (assignment model bits))))
        value (fn [w v] (if (true? v) true (boolean (get (vals-of (:bits w)) v))))
        red-after (fn [w h] (if (value w (:exists h))
                              (set (for [[o v] (:after h) :when (value w v)] o))
                              #{}))
        run-after (fn [w h] (get (:first w) (:id h) #{}))
        agree (fn [f g] (count (filter #(= (f %) (g %)) worlds)))]
    {:runs (count worlds)
     :cells (vec (for [h reduced-holders [o v] (:after h)]
                   {:holder (name (:id h)) :outcome o :variable (if (true? v) "always" (name v))
                    :agree (agree #(contains? (red-after % h) o) #(contains? (run-after % h) o))}))
     :verdicts (vec (for [h reduced-holders
                          :let [exists-run (fn [w] (contains? (:first w) (:id h)))
                                v (fn [after exists] (fn [w] (if (exists w)
                                                               (benefit/verdict (set (:before h)) (after w h))
                                                               "no such holder")))
                                red (v red-after #(value % (:exists h)))
                                full (v run-after exists-run)]]
                      {:holder (name (:id h)) :label (:label h) :agree (agree red full)
                       :run (frequencies (map full worlds))
                       :reduced (frequencies (map red worlds))}))}))

(def good-setting
  "The setting of each assumption under which runs end better more often."
  {:migrate_history 1 :migrate_catalogue 1 :discount 1 :wage 0 :shared_platform 1 :consulting 1
   :credibility 1 :provider_term 0 :start_cash 1})

(defn necessity-and-sufficiency
  "For each assumption and the outcome 'the fund lasts': with every
  combination equally likely, the probability that its good setting was
  necessary (among runs that had it and lasted, the share that would not
  have lasted without it) and sufficient (among runs that lacked it and did
  not last, the share that would have lasted with it). Computed in the
  reduced model by evaluating its equations, and in the full model from the
  paired runs."
  [& {:as base}]
  (let [model (reduced-model)
        worlds (runs (or base {}))
        by (into {} (map (juxt :bits identity)) worlds)
        red (fn [bits] (boolean (:survives (scm/evaluate model (assignment model bits)))))
        full (fn [bits] (get-in (by bits) [:pegs :survives]))
        frac (fn [xs] (when (seq xs) (/ (count (filter true? xs)) (double (count xs)))))]
    (vec (map-indexed
          (fn [i a]
            (let [g (good-setting (:id a)) b (- 1 g)
                  with (filter #(= g ((:bits %) i)) worlds)
                  without (filter #(= b ((:bits %) i)) worlds)
                  flip (fn [w v] (assoc (:bits w) i v))
                  row (fn [y] {:necessary (frac (for [w with :when (y (:bits w))] (not (y (flip w b)))))
                               :sufficient (frac (for [w without :when (not (y (:bits w)))] (y (flip w g))))})]
              {:id (name (:id a)) :label (:label a) :good ((:settings a) g)
               :reduced (row red) :full (row full)}))
          assumptions))))

(def queries
  "Counterfactual questions put to the reduced model. :evidence is what was
  seen, :intervention what is imagined otherwise, :outcome what is asked."
  [{:ask "The fund ran out. The co-op had not migrated transaction history and had no consulting clients. Would the fund have lasted had it migrated history?"
    :evidence {:survives false :migrate_history false :consulting false}
    :intervention {:migrate_history true} :outcome :survives}
   {:ask "The same, and we also know the starting cash was the larger amount and the discount the deeper one."
    :evidence {:survives false :migrate_history false :consulting false :start_cash true :discount true}
    :intervention {:migrate_history true} :outcome :survives}
   {:ask "The fund lasted, with consulting clients and the lower wage, though no business moved. Would it have lasted without the consulting clients?"
    :evidence {:survives true :consulting true :wage false :moves false}
    :intervention {:consulting false} :outcome :survives}
   {:ask "The federation paid its way on the smaller starting cash. Would it have, at the higher wage?"
    :evidence {:pays true :start_cash false}
    :intervention {:wage true} :outcome :pays}
   {:ask "The first platform could not be paid for, though history was migrated and the discount was the deeper one. Would the fund have lasted had a grant paid for the platform?"
    :evidence {:built false :migrate_history true :discount true}
    :intervention {:built true} :outcome :survives}
   {:ask "The first platform could not be paid for. Would the fund have lasted had a grant paid for it?"
    :evidence {:built false}
    :intervention {:built true} :outcome :survives}])

(defn ask
  "One counterfactual by the engine's three steps (the settings consistent
  with the evidence; the intervention; the outcome in each), beside the full
  model's answer where the intervention is on an assumption: of the runs
  consistent with the evidence, in how many the outcome holds once the
  assumption is flipped."
  [{:keys [evidence intervention outcome] :as q} & {:as base}]
  (let [g (reduced-dag)
        model (reduced-model)
        r (scm/counterfactual g q)
        worlds (runs (or base {}))
        by (into {} (map (juxt :bits identity)) worlds)
        index (into {} (map-indexed (fn [i a] [(:id a) i]) assumptions))
        see (fn [w k] (if-let [i (index k)]
                        (= 1 ((:bits w) i))
                        (get-in w [:pegs (stage-of k)])))
        on-assumptions? (every? index (keys intervention))
        consistent (filter (fn [w] (every? (fn [[k v]] (= v (see w k))) evidence)) worlds)
        after (fn [w] (by (reduce (fn [bits [k v]] (assoc bits (index k) (if v 1 0))) (:bits w) intervention)))]
    {:ask (:ask q)
     :reduced {:consistent (get-in r [:abduction :consistent-count])
               :answer (case (:method r)
                         :deterministic-scm (if (:answer r) "yes" "no")
                         (case (:reason r)
                           :counterfactual-underdetermined "it depends on what was not observed"
                           :evidence-inconsistent "the evidence cannot happen in this model"
                           (name (:reason r))))
               :yes (count (filter :value (get-in r [:prediction :worlds])))
               :exogenous (count (:exogenous model))}
     :full (when on-assumptions?
             {:consistent (count consistent)
              :yes (count (filter #(see (after %) outcome) consistent))})}))

(def lean-path
  "Where the generated Lean definitions of the reduced model live."
  "/home/joe/code/mathlib4/DarkTower/BusinessModels/FederationReducedModel.lean")

(defn- lean-expr [eq exo]
  (let [{:keys [op input inputs]} (scm/parse-equation eq)
        v (fn [x] (if (exo x) (str "a." (name x)) (str (name x) " a")))]
    (case op
      :variable (v input)
      :not (str "!" (v input))
      :and (str (v (first inputs)) " && " (v (second inputs)))
      :or (str (v (first inputs)) " || " (v (second inputs))))))

(defn lean-source
  "The reduced model as Lean definitions, one per mechanism, generated from
  `reduced-parts` so that what Lean reasons about is what DiagramProver glues.
  The file at `lean-path` must equal this text (futon3c.bizmodel.causal-test)."
  []
  (let [model (reduced-model)
        exo (:exogenous model)
        order (remove exo (:order model))
        by-var (into {} (for [p reduced-parts [v e what] (:mechanisms p)] [v {:eq e :what what :part p}]))]
    (str "/-\nCopyright (c) 2026 Joseph Corneli. All rights reserved.\n"
         "Released under Apache 2.0 license as described in the file LICENSE.\n-/\n"
         "import Mathlib.Tactic\n\n"
         "/-!\n# The reduced causal model of the federation run: definitions\n\n"
         "GENERATED by `futon3c.bizmodel.causal/lean-source` (futon3c); do not edit by hand. Each\n"
         "definition is one mechanism of one part of the business model. The same parts are glued by\n"
         "DiagramProver's `open-theory/glue` into the structural causal model that the notebook\n"
         "`tc-causal` evaluates, so statements proved from these definitions are statements about\n"
         "that glued model. They are not statements about the market run: the model reproduces the\n"
         "run's ending in 474 of 512 combinations of assumptions (see `FederationReduced`).\n-/\n\n"
         "namespace DarkTower.BusinessModels.FederationReduced\n\n"
         "/-- The assumptions, each at its second setting when `true`; `wage` true is the higher wage. -/\n"
         "structure Assumptions where\n"
         (apply str (for [x (sort exo)] (str "  " (name x) " : Bool\n")))
         "  deriving DecidableEq, Repr\n\n"
         (apply str
                (for [v order :let [{:keys [eq what part]} (by-var v)]]
                  (str "/-- Part: " (:label part) ".\n" (if (= what "holds a sub-expression")
                                                        "Holds a sub-expression."
                                                        (str (str/upper-case (subs what 0 1)) (subs what 1) "."))
                       " -/\n"
                       "def " (name v) " (a : Assumptions) : Bool := " (lean-expr eq exo) "\n\n")))
         "end DarkTower.BusinessModels.FederationReduced\n")))

(def lean-who-path
  "Where the generated Lean tables of who can do what live."
  "/home/joe/code/mathlib4/DarkTower/BusinessModels/FederationHoldersModel.lean")

(defn lean-who-source
  "`reduced-holders` as Lean: the holders, the outcomes, and what each holder
  can do before the run and after it. The file at `lean-who-path` must equal
  this text. `FederationHolders` turns the two tables into worlds in
  BenefitShape's sense and proves who the run benefits and harms."
  []
  (let [exo (:exogenous (reduced-model))
        v (fn [x] (cond (true? x) "true" (exo x) (str "a." (name x)) :else (str (name x) " a")))
        row (fn [h o value] (str "  | ." (name (:id h)) ", ." (outcome-names o) " => " value "\n"))]
    (str "/-\nCopyright (c) 2026 Joseph Corneli. All rights reserved.\n"
         "Released under Apache 2.0 license as described in the file LICENSE.\n-/\n"
         "import DarkTower.BusinessModels.FederationReducedModel\n\n"
         "/-!\n# Who can do what before and after the federation run: tables\n\n"
         "GENERATED by `futon3c.bizmodel.causal/lean-who-source` (futon3c); do not edit by hand. The\n"
         "holders are those of the first kind of business the federation enters, and the platform\n"
         "team. `canBefore` is read off the contracts in force before the run. `canAfter` gives each\n"
         "outcome as a variable of the reduced causal model (`FederationReducedModel`), whose part\n"
         "`holders` DiagramProver glues to the rest. How far the tables agree with the runs of the\n"
         "market is counted by `futon3c.bizmodel.causal/reduced-who-fit`.\n-/\n\n"
         "namespace DarkTower.BusinessModels.FederationReduced\n\n"
         "/-- The kinds of holder. -/\ninductive Holder\n"
         (apply str (for [h reduced-holders] (str "  /-- " (:label h) " -/\n  | " (name (:id h)) "\n")))
         "  deriving DecidableEq, Fintype, Repr\n\n"
         "/-- What a holder may be able to do. -/\ninductive Outcome\n"
         (apply str (for [[o n] outcome-names] (str "  /-- " o " -/\n  | " n "\n")))
         "  deriving DecidableEq, Fintype, Repr\n\n"
         "/-- Whether there is such a holder: nobody has moved unless a business moves. -/\n"
         "def Holder.exists (a : Assumptions) : Holder → Bool\n"
         (apply str (for [h reduced-holders] (str "  | ." (name (:id h)) " => " (v (:exists h)) "\n")))
         "\n/-- What each holder can do before the run. -/\n"
         "def canBefore : Holder → Outcome → Bool\n"
         (apply str (for [h reduced-holders o (:before h)] (row h o "true")))
         "  | _, _ => false\n\n"
         "/-- What each holder can do at the end of the run. -/\n"
         "def canAfter (a : Assumptions) : Holder → Outcome → Bool\n"
         (apply str (for [h reduced-holders [o x] (:after h)] (row h o (v x))))
         "  | _, _ => false\n\n"
         "end DarkTower.BusinessModels.FederationReduced\n")))

(defn lean-who-claims
  "Theorems of `FederationHolders` (Lean, about the reduced model) put to the
  runs of the market: for each, in how many runs or pairs of runs the run
  contradicts it."
  [& {:as base}]
  (let [worlds (runs (or base {}))
        index (into {} (map-indexed (fn [i a] [(:id a) i]) assumptions))
        bit (fn [w k] ((:bits w) (index k)))
        before (into {} (for [h reduced-holders] [(:id h) (set (:before h))]))
        v (fn [w role] (when-let [after (get (:first w) role)] (benefit/verdict (before role) after)))
        can? (fn [w role o] (contains? (get (:first w) role #{}) o))
        row (fn [theorem says bad of] {:theorem theorem :says says :contradicted (count bad) :of of})
        n (count worlds)]
    [(row "gain_harms_provider"
          "whenever a business or a co-op member gains, the provider is harmed"
          (filter #(and (some #{"benefit"} (map (partial v %) [:mover :stayer :member]))
                        (not= "harm" (v % :provider))) worlds) n)
     (row "mover_and_member_gain_together"
          "the businesses that moved gain exactly when the co-op's members do"
          (filter #(and (v % :mover) (not= (= "benefit" (v % :mover)) (= "benefit" (v % :member)))) worlds) n)
     (row "members_above_needs_cash"
          "members are paid above the base wage only with the larger starting cash"
          (filter #(and (can? % :member benefit/above-base) (zero? (bit % :start_cash))) worlds) n)
     (row "stranded_needs_high_wage_and_low_cash"
          "businesses that moved are harmed only at the higher wage and the smaller starting cash"
          (filter #(and (= "harm" (v % :mover)) (not (and (= 1 (bit % :wage)) (zero? (bit % :start_cash))))) worlds) n)
     (row "higher_wage_strands_at_low_cash"
          "at the smaller starting cash, the higher wage turns every benefit to the businesses that moved into a harm"
          (filter (fn [[x y]] (and (zero? (bit x :start_cash)) (= "benefit" (v x :mover)) (not= "harm" (v y :mover))))
                  (pairs worlds (index :wage)))
          (/ n 2))
     (row "leave_never_held"
          "leaving at a month's notice is never every business's: some stay with the provider"
          (filter #(and (contains? (:first %) :mover) (not (contains? (:first %) :stayer))) worlds) n)]))

(defn monotone-counterexamples
  "For each assumption: the pairs of runs, differing in it alone, in which
  the fund lasts at its worse setting and not at its better one. The reduced
  model has none (proved in Lean, `FederationReduced.no_good_setting_hurts`);
  these are the full model's."
  [& {:as base}]
  (let [worlds (runs (or base {}))
        by (into {} (map (juxt :bits identity)) worlds)]
    (into {} (map-indexed
              (fn [i a]
                (let [g (good-setting (:id a))]
                  [(name (:id a))
                   (count (for [w worlds
                                :when (and (not= g ((:bits w) i)) (get-in w [:pegs :survives])
                                           (not (get-in (by (assoc (:bits w) i g)) [:pegs :survives])))]
                            w))]))
              assumptions))))

(defn reduced-view
  "Everything the notebook shows of the reduced model."
  [& {:as base}]
  (let [g (reduced-dag)
        base-args (mapcat identity base)]
    {:equations (mapv (fn [[v e what exact?]] {:variable (name v) :equation e :says what :exact exact?})
                      reduced-equations)
     :exogenous (mapv name (sort (:exogenous (reduced-model))))
     :arrows (mapv (fn [{:keys [from to]}] [(name from) (name to)]) (:arrows g))
     :leaves-out (mapv (fn [[v why]] {:assumption (name v) :lost why}) reduced-leaves-out)
     :parts (parts-view)
     :holders (mapv (fn [h] {:holder (name (:id h)) :label (:label h) :before (:before h)
                             :after (vec (for [[o x] (:after h)] [o (if (true? x) "always" (name x))]))})
                    reduced-holders)
     :who-fit (apply reduced-who-fit base-args)
     :who-claims (apply lean-who-claims base-args)
     :monotone-counterexamples (apply monotone-counterexamples base-args)
     :fit (apply reduced-fit base-args)
     :necessity (apply necessity-and-sufficiency base-args)
     :queries (mapv #(apply ask % base-args) queries)}))
