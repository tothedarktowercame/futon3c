(ns futon3c.bizmodel.market
  "A market run generated from the composed models (M-implementation-reconsidered).

  The federation enters kinds of business one at a time, wins customers from
  each kind's incumbent, and pays for the next kind out of its fund. What
  this namespace adds to futon4's federation_gtm.py is where the numbers come
  from: fees, prices, running hours, platform hours, what each next kind
  takes to build, and each business's lock-in are all read off the composed
  models in futon3c.bizmodel.federation. Change a contract term or a co-op's
  undertaking there and the run changes.

  Still supplied as options, and invented: how credible the team is and how
  fast that grows, how many months of saving a business counts, how fast a
  co-op can take customers on, how the incumbent reacts, what building a unit
  of platform costs, and the starting cash. An hour of work costs `:wage`.

  Lock-in of one business, in months of the incumbent's fee:
    months left on its term (uniform between none and the whole term the
    contract's or-else names)
    + the cost of rebuilding whatever the incumbent may withhold and the
      co-op does not undertake to migrate.
  A business moves when  credibility x monthly saving x months counted
  is at least its lock-in x the incumbent's fee."
  (:require [futon3c.bizmodel.core :as bm]
            [futon3c.bizmodel.federation :as fed]
            [futon3c.bizmodel.tc :as tc])
  (:import (java.util Random)))

(def defaults
  {:start "fruit stall" :per-kind 300 :months 120 :seed 0
   :c0 0.4 :e-half 600.0          ; starting credibility; customer-months to get halfway to 1
   :horizon 24.0                  ; months of saving a business counts
   :onboard 8                     ; businesses a co-op can take on per month
   :react-at 0.15 :react-rate 0.02
   :wage 1.0                      ; money per hour of work
   :build-h 400.0                 ; hours to build one unit of platform
   :entry 200.0                   ; other cost of entering a kind
   :start-cash 4000.0 :reserve-months 3.0
   :migrates #{}                  ; records the co-ops undertake to move across
   ;; terms of the three contracts, each merged over the one in federation.clj:
   ;;   {:incumbent {:term .. :withholds {record months}}   client <-> current provider
   ;;    :incumbents {kind {..}}                            the same, for one kind
   ;;    :client {:discount .. :notice ..}                  co-op <-> client
   ;;    :member {:wage ..}}                                co-op or platform team <-> member
   :contracts {}
   ;; the first stage (futon3c.bizmodel.tc/consultancy): {:clients n :days .. :rate .. :trust c}.
   ;; The clients are n businesses of the first kind; each believes the team at least
   ;; `trust`, and the consultancy's margin goes into the fund every month.
   :consulting nil
   :shared-platform? true :shared-track? true :expand? true})

(defn- paid
  "What `payer` is committed to pay each month in composed model `m`."
  [m payer]
  (reduce + 0.0 (for [a (:agreements m) c (:stipulatesReciprocal a)
                      :when (= payer (:provider c))]
                  (:resourceQuantity c))))

(defn- hours [m demand]
  (get-in (bm/requirements m demand) [:bought "operating hours"] 0.0))

(defn derive-kind
  "Everything the run needs to know about one kind, read off its models.
  `contracts` is as in `defaults`."
  [kind migrates & [contracts]]
  (let [cust (str "a " kind)
        vendor (fed/incumbent kind (merge (:incumbent contracts) (get-in contracts [:incumbents kind])))
        coop (fed/coop kind (assoc (:client contracts) :migrates migrates))
        org (str "the " kind " co-op")
        platform (fed/platform [kind])
        locked (bm/compose "locked" (fed/customer kind) vendor)
        served (bm/compose "served" (fed/customer kind) coop platform)
        terms (filter :A (mapcat :statements (:agreements vendor)))
        term (reduce + 0.0 (keep #(when (= "terminate" (:I %)) (get-in % [:O :months])) terms))
        withheld (keep #(when (and (= :may (:D %)) (= "withhold" (:I %))) (:Bdir %)) terms)
        undertaken (set (keep #(when (= "migrate" (:I %)) (:Bdir %))
                              (mapcat :statements (:agreements coop))))
        service (str kind " service")]
    {:kind kind
     :fee (paid locked cust)                         ; to the incumbent, per month
     :price (paid served cust)                       ; to the co-op, per month
     :wage (paid (fed/membership org (:member contracts)) org) ; to a member, per hour
     :run-h (- (hours served {service 1.0}) (hours served {service 0.0}))
     :own-platform-h (hours served {service 0.0})    ; a platform for this kind alone
     :size (reduce + (fed/need-row kind))
     :term term
     :unrelieved (reduce + 0.0 (map #(get (:costs vendor) % 0.0) (remove undertaken withheld)))
     :migrate-h (reduce + 0.0 (map #(hours coop {(str % ", migrated") 1.0}) undertaken))}))

(defn derive-path
  "The kinds in the order entered from `start`, with what each takes."
  [start migrates & [contracts]]
  (let [path (fed/expansion-path start)]
    (vec (for [[i {:keys [kind extra]}] (map-indexed vector path)
               :let [upto (map :kind (take (inc i) path))
                     fed-model (apply bm/compose "federation" (fed/platform upto) (map fed/coop upto))]]
           (assoc (derive-kind kind migrates contracts)
                  :extra (reduce + extra)
                  ;; hours to keep the shared platform up once this kind is in
                  :platform-h (hours fed-model (zipmap (map #(str % " service") upto) (repeat 0.0))))))))

(defn- credibility [{:keys [c0 e-half]} experience]
  (+ c0 (* (- 1 c0) (- 1 (Math/exp (- (/ experience e-half)))))))

(def platform-team "the federation platform")

(defn- work-events
  "The run's work as ValueFlows EconomicEvents, one per agent and kind of work, summed over the run."
  [path hours]
  (let [event (fn [who what h]
                {:provider who :receiver "the federation" :action :work
                 :resourceConformsTo "operating hours" :resourceQuantity h :work what})]
    (into (cond-> [(event platform-team "building the platform" (:build hours))
                   (event platform-team "operating the platform" (:platform hours))]
            (pos? (:consulting hours 0.0))
            (conj (event "the consultancy" "consulting" (:consulting hours))))
          (mapcat (fn [k serve migrate]
                    (let [who (str "the " (:kind k) " co-op")]
                      [(event who "serving customers" serve)
                       (event who "migrating customers' records" migrate)]))
                  path (:serve hours) (:migrate hours)))))

(defn allocate
  "Who the fund belongs to if ownership follows recorded work. `capture` is the
  share of each kind of work that gets recorded ({work-name fraction}; anything
  not named is recorded in full). Returns one row per agent: hours worked, hours
  recorded, share of recorded hours, and that share of the fund (nothing if the
  fund is below zero), plus what the ownership rule says of an agent with no
  recorded work who claims."
  [result & {:keys [capture]}]
  (let [events (remove #(zero? (:resourceQuantity %)) (:work result))
        recorded (map #(update % :resourceQuantity * (get capture (:work %) 1.0)) events)
        by-agent (fn [evs] (reduce (fn [m e] (update m (:provider e) (fnil + 0.0) (:resourceQuantity e))) {} evs))
        worked (by-agent events) rec (by-agent recorded)
        total (reduce + 0.0 (vals rec))
        fund (max 0.0 (:fund-end result))
        agents (distinct (map :provider events))
        rules (fed/ownership "the federation" agents (zipmap agents (repeat 0.0)))
        facts (set (for [a agents]
                     (if (pos? (get rec a 0.0))
                       (str "a work event of " a " is recorded")
                       (str "no work event of " a " is recorded"))))
        claims (for [a agents] {:provider a :action :claim})
        broken (set (keep #(when (= "broken" (:status %)) (:statement %))
                          (:statements (bm/run-record rules (concat recorded claims) facts))))]
    (vec (for [a agents
               :let [share (if (pos? total) (/ (get rec a 0.0) total) 0.0)]]
           {:agent a :hours (worked a) :recorded (get rec a 0.0) :share share :amount (* share fund)
            :claim-refused? (boolean (some #(.startsWith ^String % (str a " must not claim")) broken))}))))

(defn simulate
  "Run the market. Options as in `defaults`. Returns a summary and monthly series."
  [& {:as opts}]
  (let [{:keys [start per-kind months seed horizon onboard react-at react-rate wage build-h entry
                start-cash reserve-months migrates contracts consulting
                shared-platform? shared-track? expand?] :as p}
        (merge defaults opts)
        ;; the wage is a term of the membership contract; the :wage option is what it says
        ;; unless :contracts gives another
        contracts (update-in contracts [:member :wage] #(or % wage))
        wage (paid (fed/membership platform-team (:member contracts)) platform-team)
        path (derive-path start migrates contracts)
        ;; consulting: income and hours read off the composed consultancy
        n-clients (long (:clients consulting 0))
        trust (double (:trust consulting 0.9))
        cons-model (when (pos? n-clients)
                     (tc/consultancy n-clients (select-keys consulting [:days :rate])))
        cons-income (reduce + 0.0 (for [a (:agreements cons-model) c (:stipulatesReciprocal a)]
                                    (:resourceQuantity c)))
        cons-h (if cons-model
                 (hours cons-model {"consulting days"
                                    (reduce + 0.0 (for [a (:agreements cons-model) c (:stipulates a)]
                                                    (:resourceQuantity c)))})
                 0.0)
        cons-margin (- cons-income (* wage cons-h))
        n-kinds (count path)
        rng (Random. (long seed))
        ;; each business: months left on its term, drawn once
        left (vec (for [k path] (vec (repeatedly per-kind #(* (:term k) (.nextDouble rng))))))
        ;; :lock {kind [months ..]} replaces the lock-in read off the models (used to check
        ;; this run against the Python reference, which draws its own)
        lock (vec (for [[k ls] (map vector path left)]
                    (or (some-> (get (:lock p) (:kind k)) vec)
                        (mapv #(+ % (:unrelieved k)) ls))))
        build-units (fn [i] (if shared-platform? (:extra (path i)) (:size (path i))))
        platform-cost (fn [entered]
                        (* wage (if shared-platform?
                                  (:platform-h (path (dec entered)))
                                  (reduce + (map :own-platform-h (take entered path))))))
        build-cost (fn [i] (+ entry (* wage build-h (build-units i))))
        run-cost (mapv #(* wage (:run-h %)) path)
        inc0 (mapv :fee path)
        price0 (mapv :price path)]
    (loop [t 0
           st {:entered 1 :entered-at [0] :fund (- start-cash (build-cost 0))
               :on (vec (repeat n-kinds #{})) :inc inc0 :experience (vec (repeat n-kinds 0.0))
               ;; hours of work done, by who did them
               :hours {:serve (vec (repeat n-kinds 0.0)) :migrate (vec (repeat n-kinds 0.0))
                       :platform 0.0 :consulting 0.0 :build (* build-h (build-units 0))}}
           series []]
      (if (or (= t months) (:failed-at st))
        (let [customers (mapv count (:on st))
              covers (first (keep-indexed (fn [i m] (when (>= (:surplus m) 0) (inc i))) series))
              low (when (seq series) (apply min-key :fund series))]
          {:outcome (cond (:failed-at st) "failed"
                          (or (> (:entered st) 1) (>= (apply max customers) (* 0.1 per-kind))) "spread"
                          :else "stalled")
           :failed-month (some-> (:failed-at st) inc)
           :kinds (mapv (fn [k m] {:kind (:kind k) :entered-month m}) path (:entered-at st))
           :customers (reduce + customers)
           :customers-by-kind (zipmap (map :kind path) customers)
           :fund-end (:fund st)
           :fund-low {:value (:fund low) :month (:month low)}
           :covers-month covers
           :work (work-events path (:hours st))
           ;; what futon3c.bizmodel.benefit reads: the contracts in force, and each kind's
           ;; fees at the start and the end
           :terms {:contracts contracts :migrates migrates :wage wage :per-kind per-kind}
           :fees (mapv (fn [i] {:kind (:kind (path i)) :opening (inc0 i) :end ((:inc st) i)
                                :price (get (:price st) i (price0 i))})
                       (range n-kinds))
           :path path
           :series series})
        (let [{:keys [entered fund on experience]} st
              ip (:inc st)
              live (range entered)
              pc (platform-cost entered)
              n (mapv count on)
              share (/ pc (max 1 (reduce + n)))
              price (mapv (fn [k]
                            (let [d (- 1 (/ (price0 k) (inc0 k)))]
                              (max (* (- 1 d) (ip k)) (min (+ (run-cost k) share) (price0 k)))))
                          (range n-kinds))
              ;; take on customers
              [on spent] (reduce
                          (fn [[on spent] k]
                            (let [c (credibility p (if shared-track? (reduce + experience) (experience k)))
                                  worth (fn [i] (* (if (and (zero? k) (< i n-clients)) (max c trust) c)
                                                   (- (ip k) (price k)) horizon))
                                  ready (->> (range per-kind)
                                             (remove (on k))
                                             (filter #(>= (worth %) (* (get-in lock [k %]) (inc0 k))))
                                             (sort-by #(get-in lock [k %]))
                                             (take onboard))]
                              [(update on k into ready)
                               (+ spent (* (count ready) wage (:migrate-h (path k))))]))
                          [on 0.0] live)
              joined (mapv - (map count on) n)
              n (mapv count on)
              surplus (+ cons-margin (- (reduce + (map #(* (n %) (- (price %) (run-cost %))) live)) pc))
              fund (+ fund surplus (- spent))
              experience (mapv + experience (map double n))
              ip (mapv (fn [k] (if (>= (/ (n k) per-kind) react-at)
                                 (max (* 2 (run-cost k)) (* (ip k) (- 1 react-rate)))
                                 (ip k)))
                        (range n-kinds))
              failed? (neg? fund)
              ;; each stage has to stand on its own: the kinds already entered must cover
              ;; their costs without the consultancy's margin before another is entered
              enter? (and expand? (not failed?) (< entered n-kinds) (>= (- surplus cons-margin) 0)
                          (>= fund (+ (build-cost entered) (* reserve-months (platform-cost (inc entered))))))
              st (cond-> (-> (assoc st :fund fund :on on :inc ip :experience experience :price price)
                             (update-in [:hours :serve] #(mapv + % (map (fn [k] (* (n k) (:run-h (path k)))) (range n-kinds))))
                             (update-in [:hours :migrate] #(mapv + % (map (fn [k] (* (joined k) (:migrate-h (path k)))) (range n-kinds))))
                             (update-in [:hours :platform] + (/ pc wage))
                             (update-in [:hours :consulting] + cons-h))
                   failed? (assoc :failed-at t)
                   enter? (-> (update :fund - (build-cost entered))
                              (update-in [:hours :build] + (* build-h (build-units entered)))
                              (update :entered inc)
                              (update :entered-at conj (inc t))))]
          (recur (inc t) st
                 (conj series {:month (inc t) :customers (reduce + n) :fund (:fund st)
                               :surplus surplus :own-surplus (- surplus cons-margin)
                               :platform-cost pc :kinds (:entered st)
                               :credibility (credibility p (reduce + experience))})))))))

(defn summary
  "`simulate` without the monthly series or the derived path."
  [& {:as opts}]
  (dissoc (apply simulate (mapcat identity opts)) :series :path))

(def scenarios
  "Changes to the co-ops' undertakings or to the federation's shape, each a run."
  [["co-ops migrate nothing" {}]
   ["co-ops migrate transaction history" {:migrates #{"transaction history"}}]
   ["co-ops migrate history and catalogue" {:migrates #{"transaction history" "catalogue and price list"}}]
   ["  ...with a platform per kind" {:migrates #{"transaction history" "catalogue and price list"}
                                     :shared-platform? false}]
   ["  ...each co-op with only its own track record" {:migrates #{"transaction history" "catalogue and price list"}
                                                       :shared-track? false}]
   ["  ...first kind only" {:migrates #{"transaction history" "catalogue and price list"} :expand? false}]])

(defn compare-scenarios
  "Each scenario's summary, with `opts` applied to all of them."
  [& {:as opts}]
  (vec (for [[label change] scenarios]
         (assoc (apply summary (mapcat identity (merge opts change))) :scenario label))))
