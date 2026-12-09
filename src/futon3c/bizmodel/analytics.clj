(ns futon3c.bizmodel.analytics
  "Questions put to the composed models and the market run, each answered as
  plain data for a notebook (marimo-zone/notebooks/tc-analytics.py).

    unlock       which contract terms keep a business with the incumbent, and
                 which co-op undertakings release it
    staircase    what each next kind adds, and platform hours per unit of use
    shapes       the run with one federation property removed at a time
    starts       the run from each kind as the first
    sensitivity  the run with each invented number halved and doubled
    least-cash   the least starting cash at which the run does not fail
    sweep        the run over a grid of two contract terms
    scoring      the fund shared by Triangle Cubed's blended score, not hours alone
    leaving      what each co-op would owe to spin out, and what its going costs the rest
    figures      the worked figures in Murch's notes, from the functions in tc
    credit       the platform team's share by recorded hours, beside the hours
                 a shared platform saved

  Options are those of futon3c.bizmodel.market/defaults."
  (:require [futon3c.bizmodel.federation :as fed]
            [futon3c.bizmodel.market :as market]
            [futon3c.bizmodel.tc :as tc]))

(defn- incumbent-terms [kind contracts]
  (merge fed/incumbent-contract (:incumbent contracts) (get-in contracts [:incumbents kind])))

(defn undertakings
  "The sets of records a co-op could undertake to migrate, given what the
  incumbent may withhold ({record months}); the set leaving most lock-in first."
  [withholds]
  (let [subsets (reduce (fn [sets r] (into sets (map #(conj % r) sets))) [#{}] (keys withholds))
        left (fn [s] (reduce + 0.0 (vals (apply dissoc withholds s))))]
    (vec (sort-by (juxt (comp - left) count) subsets))))

(defn- clamp [x] (max 0.0 (min 1.0 x)))

(defn unlock
  "For a business of `kind` and each undertaking: what leaving the incumbent
  costs in months of its fee (the part of the term still to run, plus each
  withheld record nobody migrates), what the saving is worth in the same unit
  at credibility 1, and so the credibility at which the first business and
  the last would move. The rule is the market run's own: a business moves
  when credibility x saving x months counted covers its lock-in."
  [kind & {:as opts}]
  (let [{:keys [horizon c0 wage contracts]} (merge market/defaults opts)
        contracts (update-in contracts [:member :wage] #(or % wage))
        costs (:withholds (incumbent-terms kind contracts))
        records (keys costs)]
    (vec (for [migrates (undertakings costs)
               :let [k (market/derive-kind kind migrates contracts)
                     wage (:wage k)
                     saving (* horizon (- 1 (/ (:price k) (:fee k))))
                     over (fn [c] (- (* c saving) (:unrelieved k)))
                     share (fn [c] (if (pos? (:term k))
                                     (clamp (/ (over c) (:term k)))
                                     (if (>= (over c) 0) 1.0 0.0)))
                     margin (- (:price k) (* wage (:run-h k)))]]
           {:migrates (vec (filter migrates records))
            :term (:term k)
            :parts (vec (for [r records]
                          {:record r :months (get costs r 0.0) :migrated? (contains? migrates r)}))
            :unrelieved (:unrelieved k)
            :saving-months saving
            :credibility-first (/ (:unrelieved k) saving)
            :credibility-all (/ (+ (:unrelieved k) (:term k)) saving)
            :share-at-start (share c0)
            :curve (vec (for [i (range 21) :let [c (/ i 20.0)]] [c (share c)]))
            :migrate-h (:migrate-h k)
            ;; months of a customer's margin before the platform's cost, to repay moving it
            :payback-months (when (pos? margin) (/ (* wage (:migrate-h k)) margin))}))))

(defn staircase
  "The kinds in the order entered from `start`. For each: platform units it
  adds and would need alone, and with it in, the monthly hours of one shared
  platform against a platform per kind, each also per unit of capability the
  co-ops use."
  [start]
  (let [path (market/derive-path start #{})]
    (loop [[k & more] path n 1 built 0.0 alone 0.0 separate-h 0.0 use 0.0 out []]
      (if-not k
        out
        (let [built (+ built (:extra k)) alone (+ alone (:size k))
              separate-h (+ separate-h (:own-platform-h k)) use (+ use (:size k))]
          (recur more (inc n) built alone separate-h use
                 (conj out {:kind k :n n :extra (:extra k) :size (:size k)
                            :built-shared built :built-separate alone
                            :hours-shared (:platform-h k) :hours-separate separate-h
                            :use use
                            :hours-per-use-shared (/ (:platform-h k) use)
                            :hours-per-use-separate (/ separate-h use)})))))))

(def shape-list
  "The federation, and the federation with one property removed."
  [["federation" {}]
   ["a platform per kind" {:shared-platform? false}]
   ["each co-op with only its own track record" {:shared-track? false}]
   ["first kind only" {:expand? false}]])

(defn- entered [r n] (:entered-month (get (:kinds r) (dec n))))

(defn- brief [r]
  {:outcome (:outcome r) :failed-month (:failed-month r)
   :kinds (count (keep :entered-month (:kinds r)))
   :entered (mapv (fn [k] [(:kind k) (:entered-month k)]) (:kinds r))
   :second-kind-month (entered r 2)
   :last-kind-month (entered r (count (:path r)))
   :customers (:customers r) :covers-month (:covers-month r)
   :fund-low (-> r :fund-low :value) :fund-end (:fund-end r)})

(defn- run [opts] (apply market/simulate (mapcat identity opts)))

(defn shapes
  "Each shape's run: a summary and the monthly customers, fund and kinds entered."
  [& {:as opts}]
  (vec (for [[label change] shape-list
             :let [r (run (merge opts change))]]
         (assoc (brief r) :shape label
                :series (mapv (juxt :month :customers :fund :kinds) (:series r))))))

(defn starts
  "The run from each kind as the first."
  [& {:as opts}]
  (vec (for [k (fed/kinds)
             :let [r (run (assoc opts :start k))]]
         (assoc (brief r) :start k :first-size (:size (first (:path r)))))))

(def invented
  "The options no model supplies, with what each stands for."
  [[:c0 "starting credibility"]
   [:e-half "customer-months of experience to get halfway to full credibility"]
   [:horizon "months of saving a business counts"]
   [:onboard "businesses a co-op can take on per month"]
   [:react-at "share of its customers lost at which the incumbent starts cutting its fee"]
   [:react-rate "the incumbent's fee cut per month once it reacts"]
   [:build-h "hours to build one unit of platform"]
   [:entry "other cost of entering a kind"]
   [:start-cash "starting cash"]
   [:reserve-months "months of platform cost held back before entering a kind"]
   [:per-kind "businesses of each kind"]])

(defn- scaled [k v factor]
  (let [x (* v factor)]
    (cond (#{:onboard :per-kind} k) (max 1 (long (Math/round (double x))))
          (#{:c0 :react-at :react-rate} k) (min 1.0 x)
          :else x)))

(defn sensitivity
  "The run with each invented option at half and at double the value in use,
  everything else as given. One row per option."
  [& {:as opts}]
  (let [p (merge market/defaults opts)
        base (brief (run opts))]
    {:base base
     :rows (vec (for [[k what] invented
                      :let [v (get p k)
                            at (fn [f] (let [x (scaled k v f)]
                                         (assoc (brief (run (assoc opts k x))) :value x)))]]
                  {:option (name k) :what what :value v :half (at 0.5) :double (at 2.0)}))}))

(defn least-cash
  "The least starting cash, to within `step`, at which the run does not run
  out of money, and that run. Found by halving between nothing and four times
  the starting cash in use; nil if even that fails."
  [& {:keys [step] :or {step 25.0} :as opts}]
  (let [opts (dissoc opts :step)
        top (* 4.0 (:start-cash (merge market/defaults opts)))
        at (fn [cash] (brief (run (assoc opts :start-cash cash))))
        ok? (fn [cash] (not= "failed" (:outcome (at cash))))]
    (when (ok? top)
      (loop [lo 0.0 hi top]
        (if (<= (- hi lo) step)
          (assoc (at hi) :start-cash hi)
          (let [mid (/ (+ lo hi) 2.0)]
            (if (ok? mid) (recur lo mid) (recur mid hi))))))))

(defn sweep
  "The run over a grid of two contract terms. Each axis is [path values], the
  path into `:contracts` (for example [:incumbent :term], [:client :discount],
  [:member :wage], [:incumbent :withholds \"transaction history\"]). One row per
  cell, with :x and :y. Pass `:contracts` in full when sweeping a withheld
  record, since a path replaces only its own entry."
  [[xpath xvals] [ypath yvals] & {:as opts}]
  (let [opts (update opts :contracts #(or % {}))]
    (vec (for [y yvals x xvals]
           (assoc (brief (run (-> opts
                                  (assoc-in (into [:contracts] xpath) x)
                                  (assoc-in (into [:contracts] ypath) y))))
                  :x x :y y)))))

(def platform-work #{"building the platform" "operating the platform"})

(defn credit
  "Who the fund belongs to when ownership follows recorded hours, with
  `:capture` (0..1) of the platform team's work recorded. Beside it, the
  hours a platform per kind would have taken on this run's own timetable of
  entries, so what sharing saved can be set against what the platform team is
  credited with."
  [& {:keys [capture] :or {capture 1.0} :as opts}]
  (let [opts (dissoc opts :capture)
        {:keys [months build-h]} (merge market/defaults opts)
        r (run opts)
        ran (count (:series r))
        rows (market/allocate r :capture (zipmap platform-work (repeat capture)))
        total (reduce + 0.0 (map :hours rows))
        platform (first (filter #(= market/platform-team (:agent %)) rows))
        separate (reduce + 0.0
                         (for [[k {:keys [entered-month]}] (map vector (:path r) (:kinds r))
                               :when entered-month]
                           (+ (* build-h (:size k))
                              (* (:own-platform-h k) (max 0 (- ran entered-month))))))]
    {:outcome (:outcome r) :months months :fund (:fund-end r) :capture capture
     :rows (mapv #(select-keys % [:agent :hours :recorded :share :amount :claim-refused?]) rows)
     :hours-total total
     :platform {:hours (:hours platform) :share (:share platform)
                :share-of-hours (if (pos? total) (/ (:hours platform) total) 0.0)
                :hours-separate separate
                :hours-saved (- separate (:hours platform))}
     :by-capture (vec (for [i (range 11) :let [c (/ i 10.0)]]
                        [c (:share (first (filter #(= market/platform-team (:agent %))
                                                  (market/allocate r :capture (zipmap platform-work (repeat c))))))]))}))

;; --- Triangle Cubed's own rules over the run (futon3c.bizmodel.tc) ------------------

(defn- hours-by-agent [r]
  (reduce (fn [m e] (update m (:provider e) (fnil + 0.0) (:resourceQuantity e))) {} (:work r)))

(defn- scores
  "The two halves of the score for each agent in run `r`, and their blend.
  The algorithm sees work that leaves a trace: all of a co-op's hours and
  `capture` of the platform team's. The council sees every hour, and under
  basis \"difference\" also credits the platform team with the hours its
  sharing saved the others (the reading of 'what made the difference' is
  ours)."
  [r {:keys [capture basis weight saved] :or {capture 1.0 basis "hours" weight 0.5}}]
  (let [h (hours-by-agent r)
        algorithm (update h market/platform-team * capture)
        council (cond-> h (= basis "difference") (update market/platform-team + saved))]
    {:hours h :algorithm algorithm :council council
     :blend (tc/blend algorithm council :weight weight)}))

(defn scoring
  "The fund at the end of the run shared by the blended score. Wages already
  paid are the floor; the fund is the pool above it. Options beyond the
  run's: `:capture`, `:basis` (\"hours\" or \"difference\"), `:weight` (the
  algorithm's part of the score)."
  [& {:as opts}]
  (let [score-opts (select-keys opts [:capture :basis :weight])
        opts (apply dissoc opts [:capture :basis :weight])
        c (apply credit (mapcat identity opts))
        r (run opts)
        wage (:wage (first (:path r)))
        {:keys [hours algorithm council blend]}
        (scores r (assoc score-opts :saved (-> c :platform :hours-saved)))
        fund (max 0.0 (:fund-end r))
        total-h (reduce + 0.0 (vals hours))
        norm (fn [m k] (let [t (reduce + 0.0 (vals m))] (if (pos? t) (/ (get m k 0.0) t) 0.0)))]
    {:outcome (:outcome r) :fund fund
     :floor-paid (* wage total-h)
     :floor-part (if (pos? (+ fund (* wage total-h))) (/ (* wage total-h) (+ fund (* wage total-h))) 1.0)
     :hours-saved (-> c :platform :hours-saved)
     :rows (vec (for [a (keys hours)]
                  {:agent a :hours (hours a) :by-hours (/ (hours a) total-h)
                   :algorithm (norm algorithm a) :council (norm council a)
                   :share (blend a) :amount (* fund (blend a))}))}))

(defn leaving
  "For each co-op at the end of the run: what it would owe to spin out under
  the exit rule, and what its going costs those who stay. The work on a
  co-op's venture is its own score plus the platform team's score in
  proportion to the platform capability the co-op uses. Its value is
  `:multiple` years of its monthly surplus at the opening price (invented).
  If it stops using the platform, the others carry the platform alone."
  [& {:keys [multiple] :or {multiple 2.0} :as opts}]
  (let [score-opts (select-keys opts [:capture :basis :weight])
        opts (apply dissoc opts [:capture :basis :weight :multiple])
        c (apply credit (mapcat identity opts))
        r (run opts)
        {:keys [blend]} (scores r (assoc score-opts :saved (-> c :platform :hours-saved)))
        in (vec (for [[k {:keys [entered-month]}] (map vector (:path r) (:kinds r)) :when entered-month] k))
        use (reduce + 0.0 (map :size in))
        level (fn [ks] (if (seq ks)
                         (reduce + 0.0 (apply map max (map #(fed/need-row (:kind %)) ks)))
                         0.0))
        per-use (fn [ks] (let [u (reduce + 0.0 (map :size ks))]
                           (when (pos? u) (/ (* fed/team-h (level ks)) u))))]
    {:outcome (:outcome r) :multiple multiple
     :platform-hours-per-use (per-use in)
     :rows (vec (for [k in
                      :let [who (str "the " (:kind k) " co-op")
                            own (get blend who 0.0)
                            platform-part (* (get blend market/platform-team 0.0) (/ (:size k) use))
                            f (if (pos? (+ own platform-part)) (/ own (+ own platform-part)) 1.0)
                            n (get (:customers-by-kind r) (:kind k) 0)
                            surplus (* n (- (:price k) (* (:wage k) (:run-h k))))
                            value (* multiple 12.0 surplus)
                            terms (tc/exit-terms value f)
                            others (remove #{k} in)]]
                  {:coop who :customers n :monthly-surplus surplus :value value
                   :leavers-share f :debt (:debt terms)
                   :months-to-repay (when (pos? surplus) (/ (:debt terms) surplus))
                   :stayers-hours-per-use (per-use others)}))}))

(defn figures
  "The worked figures in the notes, computed by the functions in tc."
  []
  {:credit (vec (for [p (range 1 31)] [p (tc/credit-share 30 100 10 p)]))
   :payout (tc/payout 4e6 1e6 {"a leader the council scores at 1%" 1.0 "everyone else" 99.0})
   :price (tc/price-room 0.0)
   :price-stack tc/price-stack
   :exit (tc/exit-terms 1e6 0.6)
   :open tc/named-open})
