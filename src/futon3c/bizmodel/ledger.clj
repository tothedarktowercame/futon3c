(ns futon3c.bizmodel.ledger
  "A credit ledger: who is paid what when a project's income is shared by
  recorded contribution, under different rules for how long a contribution
  goes on counting. The first of the candidate models in the Triangle Cubed
  modelling notes, and the first model here with individual members who
  differ.

  A ledger is a list of entries {:project :period :member :units}: `member`
  contributed `units` to `project` in `period` (periods are consecutive
  integers). A rule turns each member's past entries on a project into a
  weight at each period; a project's income for the period is shared in
  proportion to the weights.

    :dilution  every unit counts for ever; a share shrinks only as others
               add units (the rule in the notes, tc/credit-share)
    :decay     a unit counts half as much every :half-life periods
    :cap       dilution, with no member above :cap of a project; the excess
               goes to the others in proportion
    :hybrid    :keep of each unit counts for ever and the rest decays, then
               the cap
    :current   only this period's units count (a wage for work done)

  Income is invented. `:income` is a number every project earns each period
  from its first entry on, whoever worked on it and however much, or a map
  {project income-per-period}. `income-by-use` makes such a map from how
  much the other FUTON repositories import each one's Clojure namespaces
  (`futon-use`), so that a project is paid for being used.

  Two sources of entries: `population` draws members who differ in how much
  they do, when they arrive, how long they stay and what they work on;
  `futon-contributions` reads the commit history of the FUTON repositories,
  one project per repository and one unit per commit.

  Nothing here is summed across members into one figure of inequality:
  results are per member, or counts of members (Joe's ruling on combining
  benefits; the notes ask for a Gini coefficient, which this leaves out)."
  (:require [clojure.java.shell :as sh]
            [clojure.string :as str])
  (:import (java.time LocalDate)
           (java.time.temporal ChronoUnit)
           (java.util Random)))

(def rules
  "The rules compared, in a fixed order."
  [[:dilution {}]
   [:decay {:half-life 4.0}]
   [:cap {:cap 0.25}]
   [:hybrid {:keep 0.3 :half-life 4.0 :cap 0.25}]
   [:current {}]])

(defn- capped
  "Shares {member share} summing to 1, with none above `cap`: the excess is
  shared among those below it in proportion, repeatedly. If everyone would be
  at the cap, the shares are left equal."
  [shares cap]
  (if (<= (* cap (count shares)) 1.0)
    (zipmap (keys shares) (repeat (/ 1.0 (count shares))))
    (loop [fixed {} free shares]
      (let [room (- 1.0 (* cap (count fixed)))
            total (reduce + 0.0 (vals free))
            scaled (into {} (for [[m s] free] [m (if (pos? total) (* room (/ s total)) 0.0)]))
            over (filter #(> (val %) (+ cap 1e-12)) scaled)]
        (if (empty? over)
          (merge (zipmap (keys fixed) (repeat cap)) scaled)
          (recur (into fixed (map (fn [[m _]] [m cap]) over))
                 (apply dissoc free (map key over))))))))

(defn- shares-over-time
  "For one project: {period {member share}} from its first entry to `end`.
  `units` is {period {member units}}."
  [units end [rule {:keys [half-life cap] kept :keep :or {half-life 4.0 cap 1.0 kept 0.0}}]]
  (let [start (apply min (keys units))
        fade (Math/pow 0.5 (/ 1.0 half-life))]
    (loop [p start ever {} fading {} out {}]
      (if (> p end)
        out
        (let [now (get units p {})
              ever (merge-with + ever now)
              fading (merge-with + (into {} (for [[m w] fading] [m (* w fade)])) now)
              weight (case rule
                       :dilution ever
                       :cap ever
                       :decay fading
                       :current now
                       :hybrid (into {} (for [m (keys ever)]
                                          [m (+ (* kept (ever m)) (* (- 1.0 kept) (get fading m 0.0)))])))
              total (reduce + 0.0 (vals weight))
              share (when (pos? total)
                      (cond-> (into {} (for [[m w] weight :when (pos? w)] [m (/ w total)]))
                        (#{:cap :hybrid} rule) (capped cap)))]
          (recur (inc p) ever fading (cond-> out share (assoc p share))))))))

(defn payouts
  "Every payment under `rule` ([rule-name options]): a list of
  {:project :period :member :amount}. Each project pays its income (`:income`:
  a number for all, default 1, or {project income}; a project not in the map
  earns nothing) in every period from its first entry to the last period of
  the ledger; in a period where no weight is left on a project (possible only
  under :current) its income goes unpaid."
  [entries rule & {:keys [income] :or {income 1.0}}]
  (let [end (apply max (map :period entries))
        by-project (group-by :project entries)
        income-of (if (map? income) #(double (get income % 0.0)) (constantly (double income)))]
    (vec (for [[project es] (sort-by key by-project)
               :let [income (income-of project)
                     units (reduce (fn [m e] (update-in m [(:period e) (:member e)] (fnil + 0.0) (:units e))) {} es)]
               [p share] (sort-by key (shares-over-time units end rule))
               [m s] (sort-by key share)]
           {:project project :period p :member m :amount (* income s)}))))

(defn- sum-by [k v xs] (reduce (fn [m x] (update m (k x) (fnil + 0.0) (v x))) {} xs))

(defn members
  "One row per member under `rule`: units contributed, the first and last
  period they worked, what they are paid in all, what they are paid per unit,
  how much of it comes in periods when they did no work at all, and how much
  their pay varies from period to period once it has started (standard
  deviation over mean)."
  [entries rule & opts]
  (let [pays (apply payouts entries rule opts)
        end (apply max (map :period entries))
        units (sum-by :member :units entries)
        worked (reduce (fn [m e] (update m (:member e) (fnil conj #{}) (:period e))) {} entries)
        by-member (group-by :member pays)]
    (vec (for [[m u] (sort-by key units)
               :let [mine (get by-member m [])
                     per (sum-by :period :amount mine)
                     paid (reduce + 0.0 (vals per))
                     idle (reduce + 0.0 (for [[p a] per :when (not ((worked m) p))] a))
                     first-p (apply min (worked m))
                     series (map #(get per % 0.0) (range first-p (inc end)))
                     mean (/ (reduce + 0.0 series) (count series))
                     sd (Math/sqrt (/ (reduce + 0.0 (map #(let [d (- % mean)] (* d d)) series)) (count series)))]]
           {:member m :units u :first first-p :last (apply max (worked m))
            :periods-worked (count (worked m))
            :paid paid :per-unit (/ paid u) :paid-while-idle idle
            :variation (if (pos? mean) (/ sd mean) 0.0)}))))

(defn compare-rules
  "Each rule against the first (dilution): how many members it pays more,
  how many less, and for members in the earliest and the latest third by
  when they first worked, the middle member's pay per unit. `:tolerance` is
  the change in a member's total, as a part of it, below which they count as
  paid the same."
  [entries & {:keys [rule-list tolerance income] :or {rule-list rules tolerance 0.01 income 1.0}}]
  (let [table (fn [rule] (into {} (map (juxt :member identity)) (members entries rule :income income)))
        base (table (first rule-list))
        median (fn [xs] (when (seq xs) (nth (sort xs) (quot (count xs) 2))))
        order (sort-by (juxt :first :member) (vals base))
        third (max 1 (quot (count order) 3))
        early (set (map :member (take third order)))
        late (set (map :member (take-last third order)))]
    (vec (for [[rule-name opts :as rule] rule-list
               :let [t (table rule)
                     change (for [[m row] t :let [b (:paid (base m))]]
                              (cond (> (:paid row) (* b (+ 1 tolerance))) :more
                                    (< (:paid row) (* b (- 1 tolerance))) :less
                                    :else :same))
                     f (frequencies change)]]
           {:rule (name rule-name) :options opts :members (count t)
            :paid-more (:more f 0) :paid-less (:less f 0) :paid-the-same (:same f 0)
            :paid (reduce + 0.0 (map :paid (vals t)))
            :paid-nothing (count (filter #(zero? (:paid %)) (vals t)))
            :early-per-unit (median (for [[m row] t :when (early m)] (:per-unit row)))
            :late-per-unit (median (for [[m row] t :when (late m)] (:per-unit row)))
            :paid-while-idle (reduce + 0.0 (map :paid-while-idle (vals t)))}))))

(defn stay-or-move
  "What one more unit is worth to `member`, placed in `period` on each
  project: the rise in their pay over that period and the `horizon` after it.
  Returns rows {:project :worked-on-before? :their-units :gain}, largest
  first. A rule under which the largest gain is always on a project the
  member has not worked on pays people to move."
  [entries rule member period & {:keys [horizon income] :or {horizon 6 income 1.0}}]
  (let [upto (filter #(<= (:period %) (+ period horizon)) entries)
        mine (fn [es] (reduce + 0.0 (for [x (payouts es rule :income income)
                                          :when (and (= member (:member x)) (>= (:period x) period))]
                                      (:amount x))))
        base (mine upto)
        had (sum-by :project :units (filter #(and (= member (:member %)) (< (:period %) period)) entries))
        live (distinct (map :project (filter #(<= (:period %) period) entries)))]
    (vec (sort-by (comp - :gain)
                  (for [project live]
                    {:project project :worked-on-before? (contains? had project)
                     :their-units (get had project 0.0)
                     :gain (- (mine (conj upto {:project project :period period :member member :units 1.0}))
                              base)})))))

;; --- two sources of entries -----------------------------------------------------------

(defn population
  "A drawn ledger. Each member has a rate of work (some do ten times what
  others do), a period they arrive, a number of periods they stay, and one
  project they mostly work on; projects start at different times. The same
  `:seed` gives the same ledger."
  [& {:keys [n-members n-projects periods seed] :or {n-members 30 n-projects 5 periods 36 seed 0}}]
  (let [rng (Random. (long seed))
        starts (vec (cons 0 (repeatedly (dec n-projects) #(.nextInt rng (max 1 (quot periods 2))))))]
    (vec (for [i (range n-members)
               :let [rate (Math/exp (* 1.1 (.nextGaussian rng)))
                     arrive (.nextInt rng (max 1 (- periods 3)))
                     stay (+ 2 (.nextInt rng (max 1 (quot periods 2))))
                     home (.nextInt rng n-projects)]
               p (range arrive (min periods (+ arrive stay)))
               :let [project (if (< (.nextDouble rng) 0.8) home (.nextInt rng n-projects))
                     units (* rate (+ 0.5 (.nextDouble rng)))]
               :when (>= p (starts project))]
           {:project (str "project " (inc project)) :period p
            :member (format "member %02d" (inc i)) :units units}))))

(def futon-repos
  "The FUTON repositories read by `futon-contributions`: those under ~/code
  whose origin is the tothedarktowercame organisation."
  ["futon0" "futon1b" "futon2" "futon2a" "futon3" "futon3a" "futon3b" "futon3c" "futon4" "futon4a"
   "futon5" "futon6" "futon7"])

(defn- contributor
  "Who a commit is credited to. A commit signed by the commit hook carries
  the agent's id. Before the hook (2026-09-30) only the model family in a
  co-author line, or nothing, tells an agent's commit from Joe's, so those
  are credited to a model family or to the git author."
  [author agent-id co-author]
  (cond (seq agent-id) (first (str/split agent-id #","))
        (seq co-author) (str "unsigned: " (-> (first (str/split co-author #","))
                                              (str/replace #"\s*<.*" "") (str/replace #"\s*\(.*" "")))
        (re-find #"Corneli" author) "Joe, or an agent committing unsigned"
        :else author))

(def futon-contributions
  "The commit history of `futon-repos` as a ledger: one project per
  repository, one unit per commit, periods of `:days` (default 7) counted
  from `:since` (default 2026-10-01, the first full month in which commits
  are signed with the agent's id). Returns {:entries :since :days :commits}.
  Reads git each time the options change; nothing leaves this machine."
  (memoize
   (fn [& {:keys [since days root] :or {since "2026-10-01" days 7 root "/home/joe/code"}}]
     (let [day0 (LocalDate/parse since)
           fmt "%as|%an|%(trailers:key=Agent-Id,valueonly,separator=%x2C)|%(trailers:key=Co-Authored-By,valueonly,separator=%x2C)"
           rows (for [repo futon-repos
                      :let [{:keys [exit out]} (sh/sh "git" "-C" (str root "/" repo) "log"
                                                      (str "--since=" since) (str "--format=" fmt))]
                      :when (zero? exit)
                      line (str/split-lines out)
                      :when (seq line)
                      :let [[date author agent co] (str/split line #"\|" -1)
                            period (quot (.between ChronoUnit/DAYS day0 (LocalDate/parse date)) days)]
                      :when (>= period 0)]
                  {:project repo :period (long period) :member (contributor author agent co)})
           counted (frequencies rows)]
       {:since since :days days :commits (count rows)
        :entries (vec (for [[k n] (sort-by (comp (juxt :project :period :member) key) counted)]
                        (assoc k :units (double n))))}))))

(defn futon-heads
  "The commit each of `futon-repos` is at now: what a figure read off the
  trees or the histories was computed from."
  [& {:keys [root] :or {root "/home/joe/code"}}]
  (into (sorted-map)
        (for [repo futon-repos
              :let [{:keys [exit out]} (sh/sh "git" "-C" (str root "/" repo) "rev-parse" "--short=10" "HEAD")]
              :when (zero? exit)]
          [repo (str/trim out)])))

(defn warrant
  "What a figure computed from the FUTON repositories rests on, to be stored
  beside it: the commits read, the rules that turned them into entries, and
  what was left out. `more` is merged in (the credit rule, the income, ...)."
  [{:keys [since days commits]} more]
  (merge
   {:computed-by "futon3c.bizmodel.ledger"
    :read-at (str (java.time.Instant/now))
    :repositories (futon-heads)
    :history (str "git log --since=" since " on each repository's current branch; " commits " commits")
    :period (str days " days, counted from " since)
    :unit "one commit is one unit, whatever its size"
    :member "the first Agent-Id trailer; without one, the model family in a Co-Authored-By line; without that, the git author"
    :left-out ["work that is not a commit" "commits on other branches" "repositories outside the tothedarktowercame organisation"]}
   more))

(def futon-dispatches
  "Who asked for whose work, read off the Dispatched-By trailers of commits
  in `futon-repos` since `:since`. A trailer naming an agent, with or without a session
  ('claude-4/b3a5...'), gives an edge from that agent to the committing agent;
  a trailer naming a channel ('auto-bellback', 'work-orders', a loop) names
  no member and is counted under :channels; an agent's own dispatches of
  itself are counted under :self. Returns {:edges {[dispatcher worker] commits}
  :channels {channel commits} :self n :undispatched n :commits n}."
  (memoize
   (fn [& {:keys [since root] :or {since "2026-10-01" root "/home/joe/code"}}]
     (let [fmt "%(trailers:key=Agent-Id,valueonly,separator=%x2C)|%(trailers:key=Dispatched-By,valueonly,separator=%x2C)"
           rows (for [repo futon-repos
                      :let [{:keys [exit out]} (sh/sh "git" "-C" (str root "/" repo) "log"
                                                      (str "--since=" since) (str "--format=" fmt))]
                      :when (zero? exit)
                      line (str/split-lines out)
                      :let [[agent by] (str/split line #"\|" -1)
                            worker (first (str/split (or agent "") #","))
                            by (first (str/split (or by "") #","))
                            [_ dispatcher] (re-matches #"([a-z]+-\d+)(?:/\S+)?" (or by ""))]]
                  (cond (or (str/blank? worker) (str/blank? by)) [:undispatched]
                        (nil? dispatcher) [:channel by]
                        (= dispatcher worker) [:self]
                        :else [:edge [dispatcher worker]]))
           f (frequencies rows)]
       {:since since :commits (count rows)
        :edges (into {} (for [[[k e] n] f :when (= k :edge)] [e n]))
        :channels (into (sorted-map) (for [[[k c] n] f :when (= k :channel)] [c n]))
        :self (get f [:self] 0) :undispatched (get f [:undispatched] 0)}))))

(def futon-use
  "How much each of `futon-repos` is used by the others, measured by imports
  of Clojure namespaces in the files git tracks today (.clj .cljc .cljs .bb).
  A file's ns form is searched for the names of namespaces defined in exactly
  one other repository. Returns {:edges [{:from :to :imports :namespaces}]
  :by-project {repo {:imports :namespaces :users}}}: for each repository, how
  many importing files there are elsewhere, how many of its namespaces are
  imported from elsewhere, and from how many repositories. This is the tree
  as it stands, not as it stood in any earlier period, and it sees no use
  that is not a Clojure import (elisp, Python, Lean, HTTP calls, people)."
  (memoize
   (fn [& {:keys [root] :or {root "/home/joe/code"}}]
     (let [heads (for [repo futon-repos
                       :let [{:keys [exit out]} (sh/sh "git" "-C" (str root "/" repo) "ls-files"
                                                       "*.clj" "*.cljc" "*.cljs" "*.bb")]
                       :when (zero? exit)
                       f (str/split-lines out)
                       :when (seq f)
                       :let [file (java.io.File. (str root "/" repo "/" f))]
                       :when (.isFile file)
                       :let [text (slurp file)
                             at (str/index-of text "(ns ")]
                       :when at
                       :let [rest-of (subs text at)
                             end (str/index-of rest-of "\n(" 1)]]
                   {:repo repo
                    :ns (second (re-find #"\(ns\s+(?:\^\S+\s+)*([a-zA-Z][\w.\-]*)" rest-of))
                    :head (if end (subs rest-of 0 end) rest-of)})
           homes (reduce (fn [m {:keys [repo ns]}] (cond-> m ns (update ns (fnil conj #{}) repo))) {} heads)
           home (into {} (for [[n rs] homes :when (= 1 (count rs))] [n (first rs)]))
           uses (for [{:keys [repo head]} heads
                      n (distinct (re-seq #"[a-zA-Z][\w\-]*(?:\.[\w\-]+)+" head))
                      :let [to (home n)]
                      :when (and to (not= to repo))]
                  {:from repo :to to :ns n})
           by-edge (group-by (juxt :from :to) uses)
           by-to (group-by :to uses)]
       {:edges (vec (for [[[from to] us] (sort-by (comp - count val) by-edge)]
                      {:from from :to to :imports (count us) :namespaces (count (distinct (map :ns us)))}))
        :by-project (into (sorted-map)
                          (for [repo futon-repos :let [us (by-to repo)]]
                            [repo {:imports (count us) :namespaces (count (distinct (map :ns us)))
                                   :users (count (distinct (map :from us)))}]))}))))

(defn income-by-use
  "Income per project per period in proportion to use, summing over the
  projects to what they would earn in a period at 1 each. `:measure` is :imports (importing files
  elsewhere), :namespaces (how many of its namespaces are imported from
  elsewhere) or :users (how many repositories import it). `:base` is the part
  of the total shared equally whatever the use."
  [& {:keys [measure base] :or {measure :namespaces base 0.0}}]
  (let [by (:by-project (futon-use))
        n (count by)
        total (reduce + 0.0 (map measure (vals by)))]
    (into {} (for [[repo u] by]
               [repo (+ base (* (- 1.0 base) n (if (pos? total) (/ (measure u) total) 0.0)))]))))

(defn view
  "Everything a notebook shows for one ledger. `source` is \"futons\" or
  \"drawn\". `:income` is \"flat\" (every project earns 1 a period) or, for
  the futons, \"imports\", \"namespaces\" or \"users\" (`income-by-use`);
  other options go to the source."
  [source & {:keys [income] :or {income "flat"} :as opts}]
  (let [opts (dissoc opts :income)
        {:keys [entries] :as src} (if (= source "futons")
                                    (apply futon-contributions (mapcat identity opts))
                                    {:entries (apply population (mapcat identity opts))})
        by-use? (and (= source "futons") (not= income "flat"))
        income (if by-use?
                 (with-meta (income-by-use :measure (keyword income)) {:measure-used (keyword income)})
                 1.0)
        table (members entries (first rules) :income income)
        busiest (:member (apply max-key :units table))
        last-p (apply max (map :period entries))
        at (max 0 (- last-p 6))]
    {:source source :info (dissoc src :entries)
     :warrant (when (= source "futons")
                (warrant src {:income (if by-use?
                                        (str "shared among projects by " (name (:measure-used (meta income) :use))
                                             " (futon-use: Clojure namespace imports between repositories, in the trees at the commits above)")
                                        "1 per project per period, invented")
                              :rules (into {} (for [[n o] rules] [(name n) o]))
                              :paid-the-same-within 0.01}))
     :income (when by-use? income)
     :use (when (= source "futons")
            (let [u (futon-use)
                  units (sum-by :project :units entries)]
              {:edges (:edges u)
               :projects (vec (for [[repo row] (:by-project u)] (assoc row :project repo :units (get units repo 0.0))))}))
     :projects (vec (sort (distinct (map :project entries))))
     :periods (inc last-p) :members (count table) :units (reduce + 0.0 (map :units entries))
     :rules (compare-rules entries :income income)
     :by-rule (into {} (for [[n :as rule] rules] [(name n) (members entries rule :income income)]))
     :stay-or-move {:member busiest :period at
                    :by-rule (into {} (for [[n :as rule] rules]
                                        [(name n) (stay-or-move entries rule busiest at :income income)]))}}))
