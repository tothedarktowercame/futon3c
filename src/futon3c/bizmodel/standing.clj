(ns futon3c.bizmodel.standing
  "How a contribution score holds up: the third candidate model in the
  Triangle Cubed modelling notes. Four ways of scoring the same members are
  set side by side, and each is put to a collusive ring and to work that
  leaves no record of its own.

    count      a member's share of the recorded units (commits)
    pagerank   standing on the graph of who asked for whose work: a worker's
               commit made at another member's request passes credit to the
               one who asked, so directing work counts though it is not
               itself a commit
    council    a panel of judges, each seeing every member's real work with
               an error; part of the error is common to the whole panel
    blend      half pagerank, half council (the rule in the notes)

  The data is the FUTON commit history (futon3c.bizmodel.ledger): the work
  is commits, and the graph is the Dispatched-By trailers.

  Not modelled: appeals, a steward's override, sealed scores and how long
  they stay sealed, and members who change what they do because of the
  score. The ring here is put in by hand."
  (:require [futon3c.bizmodel.ledger :as ledger]
            [futon3c.bizmodel.tc :as tc])
  (:import (java.util Random)))

(defn- normalise [m]
  (let [t (reduce + 0.0 (vals m))]
    (into {} (for [[k v] m] [k (if (pos? t) (/ v t) 0.0)]))))

(defn pagerank
  "PageRank over weighted `edges` {[from to] weight}: credit flows from
  `from` to `to`. `nodes` are all the members (those with no edge included).
  A member who passes credit to nobody passes it to everyone equally. Returns
  {member score}, summing to 1."
  [nodes edges & {:keys [damping iterations] :or {damping 0.85 iterations 100}}]
  (let [nodes (vec (distinct (concat nodes (mapcat key edges))))
        n (count nodes)
        out (reduce (fn [m [[f _] w]] (update m f (fnil + 0.0) w)) {} edges)
        start (zipmap nodes (repeat (/ 1.0 n)))]
    (loop [i 0 score start]
      (if (= i iterations)
        score
        (let [dangling (reduce + 0.0 (for [v nodes :when (not (pos? (get out v 0.0)))] (score v)))
              base (+ (/ (- 1.0 damping) n) (* damping (/ dangling n)))
              flow (reduce (fn [m [[f t] w]] (update m t (fnil + 0.0) (* damping (score f) (/ w (out f)))))
                           {} edges)]
          (recur (inc i) (into {} (for [v nodes] [v (+ base (get flow v 0.0))]))))))))

(defn council
  "A panel's view of `truth` {member amount}. Each of `:judges` judges sees
  each member's amount multiplied by exp(noise x error); `:shared` (0..1) is
  the part of the error's variance that is the same for every judge (a
  member the whole panel over- or under-rates), the rest is each judge's
  own. The panel's score is the mean of the judges' shares. `:captured`
  {member factor} multiplies what every judge sees of a member (a ring that
  has the panel's ear). The same `:seed` gives the same view."
  [truth & {:keys [judges noise shared seed captured] :or {judges 5 noise 0.5 shared 0.5 seed 0 captured {}}}]
  (let [rng (Random. (long seed))
        members (vec (sort (keys truth)))
        common (zipmap members (repeatedly (count members) #(.nextGaussian rng)))
        views (vec (for [_ (range judges)]
                     (normalise
                      (into {} (for [m members]
                                 [m (* (truth m) (get captured m 1.0)
                                       (Math/exp (* noise (+ (* (Math/sqrt shared) (common m))
                                                             (* (Math/sqrt (- 1.0 shared)) (.nextGaussian rng))))))])))))]
    (into {} (for [m members] [m (/ (reduce + 0.0 (map #(% m) views)) judges)]))))

(defn scores
  "The four scores for `work` {member units} and dispatch `edges`
  {[dispatcher worker] commits}. Credit on the graph flows from the worker to
  the one who asked. Options: `:weight` (pagerank's part of the blend,
  default 0.5) and those of `council` and `pagerank`."
  [work edges & {:keys [weight] :or {weight 0.5} :as opts}]
  (let [members (distinct (concat (keys work) (mapcat key edges)))
        work (merge (zipmap members (repeat 0.0)) work)
        credit (into {} (for [[[dispatcher worker] n] edges] [[worker dispatcher] n]))
        pr (apply pagerank members credit (mapcat identity (select-keys opts [:damping :iterations])))
        cv (apply council work (mapcat identity (select-keys opts [:judges :noise :shared :seed :captured])))]
    {:count (normalise work) :pagerank pr :council cv
     :blend (tc/blend pr cv :weight weight)}))

(defn with-ring
  "`work` and `edges` after `ring` (a list of members) collude: each makes
  `extra` more commits, every one of them recorded as asked for by the next
  member of the ring. The commits are real commits and add nothing."
  [work edges ring extra]
  (let [ring (vec ring) k (count ring)]
    [(reduce (fn [w m] (update w m (fnil + 0.0) extra)) work ring)
     (reduce (fn [e i] (update e [(ring (mod (inc i) k)) (ring i)] (fnil + 0.0) extra))
             edges (range k))]))

(defn ring-test
  "Put a ring into the data and see what each score gives it. The ring is
  `ring` if given, else the `:size` members just below the middle by units.
  The council judges the work before the ring's padding (it is taken to see
  through padding, with its usual error) unless `:captured` names a factor by
  which the whole panel over-rates ring members. Returns, for each score, the
  ring's combined share before and after, and how many of the other members'
  scores fall by more than a hundredth of their value."
  [work edges & {:keys [ring size extra captured] :or {size 4 extra 50.0} :as opts}]
  (let [score-opts (mapcat identity (select-keys opts [:weight :judges :noise :shared :seed :damping]))
        by-units (sort-by (juxt val key) work)
        ring (vec (or ring (map key (take size (drop (max 0 (- (quot (count by-units) 2) size)) by-units)))))
        [work' edges'] (with-ring work edges ring extra)
        before (apply scores work edges score-opts)
        ;; the padded graph and count, but the council still sees the honest work
        padded (apply scores work' edges' score-opts)
        capture (when captured (zipmap ring (repeat captured)))
        seen (apply scores work edges (concat score-opts (when capture [:captured capture])))
        pr (:pagerank padded) cv (:council seen)
        after {:count (:count padded) :pagerank pr :council cv
               :blend (tc/blend pr cv :weight (:weight opts 0.5))}
        ring-set (set ring)
        share (fn [m] (reduce + 0.0 (map #(get m % 0.0) ring)))]
    {:ring ring :extra extra :captured captured
     :scores (vec (for [k [:count :pagerank :council :blend]
                        :let [b (before k) a (after k)]]
                    {:score (name k) :ring-before (share b) :ring-after (share a)
                     :times (if (pos? (share b)) (/ (share a) (share b)) 0.0)
                     :others-who-lose (count (for [[m v] b :when (and (not (ring-set m)) (< (get a m 0.0) (* 0.99 v)))] m))
                     :others (- (count b) (count ring))}))}))

(defn council-error
  "How far a panel is from the work it judges, as counts of members: over
  `:seeds` drawings, the middle number of members whose council share is more
  than twice, or less than half, their share of the work. For each
  [judges shared] in `cases`."
  [work cases & {:keys [noise seeds] :or {noise 0.5 seeds 41}}]
  (let [truth (normalise work)
        live (count (filter pos? (vals truth)))]
    (vec (for [[judges shared] cases
               :let [off (sort (for [seed (range seeds)
                                     :let [cv (council work :judges judges :shared shared :noise noise :seed seed)]]
                                 (count (for [[m t] truth :when (and (pos? t) (or (> (cv m) (* 2 t)) (< (cv m) (/ t 2))))] m))))]]
           {:judges judges :shared shared :noise noise :members live
            :misjudged (nth off (quot seeds 2))}))))

(defn view
  "Everything a notebook shows, from the FUTON commit history since `:since`."
  [& {:keys [since] :or {since "2026-10-01"} :as opts}]
  (let [src (ledger/futon-contributions :since since)
        d (ledger/futon-dispatches :since since)
        signed? (fn [m] (boolean (re-matches #"[a-z]+-\d+" m)))
        work (reduce (fn [m e] (cond-> m (signed? (:member e)) (update (:member e) (fnil + 0.0) (:units e))))
                     {} (:entries src))
        edges (into {} (for [[[f t] n] (:edges d) :when (and (signed? f) (signed? t))] [[f t] (double n)]))
        s (apply scores work edges (mapcat identity (dissoc opts :since)))
        asked (reduce (fn [m [[f _] n]] (update m f (fnil + 0.0) n)) {} edges)
        members (sort-by (comp - #(get-in s [:blend %])) (keys (:count s)))]
    {:warrant (ledger/warrant src {:computed-by "futon3c.bizmodel.standing"
                                   :members-scored "signed agent ids only (name-number); unsigned and human commits are left out"
                                   :graph (str "Dispatched-By trailers naming an agent and session: " (reduce + 0 (vals (:edges d)))
                                               " commits on " (count (:edges d)) " edges; credit flows from the worker to the one who asked")
                                   :not-on-the-graph {:channels (:channels d) :self-dispatched (:self d)
                                                      :no-trailer (:undispatched d)}
                                   :pagerank {:damping 0.85 :iterations 100}
                                   :council {:judges 5 :noise 0.5 :shared 0.5 :seed 0 :sees "commits, with error"}
                                   :blend "half pagerank, half council"})
     :members (count members) :edges (count edges)
     :rows (vec (for [m members]
                  {:member m :commits (get work m 0.0) :asked-for (get asked m 0.0)
                   :count (get-in s [:count m]) :pagerank (get-in s [:pagerank m])
                   :council (get-in s [:council m]) :blend (get-in s [:blend m])}))
     :rings (vec (for [[size extra captured] [[4 50.0 nil] [4 200.0 nil] [8 50.0 nil] [4 50.0 3.0]]]
                   (ring-test work edges :size size :extra extra :captured captured)))
     :council-error (council-error work [[1 0.0] [5 0.0] [25 0.0] [5 0.5] [25 0.5] [25 1.0]])}))
