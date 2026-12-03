(ns futon3c.xiang.scope-rules
  "Classical scope links over the settled 象 act stream.

  These rules are deliberately structural: no model call and no persistence.
  The opener set and close relation remain owned by futon3c.logic.xiang."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [futon3c.logic.xiang :as lx]
            [futon3c.xiang.turn-acts :as turn-acts]))

(def version "2026-10-15.2")

(def ^:private framing-kinds
  #{:constrain :propose :ask-action :prioritize :redirect})

(defn- reply-index [id]
  (some-> (re-find #"-r-(\d+)$" (str id)) second Long/parseLong))

(defn- fragment? [act]
  (str/includes? (str (:id act)) "-f-"))

(defn- reply? [act]
  (some? (reply-index (:id act))))

(defn- same-turn? [a b]
  (= (:turn a) (:turn b)))

(defn- edge [act opener rule]
  {:act (:id act)
   :within (:id opener)
   :rule rule
   :opener-kind (:kind opener)})

(defn within-edges
  "Apply the mined R3/R5/R4/R1 precedence to ACTS in stream order.

  R3 is the nearest earlier kernel opener in the same turn. R5 is a non-first
  reply paragraph governed by that turn's first reply paragraph. R4 is the
  nearest earlier framing fragment in the same turn. R1 is the first fragment
  of the act's turn. All four look inside the act's own turn, as the mined
  rules did (within_rules.py searches the record's own act order; 95.8% of
  labelled targets are in the same record): a cross-turn opener never
  governs, so the first act of a turn has no edge rather than a self-edge."
  [acts]
  (let [acts (vec acts)]
    (vec
     (keep identity
           (map-indexed
            (fn [idx act]
              (let [earlier (filterv #(same-turn? % act) (subvec acts 0 idx))
                    opener (last (filter #(lx/port-act? %) earlier))
                    first-reply (when (reply? act)
                                  (->> earlier
                                       (filter #(and (same-turn? % act) (reply? %)))
                                       (sort-by reply-index)
                                       first))
                    framing (last (filter #(and (= "operator" (:author %))
                                                (contains? framing-kinds (:kind %)))
                                          earlier))
                    first-fragment (first (filter #(and (same-turn? % act)
                                                       (fragment? %)) acts))]
                (cond
                  opener (edge act opener "R3")
                  (and first-reply (pos? (long (reply-index (:id act)))))
                  (edge act first-reply "R5")
                  framing (edge act framing "R4")
                  (and first-fragment (not= (:id first-fragment) (:id act)))
                  (edge act first-fragment "R1")
                  :else nil)))
            acts)))))

(defn- act-epoch
  "Whole seconds, as the kernel's visibility test reads an act's time."
  [x]
  (if (number? x) (long x) (.getEpochSecond (java.time.Instant/parse x))))

(defn- groups-of [acts]
  (group-by (juxt :turn :record) acts))

(defn- first-change
  "The earliest second at which an act of any (turn, record) group that
   differs between OLD-GROUPS and NEW-GROUPS is dated; nil when no group
   differs."
  [old-groups new-groups]
  (reduce (fn [earliest k]
            (let [o (get old-groups k) n (get new-groups k)]
              (if (= o n)
                earliest
                (reduce (fn [earliest act]
                          (let [e (act-epoch (:at act))]
                            (if (or (nil? earliest) (< e earliest)) e earliest)))
                        earliest (concat o n)))))
          nil
          (into (set (keys old-groups)) (keys new-groups))))

(def ^:private closure-cache
  "Per-turn closed ports for the last few act streams: [{:groups .. :closed
   {turn #{port-id ..}}} ..], newest first. A turn's answer is the ports open
   one second before its first act minus those open at its last act. The
   kernel's openo consults only acts visible at the asked time, and every
   link it follows (target, cites, carries-out, the sole-port inference
   within one (turn, record) group) is held by a visible act. So a turn's
   answer cannot change unless some group that differs has an act dated at
   or before that turn's last second. A session that gained a turn therefore
   recomputes that turn only, instead of every turn (145 s for a 389-turn
   session on 2026-12-03)."
  (atom []))

(defn- closed-by-turn
  "{turn #{port-id ..}} for ACTS, asking the kernel only about turns whose
   answer could differ from a cached stream's. CTX is a delay of the
   ports-context."
  [acts ctx]
  (let [groups (groups-of acts)
        through (reduce (fn [m act]
                          (update m (:turn act) (fnil max Long/MIN_VALUE) (act-epoch (:at act))))
                        {} acts)
        best (->> @closure-cache
                  (map (fn [entry] {:entry entry
                                    :first-change (first-change (:groups entry) groups)}))
                  (sort-by #(or (:first-change %) Long/MAX_VALUE) >)
                  first)
        cached (get-in best [:entry :closed])
        reusable? (fn [turn]
                    (and (contains? cached turn)
                         (or (nil? (:first-change best))
                             (< (long (through turn)) (long (:first-change best))))))
        reused (atom 0)
        closed (into {}
                     (map (fn [turn]
                            [turn (if (reusable? turn)
                                    (do (swap! reused inc) (get cached turn))
                                    (let [{:keys [before after]} (turn-acts/turn-closure @ctx turn)]
                                      (set/difference before after)))]))
                     (distinct (map :turn acts)))]
    (swap! closure-cache
           (fn [entries]
             (->> entries
                  ;; the stream this one continues is superseded
                  (remove #(and (pos? @reused) (identical? % (:entry best))))
                  (cons {:groups groups :closed closed})
                  (take 8)
                  vec)))
    closed))

(defn- close-pairs
  "The kernel's per-turn close result joined to explicit/inferred answer ids.
   One ports-context serves every turn: the inferred pairs are the same for
   all of them, and the closed set needs only the two open-port queries per
   turn, not the obligations, in-force and promulgated queries turn-ports
   also answers."
  [acts]
  (let [ctx (turn-acts/ports-context acts)
        by-id (:by-id ctx)
        explicit (lx/explicit-answers acts)
        inferred (map (juxt :answer :opener) (:inferred ctx))
        pairs (distinct (concat explicit inferred))
        closed (into #{} (mapcat val) (closed-by-turn acts (delay ctx)))]
    (for [[answer opener] pairs
          :when (and (contains? closed opener)
                     (get by-id answer) (get by-id opener)
                     (lx/port-act? (get by-id opener)))]
      [(get by-id answer) (get by-id opener)])))

(def ^:private opens-cache
  "OPEN edges by the act stream they were computed from, a few sessions
   deep. close-pairs still asks the kernel two open-port questions per turn
   (about 0.7 s for a 68-turn session on 2026-10-15), and every request for
   a session between two new turns asks over the same acts: the ledger's
   cold build asks once per turn, the Emacs overlay once per refresh. The
   stream is compared by value, so a changed act is a miss."
  (atom {}))

(def ^:private opens-in-flight
  "One computation per act stream. Before this, each request that missed the
   cache ran close-pairs itself. The ledger's client gives up after 10 s and
   asks for the next turn; the abandoned request kept computing, so a long
   session put one core.logic run per turn on the carrier threads at once and
   none of them finished (Agency stall, 2026-12-03). Later callers now wait on
   the first caller's CompletableFuture, which parks a virtual thread without
   holding its carrier."
  (atom {}))

(defn- compute-opens! [k acts]
  (let [edges (mapv (fn [[act opener]] (edge act opener "OPEN")) (close-pairs acts))]
    (swap! opens-cache (fn [cache]
                         (assoc (if (>= (count cache) 8) {} cache)
                                k {:acts acts :edges edges})))
    edges))

(defn opens-edges
  "Return classical close-to-opener edges for ports the kernel says closed."
  [acts]
  (let [acts (vec acts)
        k (hash acts)
        hit (get @opens-cache k)]
    (if (and hit (= (:acts hit) acts))
      (:edges hit)
      (let [mine (java.util.concurrent.CompletableFuture.)
            flights (swap! opens-in-flight
                           (fn [m] (if (contains? m k) m (assoc m k {:acts acts :result mine}))))
            {flight-acts :acts ^java.util.concurrent.CompletableFuture result :result} (get flights k)]
        (cond
          (identical? result mine)
          (try
            (let [edges (compute-opens! k acts)]
              (.complete mine edges)
              edges)
            (catch Throwable t
              (.completeExceptionally mine t)
              (throw t))
            (finally
              (swap! opens-in-flight dissoc k)))

          (= flight-acts acts)
          (try
            (.get result)
            (catch java.util.concurrent.ExecutionException e
              (throw (or (.getCause e) e))))

          ;; A different act stream with the same hash is in flight: compute
          ;; this one directly.
          :else (compute-opens! k acts))))))

(def ^:private within-cache
  "WITHIN edges by act stream, as opens-cache holds OPEN edges: the rules
   compare every act with its turn's others (0.3 s for 1527 acts), and the
   ledger asks about twenty turns of one unchanged stream in a row."
  (atom {}))

(defn- within-edges-cached [acts]
  (let [acts (vec acts)
        k (hash acts)
        hit (get @within-cache k)]
    (if (and hit (= (:acts hit) acts))
      (:edges hit)
      (let [edges (vec (within-edges acts))]
        (swap! within-cache (fn [cache]
                              (assoc (if (>= (count cache) 8) {} cache)
                                     k {:acts acts :edges edges})))
        edges))))

(defn scope-for-turn
  "Edges displayed for TURN-ID: that turn's acts plus the previous reply."
  [acts turn-id]
  (let [turns (vec (distinct (map :turn acts)))
        idx (.indexOf turns turn-id)
        previous (when (pos? idx) (nth turns (dec idx)))
        allowed (set (concat (for [a acts :when (= turn-id (:turn a))] (:id a))
                             (for [a acts :when (and (= previous (:turn a))
                                                     (reply? a))] (:id a))))]
    (when (neg? idx)
      (throw (ex-info (str "Unknown turn " turn-id)
                      {:reason :unknown-turn :turn turn-id})))
    (vec (filter #(contains? allowed (:act %))
                 (concat (within-edges-cached acts) (opens-edges acts))))))

(defn acts-for-turn
  "The act projection displayed with SCOPE-FOR-TURN's edges."
  [acts turn-id]
  (let [turns (vec (distinct (map :turn acts)))
        idx (.indexOf turns turn-id)]
    (when (neg? idx)
      (throw (ex-info (str "Unknown turn " turn-id)
                      {:reason :unknown-turn :turn turn-id})))
    (let [previous (when (pos? idx) (nth turns (dec idx)))]
      (vec (filter #(or (= turn-id (:turn %))
                        (and (= previous (:turn %)) (reply? %))) acts)))))
