(ns futon3c.diagramprover.causal.health
  "Pure per-arrow health evaluation. Callers materialise observations; this
   namespace neither reads stores nor changes machine behaviour."
  (:require [clojure.set :as set]))

(def default-policy {:trailing-buckets 3 :drop-margin 0.10 :minimum-eligible 20})

(defn arrow-id [{:keys [from to]}] (str (name from) "__" (name to)))
(defn- ratio [{:keys [eligible present]}]
  (when (pos? (long (or eligible 0))) (/ (double (or present 0)) eligible)))
(defn- flag [kind arrow bucket more]
  (merge {:kind kind :arrow (arrow-id arrow) :bucket bucket} more))

(defn evaluate
  "MODEL, LOCATORS and WINDOW -> cells, totals, flags and health-note comparison.
   A locator supplies :buckets [{:bucket :eligible :present :complete?
   :eligible-keys :present-keys}], or a non-evaluable :kind."
  [model locators window]
  (let [policy (merge default-policy (:policy window))
        arrows (mapv #(update-keys % keyword) (:arrows model))
        by-arrow (into {} (map (juxt (comp arrow-id #(update-keys % keyword)) identity)) locators)
        results
        (mapv
         (fn [arrow]
           (let [loc (get by-arrow (arrow-id arrow) {:kind :no-record})
                 kind (keyword (:kind loc)) buckets (vec (:buckets loc))
                 cells (mapv (fn [b]
                               (assoc b :cell
                                      (cond (false? (:complete? b)) :could-not-determine
                                            (pos? (long (or (:present b) 0))) :present
                                            (pos? (long (or (:eligible b) 0))) :absent
                                            :else :n-a))) buckets)
                 blind (when (= kind :no-record) [(flag :blind arrow nil {})])
                 unknown (when (= kind :incomplete-read)
                           [(flag :could-not-determine arrow nil {:reason (:reason loc)})])
                 silent (when-not (#{:no-record :code-only :incomplete-read} kind)
                          (keep #(when (and (:complete? %) (pos? (long (or (:eligible %) 0)))
                                            (zero? (long (or (:present %) 0))))
                                   (flag :silent arrow (:bucket %) {:eligible (:eligible %)})) cells))
                 diverged (when (:keyed? loc)
                            (keep (fn [b]
                                    (let [e (set (:eligible-keys b)) p (set (:present-keys b))
                                          delta (set/union (set/difference e p) (set/difference p e))]
                                      (when (and (:complete? b)
                                                 (contains? b :eligible-keys)
                                                 (contains? b :present-keys)
                                                 (seq delta))
                                        (flag :diverged arrow (:bucket b)
                                              {:unmatched-count (count delta)})))) cells))
                 dropped (when-not (#{:no-record :code-only :incomplete-read} kind)
                           (keep-indexed
                            (fn [i b]
                              (let [n (:trailing-buckets policy)
                                    prior (subvec cells (max 0 (- i n)) i)
                                    pe (reduce + 0 (map #(or (:eligible %) 0) prior))
                                    pp (reduce + 0 (map #(or (:present %) 0) prior))
                                    base (when (pos? pe) (/ (double pp) pe)) cur (ratio b)]
                                (when (and (= n (count prior)) (:complete? b)
                                           (>= (long (or (:eligible b) 0)) (:minimum-eligible policy))
                                           cur (pos? cur) base
                                           (>= (- base cur) (:drop-margin policy)))
                                  (flag :dropped arrow (:bucket b)
                                        {:trailing-rate base :rate cur :eligible (:eligible b)}))))
                            cells))
                 flags (vec (concat blind unknown silent diverged dropped))
                 totals {:eligible (reduce + 0 (map #(or (:eligible %) 0) cells))
                         :present (reduce + 0 (map #(or (:present %) 0) cells))
                         :absent (reduce + 0 (map #(if (= :absent (:cell %)) (:eligible %) 0) cells))}
                 state (cond (= kind :code-only) :code-only (= kind :no-record) :blind
                             (= kind :incomplete-read) :could-not-determine
                             (some #(= :silent (:kind %)) flags) :silent
                             (some #(= :diverged (:kind %)) flags) :diverged
                             (some #(= :dropped (:kind %)) flags) :dropped :else :carrying)]
             {:arrow (arrow-id arrow) :from (:from arrow) :to (:to arrow) :kind kind
              :state state :cells cells :totals totals :flags flags :health (:health arrow)}))
         arrows)
        flags (vec (mapcat :flags results))
        noted (set (keep #(when (:health %) (:arrow %)) results))
        flagged (set (map :arrow flags))]
    {:unit (:unit window) :from (:from window) :to (:to window)
     :arrows results :flags flags
     :health-comparison {:confirmed (sort (set/intersection noted flagged))
                         :notes-with-no-flag (sort (set/difference noted flagged))
                         :flags-with-no-note (sort (set/difference flagged noted))}}))

(defn last-present
  "Last arrow marked present in one ordered run row."
  [ordered-arrows row]
  (last (keep #(when (= :present (get row %)) %) ordered-arrows)))
