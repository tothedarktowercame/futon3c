(ns futon3c.cascade.link-coverage
  "Every open Giraffe item has a row, or is reported (claude-14's ask, 2026-11-27; Joe the same
  day: \"clear assurances that work is linked to identified benefits\").

  For the newest Giraffe field run, each open item (state-group neither completed nor cancelled)
  falls in exactly one class:
    :rowed     futon3c.cascade.live-r1/item-paths knows it. Since 2026-11-30 that is a
               :cascade/builds link in the store (including one whose capability reaches no
               population, which item-paths reports as typed). With :links :files: a seed
               card's :sources, an accepted link (link-decisions.json :links), a
               benefit-ambiguous or shadow row, or a typed reason (link-reasons.json).
    :gap-only  no row, but a seed gap lists it in :items. The 11-24 link pass counted that as a
               link; item-paths does not read gap :items, so it is reported apart.
    :unrowed   neither: a new item nobody has read yet. Listed by id, never dropped.
  An unreadable run refuses with read-items' typed reason; it is never an empty list.

  Run by the multi watcher's Giraffe hook (futon3c.cascade.giraffe-transitions) on every new
  run; callable by hand as (coverage {})."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [futon3c.cascade.giraffe-transitions :as gt]
            [futon3c.cascade.live-r1 :as live-r1]))

(def closed-groups #{"completed" "cancelled"})

(defn- gap-items [seed-path]
  (let [seed (edn/read-string {:default (fn [_ v] v)} (slurp seed-path))]
    (set (for [g (:gaps seed) i (:items g)] (str/lower-case (name i))))))

(defn classify
  "Pure: read-items result, item-paths map, set of gap item ids -> the summary."
  [run paths gaps]
  (let [open (sort-by :id (remove #(closed-groups (:state-group %)) (vals (:items run))))
        cls (fn [{:keys [id]}]
              (let [k (str/lower-case id)]
                (cond (contains? paths k) :rowed
                      (gaps k) :gap-only
                      :else :unrowed)))
        by (group-by cls open)]
    {:status :ok :run-id (:run-id run) :open (count open)
     :rowed (count (:rowed by))
     :gap-only (mapv :id (:gap-only by))
     :unrowed (mapv :id (:unrowed by))}))

(defn coverage
  "Classify the open items of the newest field run under root. Options: :root, :seed-path,
  :decisions-path, :reasons-path (defaults are the live files)."
  [{:keys [root seed-path] :or {root gt/default-root seed-path live-r1/default-seed-path} :as opts}]
  (if-let [newest (first (gt/field-runs-desc root 1))]
    (let [run (gt/read-items newest)]
      (if (not= :ok (:status run))
        run
        (classify run (live-r1/item-paths (assoc opts :seed-path seed-path)) (gap-items seed-path))))
    {:status :refused :reason :no-field-run :root root}))
