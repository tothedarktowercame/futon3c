(ns scripts.pattern-threshold-proposals
  (:require [clojure.string :as str]
            [futon3c.agency.pattern-board :as board]
            [futon3c.agency.pattern-thresholds :as thresholds]
            [futon3c.arxana.pattern-feedback :as feedback]
            [futon3c.arxana.queries :as queries]
            [futon3c.arxana.store-http :as http]
            [futon3c.xiang.turn-store :as turn-store]))

(def out "/home/joe/storage/c67/pattern-proposals-2026-12-20.md")

(defn all-records [store type]
  (loop [after nil acc []]
    (let [page (queries/records-by-type
                store (cond-> {:type-revision type :limit 200}
                        after (assoc :after after)))
          acc (into acc (:records page))]
      (if (:truncated? page) (recur (:next-after page) acc) acc))))

(let [turns (->> (turn-store/list-records (turn-store/store) :limit Long/MAX_VALUE)
                 (filterv #(not (neg? (compare (or (get-in % [:record :created_at]) "")
                                               "2026-12-16T00:00:00Z")))))
      observations (:observations (board/board {:basis :turn-use :records turns}))
      proposals (thresholds/proposals :turn-use observations)
      cfg (feedback/default-config)
      open (all-records (:graph-store cfg) [:pattern/threshold-proposal 1])
      new-proposals (thresholds/without-open proposals open)
      results (mapv (fn [p]
                      [(:id p) (http/append-batch!
                                (:graph-store cfg) (str "pattern-threshold/" (:id p))
                                [{:operation :clusion/assert :record p}])]) new-proposals)
      lines (concat
             ["# Pattern threshold proposals — 2026-12-20"
              "Basis: `:turn-use` (interim). Records link retained turn ids and shown SHA evidence only; no focus or graph-verified revision is claimed."
              "The two scope/focus rules are omitted: mission and session are not honest substitutes for a 猴 focus header."
              "All records are proposals only; no text, selection, or offer rule was applied."
              ""
              "| Kind | Pattern/family | Diagnosis | Sessions/evidence | Record |"
              "|---|---|---|---:|---|"]
             (map (fn [p]
                    (let [c (:asserted-content p)]
                      (str "| " (:proposal/kind c) " | " (:pattern-id c) " | "
                           (:diagnosis c) " | " (count (:evidence-ids c)) " | `" (:id p) "` |")))
                  proposals))]
  (spit out (str (str/join "\n" lines) "\n"))
  (prn {:path out :proposals (count proposals)
        :already-open (- (count proposals) (count new-proposals))
        :new (count new-proposals)
        :kinds (frequencies (map #(get-in % [:asserted-content :proposal/kind]) proposals))
        :writes (frequencies (map (comp boolean :ok second) results))}))
