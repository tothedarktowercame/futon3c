(ns futon3c.agency.pattern-tally
  "The tally of M-pattern-donkey: per pattern, count how the agents answered
   when the pattern's line was shown to them, from the :pattern_use written
   on turn records by futon3c.agency.pattern-use.

   Only records whose :pattern_use has :source \"line\" count: the other
   sources (\"named\", \"no-line\", \"line-other-pattern\", ...) carry no
   usable outcome. A pattern never counted is absent from the map; absence
   is not zero. There is no score and no ranking beyond the printed order."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [futon3c.xiang.turn-store :as turn-store])
  (:gen-class))

(def ^:private outcome->field
  {"applied" :used
   "adapted" :used
   "rejected" :misfit
   "obvious" :obvious})

(defn tally
  "Per-pattern counts over RECORDS, a seq of turn-record maps. Only records
   whose :pattern_use has :source \"line\" count. Returns {pattern-id
   {:used n :misfit n :text-fault n :obvious n :shown n
    :last-at \"<latest :at>\"}}."
  [records]
  (reduce
   (fn [acc {:keys [pattern_use]}]
     (if (and (map? pattern_use) (= "line" (:source pattern_use)))
       (let [{:keys [pattern outcome at rejection_kind]} pattern_use]
         (if-let [field (if (and (= "rejected" outcome) (= "text" rejection_kind))
                          :text-fault
                          (outcome->field outcome))]
           (let [entry (merge {:used 0 :misfit 0 :text-fault 0 :obvious 0 :shown 0}
                              (get acc pattern))
                 at (str at)
                 last-at (:last-at entry)]
             (assoc acc pattern
                    (assoc entry
                           field (inc (get entry field))
                           :shown (inc (:shown entry))
                           :last-at (if (or (nil? last-at)
                                            (pos? (compare at last-at)))
                                      at
                                      last-at))))
           acc))
       acc))
   {}
   records))

(defn- recent-record-files
  "turn-*.json files in DIR modified within the last DAYS days."
  [dir days]
  (let [cutoff (- (System/currentTimeMillis) (* (long days) 24 60 60 1000))
        d (io/file (str dir))]
    (if-not (.isDirectory d)
      []
      (filter (fn [^java.io.File f]
                (and (.isFile f)
                     (re-matches #"turn-[A-Za-z0-9_-]+\.json" (.getName f))
                     (<= cutoff (.lastModified f))))
              (.listFiles d)))))

(defn- parse-file
  "The record in FILE, or nil when it does not parse. Never throws."
  [^java.io.File f]
  (try (json/parse-string (slurp f :encoding "UTF-8") true)
       (catch Throwable _ nil)))

(defn tally-dir
  "The tally of the records in DIR modified in the last DAYS days. A file
   that fails to parse is skipped, not an error."
  [dir days]
  (tally (keep parse-file (recent-record-files dir days))))

(defn -main
  "Print one line per pattern: pattern  shown  used  misfit  text-fault  obvious  last-at,
   sorted by :shown descending then id. First arg overrides DAYS (default 7)."
  [& [days-str]]
  (let [days (if days-str (Long/parseLong days-str) 7)
        entries (tally-dir turn-store/default-directory days)]
    (doseq [[pattern {:keys [used misfit text-fault obvious shown last-at]}]
            (sort-by (fn [[pattern {:keys [shown]}]] [(- shown) pattern]) entries)]
      (println (str pattern "\t" shown "\t" (or used 0) "\t" (or misfit 0)
                    "\t" (or text-fault 0) "\t" (or obvious 0)
                    "\t" (or last-at ""))))))
