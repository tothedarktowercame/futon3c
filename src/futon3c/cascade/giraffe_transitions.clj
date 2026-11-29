(ns futon3c.cascade.giraffe-transitions
  "Cascade Live E1, first source (M-cascade-live-causal, Evidence bar; claude-5 2026-11-25):
  when a newer Giraffe field run appears, compare the state-group of every item linked to a
  benefit across each consecutive pair of field runs since the last one compared, and append
  one verified record per change to the Cascade Live record log, through its one writer
  (scripts/cascade_records.py append, run as a helper process).

  Called from the multi watcher's cycle (futon3c.watcher.multi/run-cycle!) via on-cycle!,
  which only lists the Giraffe root's top-level directories and, when the newest run name
  has changed, hands the comparison to one daemon thread, so the watcher never waits on it.

  The record (type \"item enters state\", declared in the log's types.json, channel source):
    sentence  item:<id> enters state:<new state-group>   (state:not-in-run when it vanished)
    roles     about: the benefits the item reaches (futon3c.cascade.live-r1/item-paths: seed
              :sources, accepted benefit, capability and gap links; claude-14 2026-11-29: until
              then only the seed's 10 items were watched, so no real move could be seen);
              the link itself is not folded in. Tests pass :seed to use the seed alone.
    at        the new run's time (from its id)
    evidence  pin giraffe:<new run id>, object-ref of the item's row, the previous run id and
              the previous state-group
  Unchanged items emit nothing. A comparison repeated for the same pair produces the same
  content, so the log answers exists (content-hash ids). Items linked to no benefit emit
  nothing. A run that cannot be read refuses with a typed reason; it is never reported as
  'no changes'."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [cheshire.core :as json]
            [futon3c.giraffe.run-data :as run-data])
  (:import (java.util.concurrent Executors ExecutorService TimeUnit)))

(def home (System/getProperty "user.home"))
(def default-root (str home "/storage/giraffe"))
(def default-seed (str home "/storage/cascade-live/benefits-v1/seed.edn"))
(def records-script (str home "/code/futon3c/scripts/cascade_records.py"))
(def writer "giraffe-watcher")
(def record-type "item enters state")
(def append-timeout-s 90)   ; append + the live log's R1 recompute (bb, 60 s cap)

;; ---------------------------------------------------------------- runs

(defn- field-run?
  "Same filter as futon3c.giraffe.run/field-run? (private there): a manifest whose
  :sources carries :tickets-index is a tickets-only run, not the missions field."
  [manifest]
  (not (contains? (:sources manifest) :tickets-index)))

(defn- run-dirs-desc [root]
  (->> (or (.listFiles (io/file root)) [])
       (filter #(and (.isDirectory ^java.io.File %)
                     (re-matches #"\d{8}T.*" (.getName ^java.io.File %))
                     (.isFile (io/file % "manifest.edn"))))
       (sort-by #(.getName ^java.io.File %) #(compare %2 %1))))

(defn newest-run-name
  "Name of the newest run directory with a manifest (cheap: one directory listing)."
  [root]
  (some-> (first (run-dirs-desc root)) .getName))

(defn field-runs-desc
  "The newest N field runs, newest first, as java.io.File dirs. A manifest that cannot be
  read is skipped here (it is not a field run we can name); reading the items refuses."
  [root n]
  (->> (run-dirs-desc root)
       (filter #(try (field-run? (edn/read-string (slurp (io/file % "manifest.edn"))))
                     (catch Exception _ false)))
       (take n)
       vec))

(defn run-time
  "20261125T180533.492Z-412638b5 -> 2026-11-25T18:05:33.492Z"
  [run-id]
  (when-let [[_ y mo d h mi s] (re-matches #"(\d{4})(\d\d)(\d\d)T(\d\d)(\d\d)(\d\d(?:\.\d+)?)Z.*"
                                           (str run-id))]
    (str y "-" mo "-" d "T" h ":" mi ":" s "Z")))

(defn read-items
  "{:status :ok :run-id :items {lower-case-id {:id :state-group :sha}}} or
  {:status :refused :reason <keyword> :run-id :detail}. Never an empty :ok for a run
  that could not be read."
  [run-dir]
  (let [run-id (.getName (io/file run-dir))
        refuse (fn [reason detail] {:status :refused :reason reason :run-id run-id :detail detail})]
    (try
      (if-not (.isFile (io/file run-dir "input.edn"))
        (refuse :input-missing (str run-dir "/input.edn"))
        (let [rows (run-data/read-input-rows run-dir :items)]
          (if (empty? rows)
            (refuse :no-items "the run's input has no :items")
            (let [bad (remove #(and (map? (:value %)) (:id (:value %))) rows)]
              (if (seq bad)
                (refuse :malformed-item (str (count bad) " item rows without :id"))
                {:status :ok :run-id run-id
                 :items (into {} (map (fn [{:keys [sha value]}]
                                        [(str/lower-case (name (:id value)))
                                         {:id (name (:id value))
                                          :state-group (some-> (:state-group value) name)
                                          :sha sha}]))
                              rows)})))))
      (catch clojure.lang.ExceptionInfo e
        (refuse (if (:sha (ex-data e)) :object-missing :unreadable) (.getMessage e)))
      (catch Exception e
        (refuse :unreadable (str (.getName (class e)) ": " (.getMessage e)))))))

;; ---------------------------------------------------------------- links

(defn read-links
  "{lower-case item id -> sorted [benefit:Bxx ...]} from the cards' :sources."
  ([] (read-links default-seed))
  ([seed-file]
   (let [seed (edn/read-string {:default (fn [_ v] v)} (slurp seed-file))]
     (reduce (fn [m card]
               (reduce (fn [m item]
                         (update m (str/lower-case (name item))
                                 (fnil #(vec (sort (distinct (conj % (str "benefit:" (:id card))))))
                                       [])))
                       m (:sources card)))
             {} (:cards seed)))))

(defn item-links
  "{lower-case item id -> sorted [benefit:Bxx ...]} for every item R1 links to a benefit
  (futon3c.cascade.live-r1/item-paths, which caches on its files' stamps)."
  ([] (item-links {}))
  ([opts]
   (into {} (for [[k p] ((requiring-resolve 'futon3c.cascade.live-r1/item-paths) opts)
                  :when (seq (:benefits p))]
              [k (mapv #(str "benefit:" %) (:benefits p))]))))

(defn- links-for [seed r1-paths] (if seed (read-links seed) (item-links (or r1-paths {}))))

;; ---------------------------------------------------------------- the comparison

(defn transitions
  "Records for every linked item whose state-group differs between prev and new (both
  read-items :ok results). Pure."
  [prev new links]
  (vec
   (for [[k benefits] (sort-by key links)
         :let [p (get-in prev [:items k]) n (get-in new [:items k])
               from (:state-group p) to (:state-group n)]
         :when (and (or p n) (not= from to))]
     {"type" record-type
      "sentence" {"subject" (str "item:" (:id (or n p)))
                  "verb" "enters"
                  "object" (str "state:" (or to (if n "none" "not-in-run")))}
      "at" (run-time (:run-id new))
      "modality" "verified"
      "roles" {"about" benefits}
      "evidence" (cond-> {"pin" (str "giraffe:" (:run-id new))
                          "from-run" (:run-id prev)
                          "from-state" (or from (if p "none" "not-in-run"))}
                   (:sha n) (assoc "object-ref" (:sha n)))})))

(defn- move-record [id benefits to from new-run-id prev-run-id sha extra]
  {"type" record-type
   "sentence" {"subject" (str "item:" id) "verb" "enters" "object" (str "state:" to)}
   "at" (run-time new-run-id)
   "modality" "verified"
   "roles" {"about" benefits}
   "evidence" (cond-> (merge {"pin" (str "giraffe:" new-run-id) "from-run" prev-run-id "from-state" from} extra)
                sha (assoc "object-ref" sha))})

(defn chain-transitions
  "Records over a chain of read-items :ok results (oldest first), with one-run absences
  treated as what they measured to be (claude-14 2026-11-29: over 106 run pairs since
  2026-11-20 most 'changes' were a document missing from one run and back in the next, a
  read of a file mid-edit, not a move):
    an absence bracketed by presence is a flicker: compared across as if the item kept its
      state (counted in :flickers; a different state on return is one normal record);
    an absence confirmed by the next run is the vanish record, pinned to the FIRST absent
      run, evidence confirmed-by <next run>;
    an absence at the tip is HELD (:held), and HELD, passed back in, carries it into the next
      chain, whose first run is the run it was first missing from;
    an item absent from the first run that appears later is recorded (from not-in-run).
  Pure. {:recs [..] :held {item-key {..}} :flickers n}"
  [reads links held]
  (let [first-read (first reads)]
    (reduce
     (fn [acc [k benefits]]
       (let [p0 (get-in first-read [:items k])
             start {:cur (if p0 (or (:state-group p0) "none") (if (get held k) (get-in held [k :from-state]) "not-in-run"))
                    :id (or (:id p0) (get-in held [k :id]))
                    :prev-run (:run-id first-read)
                    :pending (get held k)}
             end (reduce
                  (fn [{:keys [cur pending prev-run] :as st} r]
                    (let [n (get-in r [:items k]) rid (:run-id r)
                          st (assoc st :prev-run rid :id (or (:id n) (:id st)))]
                      (cond
                        (and n pending)
                        (let [to (or (:state-group n) "none")]
                          (if (= to (:from-state pending))
                            (-> st (assoc :pending nil :cur to) (update :flickers (fnil inc 0)))
                            (-> st (assoc :pending nil :cur to)
                                (update :recs (fnil conj [])
                                        (move-record (:id n) benefits to (:from-state pending) rid prev-run (:sha n) {})))))
                        n
                        (let [to (or (:state-group n) "none")]
                          (if (= to cur) (assoc st :cur to)
                              (-> st (assoc :cur to)
                                  (update :recs (fnil conj [])
                                          (move-record (:id n) benefits to cur rid prev-run (:sha n) {})))))
                        pending
                        (-> st (assoc :pending nil :cur "not-in-run")
                            (update :recs (fnil conj [])
                                    (move-record (:id pending) benefits "not-in-run" (:from-state pending)
                                                 (:first-absent-run pending) (:from-run pending) nil
                                                 {"confirmed-by" rid})))
                        (not= cur "not-in-run")
                        (assoc st :pending {:first-absent-run rid :from-run prev-run :from-state cur :id (:id st)})
                        :else st)))
                  start (rest reads))]
         (cond-> (-> acc (update :recs into (:recs end)) (update :flickers + (or (:flickers end) 0)))
           (:pending end) (assoc-in [:held k] (:pending end)))))
     {:recs [] :held {} :flickers 0}
     (sort-by key links))))

;; ---------------------------------------------------------------- the writer

(defn append-via-script!
  "Hand one record to the log's one writer. Returns the script's reply as a map, or
  {\"status\" \"failed\" ...}."
  ([record] (append-via-script! record nil))
  ([record dir]
   (let [args (cond-> ["timeout" (str append-timeout-s) "python3" records-script
                       "append" "--writer" writer]
                dir (into ["--dir" dir]))
         pb (doto (ProcessBuilder. ^java.util.List args) (.redirectErrorStream false))
         p (.start pb)]
     (with-open [w (io/writer (.getOutputStream p))]
       (.write w ^String (json/generate-string record)))
     (let [out (slurp (.getInputStream p))
           err (slurp (.getErrorStream p))
           exit (.waitFor p)
           last-line (last (remove str/blank? (str/split-lines out)))]
       (or (try (some-> last-line json/parse-string (assoc "exit" exit))
                (catch Exception _ nil))
           {"status" "failed" "exit" exit "stderr" (subs err 0 (min 400 (count err)))})))))

;; ---------------------------------------------------------------- one comparison

(defn compare-newest!
  "Compare every consecutive pair of field runs from :since (the last field run this
  watcher compared) up to the newest, and append the transitions. Walking each pair means
  a move between two runs that both landed between watcher cycles is still recorded, and a
  move that goes and comes back is two records, not none.

  With no :since, or a :since that is no longer among the field runs, compares only the
  newest with the one before it (:since-found false says so).

  An unreadable run in the middle is bridged: the readable runs either side are compared,
  and the run is listed under :unreadable with its typed reason. An unreadable newest run
  refuses the whole comparison (nothing appended), so it is never reported as no changes.
  Returns a summary map; :status :refused names which run and why."
  [{:keys [root seed r1-paths append! since held] :or {root default-root append! append-via-script!}}]
  (let [runs (vec (reverse (field-runs-desc root Integer/MAX_VALUE)))   ; oldest first
        idx (when since (first (keep-indexed #(when (= since (.getName ^java.io.File %2)) %1) runs)))
        chain (if idx (subvec runs idx) (subvec runs (max 0 (- (count runs) 2))))]
    (cond
      (and idx (= 1 (count chain)))
      {:status :ok :from-run since :to-run since :since-found true :pairs 0
       :linked (count (links-for seed r1-paths)) :changes 0 :appended 0 :unreadable [] :replies []
       :held (or held {}) :flickers 0}

      (< (count chain) 2)
      {:status :refused :reason :fewer-than-two-field-runs :root root}

      :else
      (let [newest (read-items (peek chain))]
        (if (not= :ok (:status newest))
          newest
          (let [reads (conj (mapv read-items (pop chain)) newest)
                ok (filterv #(= :ok (:status %)) reads)
                bad (mapv #(dissoc % :status) (remove #(= :ok (:status %)) reads))]
            (if (< (count ok) 2)
              (assoc (first bad) :status :refused)
              (let [links (links-for seed r1-paths)
                    ;; held absences belong to the chain that starts at `since`; without it
                    ;; (newest vs previous after a restart) they cannot be placed, so dropped
                    ch (chain-transitions ok links (if idx (or held {}) {}))
                    recs (:recs ch)
                    replies (mapv append! recs)]
                {:status :ok :from-run (:run-id (first ok)) :to-run (:run-id newest)
                 :since-found (boolean idx) :pairs (dec (count ok)) :unreadable bad
                 :linked (count links) :changes (count recs)
                 :held (:held ch) :flickers (:flickers ch)
                 :appended (count (filter #(= "appended" (get % "status")) replies))
                 :replies replies}))))))))

;; ---------------------------------------------------------------- the watcher hook

(defonce ^:private !state (atom {:last-run nil :last-field-run nil :last-result nil :in-flight false}))
(defonce ^:private ^ExecutorService executor
  (Executors/newSingleThreadExecutor
   (reify java.util.concurrent.ThreadFactory
     (newThread [_ r] (doto (Thread. r "cascade-giraffe-transitions") (.setDaemon true))))))

(defn status [] @!state)

(defn on-cycle!
  "Called once per multi-watcher cycle. Cheap when nothing changed (one directory listing).
  When the newest run name differs from :last-run, runs compare-newest! on the daemon
  thread (one at a time) from :last-field-run, the newest field run already compared.

  :last-run is set whatever the outcome, so a refused run is not retried on later cycles;
  it is deliberate: a refusal is logged once to stderr and kept in :last-result, and the
  next newer run retries from :last-field-run, which a refusal does not advance, so the
  next comparison bridges over the unreadable run. :last-field-run is not persisted: after
  a JVM restart the first comparison is newest-vs-previous only.

  Each new run also runs futon3c.cascade.link-coverage/coverage; its result is kept under
  :coverage, and open items with no link row (:unrowed) are printed to stderr."
  ([] (on-cycle! {}))
  ([opts]
   (try
     (let [root (:root opts default-root)
           newest (newest-run-name root)
           {:keys [last-run last-field-run in-flight]} @!state]
       (when (and newest (not= newest last-run) (not in-flight))
         (swap! !state assoc :in-flight true)
         (.submit executor
                  ^Runnable
                  (fn []
                    (let [res (try (compare-newest! (assoc opts :since last-field-run
                                                           :held (:held @!state)))
                                   (catch Throwable t
                                     {:status :refused :reason :exception :detail (str t)}))]
                      (swap! !state #(cond-> (assoc % :last-run newest :in-flight false
                                                    :last-result (assoc (dissoc res :replies)
                                                                        :records (mapv (fn [r] (select-keys r ["status" "id" "why"]))
                                                                                       (:replies res)))
                                                    :at (str (java.time.Instant/now)))
                                       (= :ok (:status res)) (assoc :last-field-run (:to-run res)
                                                                    :held (:held res))))
                      (let [cov (try ((requiring-resolve 'futon3c.cascade.link-coverage/coverage)
                                      (select-keys opts [:root]))
                                     (catch Throwable t {:status :refused :reason :exception :detail (str t)}))]
                        (swap! !state assoc :coverage cov)
                        (when (or (seq (:unrowed cov)) (not= :ok (:status cov)))
                          (binding [*out* *err*]
                            (println "[cascade-giraffe-transitions] open items with no link row:" (pr-str cov)))))
                      (when (= :refused (:status res))
                        (binding [*out* *err*]
                          (println "[cascade-giraffe-transitions] refused:" (pr-str (dissoc res :replies))))))))))
     (catch Throwable t
       (swap! !state assoc :in-flight false)
       (binding [*out* *err*] (println "[cascade-giraffe-transitions] on-cycle! failed:" (str t)))))))

(defn shutdown! [] (.shutdown executor) (.awaitTermination executor 5 TimeUnit/SECONDS))
