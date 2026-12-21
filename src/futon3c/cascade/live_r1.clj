(ns futon3c.cascade.live-r1
  "Cascade Live E2 (M-cascade-live-causal, \"Evidence bar\"): serve R1's belief
  over the benefit ladder's three axes for every benefit, computed in process
  from the Cascade Live record log. No log file is read by a script; no
  numbers are hand-entered.

  Inputs (all paths overridable for tests; never written here):
  - benefits  ~/storage/cascade-live/benefits-v1/seed.edn (:cards, ids B01...)
  - records   ~/storage/cascade-live/records/*.jsonl EXCEPT deduced.jsonl
              (R1's own output is never read back). One JSON object per line;
              fields as in scripts/cascade_records.py RECORD_FIELDS.
  - channel   ~/storage/cascade-live/A.edn: record-type -> {:axis :avail|
              :reach|:habit :value <axis value> :r <ratio> :calibration
              :placeholder|:joe :note \"...\"}. If the file is missing, every
              benefit's answer says so (typed :no-A-table); there is never a
              default table.

  The math is futon2.aif.r1-three-axes (the Lean R1ThreeAxes port): uniform
  prior over the 15 states, one Pearl axis-reading per readable record,
  update-belief; update_cons means record order does not matter.

  A record bears on benefit B when roles.about contains \"benefit:B\". A
  record with \"retracts\" removes the record with the retracted id (and is
  itself log maintenance, not a reading). A record whose type has no A row is
  listed under :unread with reason :no-A-row; modality \"argued\" without a
  reliability field is unread with reason :argued-without-reliability (the
  reading channel requires an explicit r). A record's own \"reliability\"
  overrides the A row's r. Polarity \"negative\", or a truthy \"absence\",
  reads :says-false; otherwise :says-true.

  Answers carry exact ratios; the HTTP layer emits each ratio as a string
  \"3/7\" plus a double, so nothing is rounded silently. :log-hash is a
  SHA-256 over the bytes of the record files read, so an answer names what it
  was computed from.

  Caching: one atom keyed on (name, size, mtime) of every records file, A.edn
  and seed.edn; any change recomputes on the next request. No background
  thread.

  What R1 answers for, and how items reach it (Joe, 2026-11-30; claude-14):
  by default (:links :store) the links come from the store
  (futon3c.cascade.store-links): R1 holds a belief about every capability that
  has a :cascade/of link to a population (the B cards and the R-K statements
  about the people who run the stack), and each witness attestation on such a
  capability is read as a record of type \"capability witnessed\" (its A row
  says how). :links :files keeps the 2026-11-29 reading of seed.edn and
  link-decisions.json, for comparison and for the tests that pin it; it is
  never a fallback when the store does not answer: an unread or incomplete
  store is a typed refusal."
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [futon2.aif.r1-three-axes :as r1t]
            [futon3c.cascade.store-links :as sl])
  (:import (java.security MessageDigest)))

(def home (System/getProperty "user.home"))

(defn cascade-live-root
  "Resolve the Cascade Live input root from an environment map."
  [env]
  (or (some-> (get env "FUTON_CASCADE_LIVE_ROOT") str/trim not-empty)
      (some-> (get env "FUTON_STORAGE_ROOT") str/trim not-empty (io/file "cascade-live") str)
      (str (io/file home "storage" "cascade-live"))))

(defn- paths-under [root]
  {:seed-path (str (io/file root "benefits-v1" "seed.edn"))
   :records-dir (str (io/file root "records"))
   :a-path (str (io/file root "A.edn"))
   :decisions-path (str (io/file root "link-decisions.json"))
   :reasons-path (str (io/file root "link-reasons.json"))})

(def ^:private process-default-paths
  (paths-under (cascade-live-root (System/getenv))))
(def default-seed-path (:seed-path process-default-paths))
(def default-records-dir (:records-dir process-default-paths))
(def default-a-path (:a-path process-default-paths))
(def default-decisions-path (:decisions-path process-default-paths))
(def default-reasons-path (:reasons-path process-default-paths))

(defn cascade-live-paths
  "Resolve all Cascade Live paths. Explicit path opts override the root."
  [{:keys [env] :as opts}]
  (let [base (if (contains? opts :env)
               (paths-under (cascade-live-root env))
               {:seed-path default-seed-path
                :records-dir default-records-dir
                :a-path default-a-path
                :decisions-path default-decisions-path
                :reasons-path default-reasons-path})]
    (merge base (select-keys opts (keys base)))))

(def deduced-file "deduced.jsonl")

;; ---------------------------------------------------------------- inputs

(defn read-benefit-ids
  "The benefit ids (B01, ...) from the seed's :cards, in card order."
  [seed-path]
  (let [seed (edn/read-string {:default (fn [_ v] v)} (slurp seed-path))]
    (mapv #(name (:id %)) (:cards seed))))

(defn- benefit-cards
  "The seed's benefit cards by their unqualified id."
  [seed-path]
  (let [seed (edn/read-string {:default (fn [_ v] v)} (slurp seed-path))]
    (into {} (map (juxt #(name (:id %)) identity)) (:cards seed))))

(defn- record-files
  "Every *.jsonl in the records dir except deduced.jsonl, sorted by name."
  [records-dir]
  (->> (or (.listFiles (io/file records-dir)) [])
       (filter #(and (.isFile ^java.io.File %)
                     (re-matches #".*\.jsonl" (.getName ^java.io.File %))
                     (not= deduced-file (.getName ^java.io.File %))))
       (sort-by #(.getName ^java.io.File %))
       vec))

(defn- parse-record-line
  "One JSONL line -> a record map (keyword keys), or nil for a blank line."
  [line]
  (when-not (empty? line)
    (json/parse-string line true)))

(defn read-records
  "All records from the records files (deduced.jsonl excluded). Returns
  {:records [...] :log-hash <sha-256 hex over the file bytes read>}."
  [records-dir]
  (let [files (record-files records-dir)
        digest (MessageDigest/getInstance "SHA-256")
        records (into []
                      (comp
                       (mapcat (fn [^java.io.File f]
                                 (let [bytes (.getBytes (slurp f) "UTF-8")]
                                   (.update digest bytes)
                                   (str/split-lines (slurp f)))))
                       (keep parse-record-line))
                      files)]
    {:records records
     :log-hash (format "%064x" (BigInteger. 1 (.digest digest)))}))

(defn load-A
  "The likelihood table A.edn, or nil when the file is missing. Never a
  default table."
  [a-path]
  (when (.isFile (io/file a-path))
    (edn/read-string (slurp a-path))))

;; ---------------------------------------------------------------- readings

(defn- retracted-ids
  "Ids removed by retraction records."
  [records]
  (into #{} (keep :retracts) records))

(defn live-records
  "Retractions applied: the retracted records and the retraction records
  themselves (log maintenance, not readings) are out."
  [records]
  (let [retracted (retracted-ids records)]
    (vec (remove #(or (contains? retracted (:id %)) (:retracts %)) records))))

(defn- about-benefit?
  "A record bears on benefit id when roles.about contains \"benefit:<id>\"
  or \"capability:<id>\" (the store's targets include R-K.. capabilities)."
  [record benefit-id]
  (let [about (get-in record [:roles :about])]
    (and (sequential? about)
         (boolean (some #(contains? #{(str "benefit:" benefit-id) (str "capability:" benefit-id)} (str %))
                        about)))))

(defn- exact-number
  "Coerce a JSON number (or EDN ratio) to an exact rational."
  [x]
  (cond
    (ratio? x) x
    (integer? x) x
    (number? x) (rationalize x)
    (string? x) (let [n (edn/read-string x)]
                  (when (number? n) (exact-number n)))
    :else nil))

(defn- record-reading
  "Classify one record against the A table:
  {:status :reading :row <A row> :r <ratio> :polarity :says-true|:says-false}
  or {:status :unread :reason :no-A-row|:argued-without-reliability}."
  [A record]
  ;; A row keyed by [type object] (e.g. ["item enters state" "state:completed"]) wins over
  ;; one keyed by type alone: a state transition bears on a different axis value per state.
  (let [row (or (get A [(:type record) (get-in record [:sentence :object])])
                (get A (:type record)))]
    (cond
      (nil? row)
      {:status :unread :reason :no-A-row}

      (and (= "argued" (:modality record)) (nil? (:reliability record)))
      {:status :unread :reason :argued-without-reliability}

      :else
      ;; the log writes reliability as {"origin" .. "value" ..} (cascade_records.py);
      ;; a bare number is accepted too
      (let [rel (:reliability record)
            r (exact-number (or (if (map? rel) (:value rel) rel) (:r row)))]
        (if (and (number? r) (<= 0 r 1))
          {:status :reading
           :row (cond-> row
                  (map? rel) (assoc :calibration (keyword (str "record-" (or (:origin rel) "unstated")))))
           :r r
           :polarity (if (or (= "negative" (:polarity record)) (:absence record))
                       :says-false :says-true)}
          {:status :unread :reason :invalid-reliability})))))

;; ---------------------------------------------------------------- answers

(defn- marginals
  "Exact marginals over every value of each axis."
  [belief]
  {:avail (into {} (map (fn [a] [a (r1t/avail-marginal belief a)]) r1t/avail-values))
   :reach (into {} (map (fn [r] [r (r1t/reach-marginal belief r)]) r1t/reach-values))
   :habit (into {} (map (fn [h] [h (r1t/habit-marginal belief h)]) [false true]))})

(defn answer-for
  "R1's answer for one benefit, from the given records and A table:
  {:benefit \"B17\" :marginals {...exact ratios...} :used [ids] :unread
  [{:id :reason}] :calibration #{...} :log-hash ...}. Deterministic: records
  are read in recorded-at order (the math is order-free by update_cons)."
  [benefit-id records A log-hash]
  (let [bearing (->> (live-records records)
                     (filter #(about-benefit? % benefit-id))
                     (sort-by #(str (:recorded-at %) (:id %))))
        classified (map (fn [rec] [rec (record-reading A rec)]) bearing)
        readings (into [] (comp (filter #(= :reading (:status (second %))))
                                (map first))
                       classified)
        ;; one update per record, with that record's channel
        belief (reduce (fn [b [_ {:keys [status] :as c}]]
                         (if (= :reading status)
                           (r1t/update-belief b
                                              (r1t/axis-reading (:axis (:row c))
                                                                (:value (:row c))
                                                                (:r c))
                                              [(:polarity c)])
                           b))
                       (r1t/uniform-belief)
                       classified)
        used (mapv :id readings)
        unread (into [] (comp (filter #(= :unread (:status (second %))))
                              (map (fn [[rec c]] {:id (:id rec) :reason (:reason c)})))
                     classified)
        calibrations (into #{}
                           (keep (fn [[_ c]] (when (= :reading (:status c))
                                               (:calibration (:row c)))))
                           classified)]
    {:benefit benefit-id
     :marginals (marginals belief)
     :used used
     :unread unread
     :calibration calibrations
     :log-hash log-hash}))

(def ^:private graph-check-ms
  "How often the store's census is asked whether the links changed. Selection
  asks item-r1 for every field item in one click; this keeps that to one
  census per 30 s, not one per item."
  30000)

(def ^:private graph-max-age-ms
  "A full re-read at least this often even when the census is unchanged:
  witness attestations do not move the census counts."
  600000)

(def ^:private !graph (atom {:checked 0 :read-at 0 :counts nil :graph nil}))

(defn store-graph
  "The store's cascade graph (store-links/read-graph), cached. opts :graph
  injects one (tests); opts :ask replaces the HTTP query function. The census
  is asked at most every graph-check-ms; a change in any link type's count, or
  an age above graph-max-age-ms, re-reads the whole graph. A non-ok read is
  cached for graph-check-ms too, so a store that is down is not asked once per
  item."
  [opts]
  (or (:graph opts)
      (let [ask (or (:ask opts) sl/http-ask)
            now (System/currentTimeMillis)
            st @!graph]
        (if (and (:graph st) (< (- now (:checked st)) graph-check-ms))
          (:graph st)
          (let [counts (try (sl/census-counts ask)
                            (catch clojure.lang.ExceptionInfo _ nil))]
            (if (and counts (= counts (:counts st)) (= :ok (:status (:graph st)))
                     (< (- now (:read-at st)) graph-max-age-ms))
              (do (swap! !graph assoc :checked now) (:graph st))
              (let [g (assoc (sl/read-graph ask counts) :read-id now)]
                (reset! !graph {:checked now :read-at now :counts counts :graph g})
                g)))))))

(defn reset-graph!
  "Forget the cached store graph (tests, or after a load)."
  []
  (reset! !graph {:checked 0 :read-at 0 :counts nil :graph nil}))

(def default-links
  "Where links come from when opts has no :links: :store (production). Tests that
  exercise the 2026-11-29 file reading through callers that pass no opts
  (the HTTP route, the Giraffe watcher hook) redefine this to :files, so no
  test reads the live store."
  :store)

(defn- store-links? [opts] (not= :files (get opts :links default-links)))

(defn witness-records
  "Each witness attestation on a target capability as a record R1 can read:
  type \"capability witnessed\", about capability:<id>, recorded at the
  attestation's event time, id = the attestation id."
  [graph]
  (vec (for [[cap ws] (sort-by key (:witnesses graph))
             w ws]
         {:id (:id w) :type "capability witnessed"
          :roles {:about [(str "capability:" cap)]}
          :recorded-at (:event-time w) :source "store"})))

(defn- sha256-hex [^String s]
  (let [d (MessageDigest/getInstance "SHA-256")]
    (format "%064x" (BigInteger. 1 (.digest d (.getBytes s "UTF-8"))))))

(defn answers
  "All benefits' answers. {:status :ok :log-hash ... :benefits {id answer}}
  or {:status :no-A-table :a-path ...} when A.edn is missing (typed, never a
  default table)."
  ([] (answers {}))
  ([opts]
   (let [{:keys [seed-path records-dir a-path]} (cascade-live-paths opts)
         A (load-A a-path)
         graph (when (store-links? opts) (store-graph opts))]
     (cond
       (nil? A)
       {:status :no-A-table :a-path a-path}

       (and (not graph) (not (.isFile (io/file seed-path))))
       {:status :no-seed :path seed-path}

       (and graph (not= :ok (:status graph)))
       {:status :links-unread :store (select-keys graph [:status :why :error])}

       :else
       (let [benefit-ids (if graph (vec (:targets graph)) (read-benefit-ids seed-path))
             {file-records :records file-hash :log-hash} (read-records records-dir)
             records (into file-records (when graph (witness-records graph)))
             ;; the answer names everything it was computed from: the record files'
             ;; bytes, and (from the store) the targets, census counts and witness ids
             log-hash (if graph
                        (sha256-hex (pr-str [file-hash (vec (:targets graph))
                                             (into (sorted-map) (:counts graph))
                                             (mapv :id (witness-records graph))]))
                        file-hash)]
         {:status :ok
          :targets-from (if graph :store :seed)
          :log-hash log-hash
          :benefits (into {}
                          (map (fn [id]
                                 [id (try (answer-for id records A log-hash)
                                          (catch clojure.lang.ExceptionInfo e
                                            (if (= :zero-evidence (:type (ex-data e)))
                                              ;; readings at r = 0 or 1 that contradict:
                                              ;; refuse this benefit, not the whole answer
                                              {:benefit id :status :refused
                                               :reason :zero-evidence :log-hash log-hash}
                                              (throw e))))]))
                          benefit-ids)})))))

;; ---------------------------------------------------------------- cache

(def ^:private !cache (atom {:key nil :value nil}))

(defn reset-cache!
  "Clear the recompute cache (tests)."
  []
  (reset! !cache {:key nil :value nil}))

(defn- file-stamp
  "(name, size, mtime) for one file; nil entries when the file is absent so a
  missing A.edn is part of the cache key too."
  [^java.io.File f]
  (when (.isFile f)
    [(.getName f) (.length f) (.lastModified f)]))

(defn- cache-key
  [seed-path records-dir a-path]
  {:seed (file-stamp (io/file seed-path))
   :a (file-stamp (io/file a-path))
   :records (mapv file-stamp
                  (sort-by #(.getName ^java.io.File %)
                           (or (.listFiles (io/file records-dir)) [])))})

(defn cached-answers
  "answers, recomputed only when any records file, A.edn, or seed.edn changed
  (name, size, mtime). No background thread: the check happens on request."
  ([] (cached-answers {}))
  ([opts]
   (let [{:keys [seed-path records-dir a-path]} (cascade-live-paths opts)
         key (assoc (cache-key seed-path records-dir a-path)
                    :links (if (store-links? opts)
                             (let [g (store-graph opts)] [(:status g) (:read-id g) (when (:graph opts) (hash g))])
                             :files))]
     (if (= key (:key @!cache))
       (:value @!cache)
       (let [value (answers opts)]
         (reset! !cache {:key key :value value})
         value)))))

;; ---------------------------------------------------------------- JSON

(defn ratio-json
  "An exact ratio as {:ratio \"3/7\" :value 0.428...}: the string carries the
  exact value, the double is a convenience, so nothing is rounded silently."
  [x]
  {:ratio (str x) :value (double x)})

(defn- marginal-json [m]
  (into {} (map (fn [[k v]] [(if (keyword? k) (name k) (str k)) (ratio-json v)])) m))

(defn answer-json
  "One answer with marginals in the ratio-plus-double JSON form."
  [answer]
  (-> answer
      (update-in [:marginals :avail] marginal-json)
      (update-in [:marginals :reach] marginal-json)
      (update :calibration #(vec (sort (map name %))))
      (update-in [:marginals :habit] marginal-json)))

(defn answers-json
  "The full answers map in JSON form (no-A-table passes through typed)."
  [result]
  (if (= :ok (:status result))
    (-> result
        (dissoc :benefits)
        (assoc :benefits (into {}
                               (map (fn [[id a]] [id (answer-json a)]))
                               (:benefits result))))
    result))

;; ---------------------------------------------------------------- one record (E3 traversal)

(defn record-view
  "One record by id, for traversal from a benefit's :used / :unread list to the
  record and on to every benefit it bears on (E3). {:status :ok :record {...}
  :retracted? bool :bears-on [{:benefit \"B17\" :reading {:axis :value :r :polarity
  :calibration} | :unread <reason>}]}, or {:status :unknown-record :id id}.
  Read from the same records dir and A table as answers; deduced.jsonl is not a
  records file, so R1's own output is never returned here."
  ([id] (record-view id {}))
  ([id {:keys [records-dir a-path]
        :or {records-dir default-records-dir a-path default-a-path}}]
   (let [{:keys [records]} (read-records records-dir)
         rec (some #(when (= id (:id %)) %) records)]
     (if-not rec
       {:status :unknown-record :id id}
       (let [A (or (load-A a-path) {})
             c (record-reading A rec)
             benefits (->> (get-in rec [:roles :about])
                           (keep #(second (re-matches #"benefit:(.+)" (str %)))))]
         {:status :ok
          :record rec
          :retracted? (contains? (retracted-ids records) id)
          :bears-on (vec (for [b benefits]
                           (cond-> {:benefit b}
                             (= :reading (:status c))
                             (assoc :reading {:axis (:axis (:row c)) :value (:value (:row c))
                                              :r (ratio-json (:r c)) :polarity (:polarity c)
                                              :calibration (:calibration (:row c))})
                             (= :unread (:status c))
                             (assoc :unread (:reason c)))))})))))

;; ---------------------------------------------------------------- one item (E4: selection reads R1)

(defn- read-json-if [path]
  (when (.isFile (io/file path)) (json/parse-string (slurp path))))

(declare item-paths* file-item-paths)

(def ^:private !paths-cache (atom {:key nil :value nil}))

(defn item-paths
  "Every item's path to the capabilities R1 answers for.
  Default (:links :store): store-links/item-paths over the cached store graph
  (store-graph); a store that is unread or read incomplete throws ex-info
  {:type :links-unread}, so no caller mistakes a missing read for 'no links'.
  :links :files: item-paths* over seed.edn and the link files (2026-11-29),
  cached on their (name, size, mtime)."
  [opts]
  (if (store-links? opts)
    (let [g (store-graph opts)]
      (if (= :ok (:status g))
        (let [k [:store (:read-id g) (when (:graph opts) (hash g))]]
          (if (= k (:key @!paths-cache))
            (:value @!paths-cache)
            (let [v (sl/item-paths g)]
              (reset! !paths-cache {:key k :value v})
              v)))
        (throw (ex-info "cascade links not read from the store"
                        {:type :links-unread :store (select-keys g [:status :why :error])}))))
    (file-item-paths opts)))

(defn- file-item-paths
  [opts]
  (let [{:keys [seed-path decisions-path reasons-path]} (cascade-live-paths opts)
        stamp (fn [p] (let [f (io/file p)] (when (.isFile f) [(.getPath f) (.length f) (.lastModified f)])))
        k [(stamp seed-path) (stamp decisions-path) (stamp reasons-path)]]
    (if (= k (:key @!paths-cache))
      (:value @!paths-cache)
      (let [v (item-paths* opts)]
        (reset! !paths-cache {:key k :value v})
        v))))

(defn item-paths*
  "Every item's path to the benefits, from three sources (Joe 2026-11-27: \"clear assurances
  that work is linked to identified benefits\"):
    the seed cards' :sources                      -> {:via :seed :target \"benefit:Bxx\"}
    link-decisions.json, a benefit:Bxx link        -> {:via :link :target \"benefit:Bxx\"}
    link-decisions.json, a capability:Kn link      -> every benefit whose card lists Kn in
                                                      :foundations, {:via :capability :target \"capability:Kn\"}
    the seed gaps' :items, or a gap:Gn link        -> every benefit whose card lists Gn in
                                                      :missing, {:via :gap :target \"gap:Gn\"}
                                                      (claude-14 2026-11-29: these were dropped silently)
  and for items with none, why: link-reasons.json's typed reason, or the benefit-ambiguous /
  shadow row. {lower-case item -> {:benefits [..] :via [..]} | {:reason r} | {:ambiguous t}}."
  [opts]
  (let [{:keys [seed-path decisions-path reasons-path]} (cascade-live-paths opts)
        seed (edn/read-string {:default (fn [_ v] v)} (slurp seed-path))
        resting (fn [k] (vec (sort (keep #(when (some #{k} (map name (:foundations %))) (name (:id %)))
                                         (:cards seed)))))
        blocked (fn [g] (vec (sort (keep #(when (some #{g} (map name (:missing %))) (name (:id %)))
                                         (:cards seed)))))
        add (fn [m item b via]
              (-> m
                  (update-in [(str/lower-case (name item)) :benefits] (fnil #(vec (sort (distinct (conj % b)))) []))
                  (update-in [(str/lower-case (name item)) :via] (fnil #(vec (distinct (conj % via))) []))))
        add-gap (fn [m item t g]
                  (let [bs (blocked g)]
                    (if (seq bs)
                      (reduce #(add %1 item %2 {:via :gap :target t}) m bs)
                      (update m (str/lower-case (name item))
                              #(if (:benefits %) % (assoc % :gap-without-benefit t))))))
        m (reduce (fn [m card]
                    (reduce #(add %1 %2 (name (:id card)) {:via :seed :target (str "benefit:" (name (:id card)))})
                            m (:sources card)))
                  {} (:cards seed))
        m (reduce (fn [m gap]
                    (reduce #(add-gap %1 %2 (str "gap:" (name (:id gap))) (name (:id gap))) m (:items gap)))
                  m (:gaps seed))
        decisions (read-json-if decisions-path)
        m (reduce (fn [m [item row]]
                    (let [t (get row "target") [kind id] (str/split t #":" 2)]
                      (case kind
                        "benefit" (add m item id {:via :link :target t})
                        "capability" (let [bs (resting id)]
                                       (if (seq bs)
                                         (reduce #(add %1 item %2 {:via :capability :target t}) m bs)
                                         ;; a capability no card rests on: say so, never drop it
                                         (update m (str/lower-case item)
                                                 #(if (:benefits %) % (assoc % :capability-without-benefit t)))))
                        "gap" (add-gap m item t id)
                        m)))
                  m (get decisions "links"))
        m (reduce (fn [m [item row]]
                    (let [k (str/lower-case item)]
                      (if (get-in m [k :benefits]) m (assoc m k {:ambiguous (get row "target")}))))
                  m (get decisions "benefit-ambiguous-or-shadow"))
        reasons (read-json-if reasons-path)]
    (reduce (fn [m [item row]]
              (let [k (str/lower-case item)]
                (if (get-in m [k :benefits]) m (assoc m k {:reason (get row "reason")}))))
            m (get reasons "reasons"))))

(defn item-r1
  "What selection reads for one task (mathlib4 DarkTower/WarMachine/SelectionR1.lean):
  the benefits the item serves (item-paths: seed, accepted benefit links, and capability
  links through the cards' :foundations), and, per benefit, :by-benefit, the
  figure selection is to read (Lean SelectionR1.belowMass: one benefit's own
  1 - P_b(avail = capability), an exact ratio). :below is the older combined
  figure 1 - prod_b P_b(avail = capability) over the item's benefits (benefits
  independent under R1, which holds one belief per benefit): kept until its
  reader is changed; not to be used by new code. Exact ratios.
  {:status :linked :item :benefits [..] :via [..] :by-benefit [..] :below q
   :log-hash h :calibration #{..}}
  {:status :unlinked :item :why {:reason r} | {:ambiguous t} | {:no-row true}}
      -- the item serves no named benefit, and says why (or that no reader has looked)
  {:status :refused :item :reason ..}  -- a linked benefit has no answer (e.g. :no-A-table,
                                          :zero-evidence); never a default."
  ([item-id] (item-r1 item-id {}))
  ([item-id opts]
   (let [{:keys [seed-path]} (cascade-live-paths opts)
         seed-missing? (not (.isFile (io/file seed-path)))
         paths (when-not seed-missing?
                 (try (item-paths opts)
                    (catch clojure.lang.ExceptionInfo e
                      (if (= :links-unread (:type (ex-data e))) e (throw e)))))
         path (when (map? paths) (get paths (str/lower-case (str item-id))))
         benefits (:benefits path)
         result (when (map? paths) (cached-answers opts))]
     (cond
       seed-missing? {:status :refused :item item-id :reason :no-seed :path seed-path}
       (not (map? paths)) {:status :refused :item item-id :reason :links-unread
                           :store (:store (ex-data paths))}
       (empty? benefits) {:status :unlinked :item item-id
                          :why (cond (:capability-without-population path)
                                     {:capability-without-population (:capability-without-population path)}
                                     (:capability-without-benefit path)
                                     {:capability-without-benefit (:capability-without-benefit path)}
                                     (:gap-without-benefit path)
                                     {:gap-without-benefit (:gap-without-benefit path)}
                                     (:reason path) {:reason (:reason path)}
                                     (:ambiguous path) {:ambiguous (:ambiguous path)}
                                     :else {:no-row true})}
       (not= :ok (:status result)) {:status :refused :item item-id :reason (:status result)}
       :else
       (let [answers (map #(get-in result [:benefits %]) benefits)
             bad (first (filter #(or (nil? %) (= :refused (:status %))) answers))]
         (if bad
           {:status :refused :item item-id :reason (or (:reason bad) :no-answer)
            :benefits benefits}
           (let [cards (benefit-cards seed-path)]
             {:status :linked :item item-id :benefits benefits :via (:via path)
              :benefit-notes
              (mapv (fn [benefit answer]
                      (if-let [card (get cards benefit)]
                        {:benefit benefit
                         :avail (get-in answer [:marginals :avail])
                         :reach (get-in answer [:marginals :reach])
                         :missing (mapv name (:missing card))}
                        {:benefit benefit
                         :avail (get-in answer [:marginals :avail])
                         :reach (get-in answer [:marginals :reach])
                         :card :absent}))
                    benefits answers)
              :by-benefit
              (mapv (fn [benefit answer]
                      {:benefit benefit
                       :below (- 1 (get-in answer [:marginals :avail :capability]))})
                    benefits answers)
              :below (- 1 (reduce * 1 (map #(get-in % [:marginals :avail :capability]) answers)))
              :log-hash (:log-hash result)
              :calibration (into #{} (mapcat :calibration) answers)})))))))
