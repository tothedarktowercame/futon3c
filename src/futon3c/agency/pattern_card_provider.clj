(ns futon3c.agency.pattern-card-provider
  "Cached prompt-line provider for the most recent exact-session retrieval."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [futon3c.agency.pattern-card-acts :as card-acts]
            [futon3c.agency.pattern-card-record :as card-record]
            [futon3c.agency.prompt-line :as prompt-line]
            [futon3c.agency.rule-record :as hx-store]
            [futon3c.evidence.store :as estore]
            [futon3c.mission-control.service :as mcs]
            [futon3c.xiang.lu-memory :as lum]
            [futon3c.xiang.turn-store :as turn-store])
  (:import [java.net URLEncoder]
           [java.security MessageDigest]
           [java.time Duration Instant]))

(def stale-after (Duration/ofMinutes 30))
(def card-stale-after
  "A card is shown for this long after its last refresh. It is not the
   withdrawal latency: every render rechecks the seat at most once per
   `recheck-interval-ms`, so a withdrawal is seen within about a minute of the
   next render.  At 2 minutes, the render at the end of any turn longer than
   that (refresh at turn start, render at turn end) hid an active card."
  (Duration/ofMinutes 30))
(defonce ^:private !retrievals (atom {}))
(defonce ^:private !refreshing (atom #{}))
(defonce ^:private !checked-at (atom {}))
(defonce ^:private !cards (atom {}))
(defonce ^:private !card-refreshing (atom #{}))

(def recheck-interval-ms
  "At most one background LIST read per seat per interval. Until the dev
   namespace's observe-entry! hook is loaded, this recheck is what brings a newer
   retrieval into the cache; it also stops a seat with no retrievals, or a stale
   one, from querying futon1b on every render."
  60000)

(defn- fresh-within? [render-at observed-at duration]
  (try
    (let [age (Duration/between (Instant/parse observed-at) (Instant/parse render-at))]
      (and (not (.isNegative age)) (neg? (.compareTo age duration))))
    (catch Throwable _ false)))

(defn- cache-card-entry! [agent session entry]
  (let [key [(str agent) (str session)]]
    (swap! !cards
           (fn [cache]
             (let [prior (get cache key)]
               (if (and prior
                        (pos? (compare (:observed-at prior) (:observed-at entry))))
                 cache
                 (assoc cache key entry)))))))

(defn publish-card-result!
  "Publish a card-as-of result already verified outside the render path.
   The CLI runs in another JVM, so calling this there cannot update the live
   cache; this seam is for a later in-JVM write route and tests."
  [agent session result observed-at]
  (when (and (not (str/blank? (str agent)))
             (not (str/blank? (str session)))
             (map? result))
    (cache-card-entry! agent session
                       {:result result :observed-at (str observed-at)})))

(defn cached-card [agent session]
  (get @!cards [(str agent) (str session)]))

(defn active-pattern-card
  "Return the cached active-card segment. Performs no I/O."
  [{:keys [agent-id session-id render-at]}]
  (when-let [{:keys [result observed-at]}
             (get @!cards [(str agent-id) (str session-id)])]
    (when-let [card (when (fresh-within? (str render-at) observed-at card-stale-after)
                     (:active result))]
      (let [pattern-id (str (:pattern-id card))
            act-id (str (:id card))]
        (when (and (not (str/blank? pattern-id)) (not (str/blank? act-id)))
          {:segment/id :pattern
           :segment/value (str "~" pattern-id)
           :segment/provider "futon3c.agency.pattern-card-provider/provider"
           :segment/observed-at observed-at
           :segment/basis {:evidence-ref act-id
                           :scope {:agent-id (str agent-id)
                                   :session-id (str session-id)
                                   :basis-status :pattern-card}}
           :segment/header (str "card " pattern-id " (" act-id ")")})))))

(defn provisional-pattern-card
  "Return a cache-only marker for one provisionally withdrawn candidate card.
   Multiple effects are deliberately not collapsed into one asserted marker."
  [{:keys [agent-id session-id render-at]}]
  (when-let [{:keys [result observed-at]}
             (get @!cards [(str agent-id) (str session-id)])]
    (when (fresh-within? (str render-at) observed-at card-stale-after)
      (let [candidate (:candidate result)
            effects (filterv #(= (:id candidate) (:target %))
                             (:provisional result))]
        (when (and candidate (= 1 (count effects)))
          (let [effect (first effects)
                pattern-id (str (:pattern-id candidate))
                effect-id (str (:id effect))]
            (when (and (not (str/blank? pattern-id))
                       (not (str/blank? effect-id)))
              ;; prompt-line refuses a :pattern segment with a marker, so the
              ;; "?" goes in the value: the prompt reads $~<pattern>?>
              {:segment/id :pattern
               :segment/value (str "~" pattern-id "?")
               :segment/provider "futon3c.agency.pattern-card-provider/provider"
               :segment/observed-at observed-at
               :segment/basis {:evidence-ref effect-id
                               :scope {:agent-id (str agent-id)
                                       :session-id (str session-id)
                                       :basis-status :provisional-withdrawal}}
               :segment/header (str "withdrawn? " pattern-id " (" effect-id ")")})))))))

(defn- field [m k]
  (or (get m k) (get m (name k))))

(defn- body-map [entry]
  (let [body (:evidence/body entry)]
    (cond
      (map? body) body
      (string? body) (try
                       (let [parsed (edn/read-string body)]
                         (when (map? parsed) parsed))
                       (catch Throwable _ nil))
      :else nil)))

(defn- context-retrieval?
  [entry]
  (let [body (body-map entry)]
    (= "context-retrieval" (field body :event))))

(defn observe-entry!
  "Feed one persisted evidence entry into the exact-session cache."
  [entry]
  (when (context-retrieval? entry)
    (let [agent (str (:evidence/author entry))
          session (some-> (:evidence/session-id entry) str)
          results (vec (or (field (body-map entry) :results) []))]
      (when (and (not (str/blank? agent)) (not (str/blank? session)) (seq results))
        (swap! !retrievals
               (fn [cache]
                 (let [prior (get cache [agent session])
                       at (str (:evidence/at entry))]
                   (if (and prior (pos? (compare (:observed-at prior) at)))
                     cache
                     (assoc cache [agent session]
                            {:evidence-id (:evidence/id entry)
                             :basis-status :persisted
                             :observed-at at
                             :results results})))))))))

(defn reset-cache! []
  (reset! !retrievals {})
  (reset! !cards {})
  (reset! !refreshing #{})
  (reset! !card-refreshing #{})
  (reset! !checked-at {}))

(defn observe-results!
  "Publish exact-seat results before the durable evidence append completes."
  [agent session results observed-at evidence-id basis-status]
  (when (and (not (str/blank? (str agent)))
             (not (str/blank? (str session)))
             (seq results))
    (swap! !retrievals assoc [(str agent) (str session)]
           {:evidence-id evidence-id
            :basis-status basis-status
            :observed-at (str observed-at)
            :results (vec results)})))

(defn cached-retrieval
  "Return the inspectable exact-seat cache entry used for latency probes."
  [agent session]
  (get @!retrievals [(str agent) (str session)]))

(defn refresh!
  "Refresh an exact seat from the evidence LIST seam. Intended for startup/tests,
   never for the render path. query-fn receives an EvidenceQuery."
  ([agent session] (refresh! agent session nil))
  ([agent session query-fn]
   (let [query-fn (or query-fn
                      (fn [q]
                        (estore/query* (or (:evidence-store @mcs/!config) estore/!store) q)))
         entries (query-fn {:query/tags [:context-retrieval]
                            :query/author (str agent)
                            :query/session-id (str session)
                            :query/limit 100})
         exact (filter #(and (= (str agent) (str (:evidence/author %)))
                             (= (str session) (str (:evidence/session-id %)))
                             (context-retrieval? %)) entries)
         latest (last (sort-by #(str (:evidence/at %)) exact))]
     (when latest (observe-entry! latest))
     latest)))

(defn refresh-async! [agent session]
  (let [key [(str agent) (str session)]]
    (when-not (contains? @!refreshing key)
      (swap! !refreshing conj key)
      (future
        (try (refresh! agent session)
             (catch Throwable _)
             (finally (swap! !refreshing disj key)))))))

(defn- encode [value] (URLEncoder/encode (str value) "UTF-8"))

(defn- default-card-query
  "A CURRENT read of TYPE edges at ENDPOINT. SYSTEM-AS-OF is accepted for the
   query-fn contract but deliberately not sent.

   Until 2026-11-14 this sent valid-as-of = system-as-of = now. An as-of
   type+end read cannot use futon1b's hyperedge sidecar index, so each call
   scanned every hyperedge (~10 s, 60 s timeouts under load). The 1 + N of
   them per card refresh held futon1b's expensive-read permits, which starved
   the sidecar's own catch-up (none completed from 11-13 19:19 to 11-14
   16:30); with the as-of instant inlined they also filled XTDB's plan cache
   (futon1b holes/E-xtdb-plan-cache-heap.md). A current read is served from
   the index in ~20 ms and returns what an as-of-now read did, minus a single
   snapshot across the refresh's reads; the refresh recomputes the card each
   time, so that is not needed."
  [type endpoint _system-as-of]
  (let [path (str "/api/alpha/hyperedges?type=" (encode (subs (str type) 1))
                  "&end=" (encode endpoint)
                  "&limit=1000&include-total=false")]
    (:hyperedges (hx-store/request! "http://127.0.0.1:7073" "GET" path nil))))

(defn refresh-cards!
  "Refresh an exact-seat card projection. QUERY-FN receives
   [type endpoint system-as-of] and returns hyperedges. Selections are read by
   exact session endpoint, then withdrawals by each matching selection act id.
   Malformed historical documents are reported in the cache entry and excluded
   from the projection."
  ([agent session] (refresh-cards! agent session default-card-query))
  ([agent session query-fn]
   (let [system-as-of (str (Instant/now))
         read-edge (fn [edge]
                     (try
                       {:record (card-record/hyperedge->record edge)}
                       (catch clojure.lang.ExceptionInfo e
                         {:unreadable {:hx/id (:hx/id edge)
                                       :reason (:reason (ex-data e))}})))
         selection-edges (or (query-fn :pattern-card/selection
                                       (str "session:" session) system-as-of) [])
         parsed-selections (mapv read-edge selection-edges)
         seat-selections (->> parsed-selections
                              (keep :record)
                              (filter #(and (= (str agent) (str (:agent %)))
                                            (= (str session) (str (:session %)))))
                              vec)
         withdrawal-edges (mapcat #(or (query-fn :act/withdrawal
                                                  (:id %) system-as-of) [])
                                  seat-selections)
         parsed-withdrawals (mapv read-edge withdrawal-edges)
         records (concat seat-selections (keep :record parsed-withdrawals))
         unreadable (into (vec (keep :unreadable parsed-selections))
                          (keep :unreadable parsed-withdrawals))
         result (card-acts/card-as-of records (str agent) (str session) system-as-of)
         entry {:result result :observed-at system-as-of :unreadable unreadable}]
     (cache-card-entry! agent session entry)
     entry)))

(defn refresh-cards-async! [agent session]
  (let [key [(str agent) (str session)]]
    (when-not (contains? @!card-refreshing key)
      (swap! !card-refreshing conj key)
      (future
        (try (refresh-cards! agent session)
             (catch Throwable _)
             (finally (swap! !card-refreshing disj key)))))))

(defn- recheck-async!
  [agent session]
  (let [key [(str agent) (str session)]
        now (System/currentTimeMillis)
        before @!checked-at]
    (when (and (>= (- now (get before key 0)) recheck-interval-ms)
               (compare-and-set! !checked-at before (assoc before key now)))
      (refresh-async! agent session)
      (refresh-cards-async! agent session))))

(defn- fresh? [render-at observed-at]
  (fresh-within? render-at observed-at stale-after))

(defn- result-field [result k] (or (get result k) (get result (name k))))

(defn- lu-ranked-segment
  "驴's picks, already written on the turn record, as the pattern segment.
  One store read of an already-written field — the provider never waits for
  the whistle (it runs off the render path from the :recorded event). Nil
  when the render context names no turn record, the record carries no
  :lu_ranked from 驴, or the read fails."
  [{:keys [agent-id session-id] :as ctx}]
  (try
    (let [id (some-> (:turn-record-id ctx) str)]
      (when (and id (turn-store/record-id? id))
        (when-let [lu (:lu_ranked (turn-store/read-record
                                   (or prompt-line/*turn-record-store*
                                       (turn-store/store))
                                   id))]
          (when (and (= "驴" (:source lu)) (seq (:ranked lu)))
            (let [ranked (mapv #(assoc (select-keys % [:id :rank]) :source "驴")
                               (:ranked lu))
                  top-id (some-> (:id (first ranked)) str)]
              (when-not (str/blank? top-id)
                (let [also (keep :id (rest ranked))]
                  {:segment/id :pattern
                   :segment/value (str "~" top-id)
                   :segment/ranked ranked
                   :segment/provider "futon3c.agency.pattern-card-provider/provider"
                   :segment/observed-at (str (or (:at lu) (Instant/now)))
                   :segment/basis {:scope {:agent-id (str agent-id)
                                           :session-id (str session-id)
                                           :basis-status :lu-ranked}}
                   :segment/header
                   (str "驴 " top-id
                        (when (seq also) (str "; also " (str/join ", " also))))})))))))
    (catch Throwable _ nil)))

(defn- embedding-segment
  "The exact-session embedding segment from the cache, as before packet 2b."
  [{:keys [agent-id session-id render-at]}]
  (let [key [(str agent-id) (str session-id)]
        cached (get @!retrievals key)]
    (if-not cached
      nil
      (if-not (fresh? (str render-at) (:observed-at cached))
        nil
        (let [ranked (sort-by #(long (or (result-field % :rank) Long/MAX_VALUE))
                              (:results cached))
              top (first ranked)
              id (some-> (result-field top :id) str)
              score (result-field top :score)
              shown (take 3 ranked)
              ranked-entries (map-indexed (fn [i r]
                                            {:id (some-> (result-field r :id) str)
                                             :score (result-field r :score)
                                             :rank (or (result-field r :rank) (inc i))
                                             :source "embedding"})
                                          shown)
              also (keep :id (rest ranked-entries))]
          (when-not (str/blank? id)
            {:segment/id :pattern
             :segment/value (str "~" id)
             :segment/ranked (vec ranked-entries)
             :segment/provider "futon3c.agency.pattern-card-provider/provider"
             :segment/observed-at (:observed-at cached)
             :segment/basis {:evidence-ref (:evidence-id cached)
                             :scope {:agent-id (str agent-id)
                                     :session-id (str session-id)
                                     :basis-status (:basis-status cached)}}
             :segment/header
             (str "retrieved " id " " score
                  (when (seq also) (str "; also " (str/join ", " also))))}))))))

;; ------------------------------------------------- the 驴/m40 read (packet 2b)

(def m40-budget-ms
  "The hard ceiling the render path ever waits for one 驴/m40 read. The
  read itself runs on a future and is deref'd with this timeout, so the
  provider never blocks longer. 150 ms (claude-11, packet 2b)."
  150)

(def ^:dynamic *read-near*
  "Seam over lum/read-near so tests never start the resident python."
  nil)

(def ^:dynamic *m40-off-switch*
  "Seam over the off-switch file path so tests never touch the real one."
  nil)

(defn- m40-off?
  []
  (try (.isFile (io/file (str (or *m40-off-switch* lum/off-switch-path))))
       (catch Throwable _ false)))

(defn m40-parity-even?
  "The alternation: even first sha256 byte of RECORD-ID → 驴/m40, odd → the
  embedding. Deterministic per record, so the comparison between the two
  sources stays fair across turns (claude-11, packet 2b)."
  [record-id]
  (let [d (.digest (MessageDigest/getInstance "SHA-256")
                   (.getBytes ^String (str record-id) "UTF-8"))]
    (even? (bit-and 0xFF (aget ^bytes d 0)))))

(defn- read-m40
  "One bounded 驴/m40 read for RECORD-ID's source text: the future is deref'd
  with the hard budget and cancelled on timeout, and the result carries :at
  and, on timeout, :reason \"budget\". Never throws."
  [record-id text]
  (let [f (future (try ((or *read-near* lum/read-near)
                        (str text) {:record-id record-id})
                      (catch Throwable t
                        {:ranked [] :neighbours 0 :ms 0 :source nil
                         :reason (str "read-error: " (.getMessage t))})))
        result (deref f m40-budget-ms ::budget)]
    (if (identical? ::budget result)
      (do (future-cancel f)
          {:at (str (Instant/now)) :ms m40-budget-ms :source nil
           :reason "budget" :ranked [] :neighbours 0})
      (try (assoc result :at (str (Instant/now)))
           (catch Throwable _
             {:at (str (Instant/now)) :ms 0 :source nil
              :reason "read-error: non-map-result" :ranked [] :neighbours 0})))))

(defn- m40-segment
  "The shown 驴/m40 segment, with the read result and the embedding's ranked
  carried alongside for the record write."
  [{:keys [agent-id session-id]} m40 embedding-ranked]
  (let [ranked (mapv (fn [{:keys [id score rank]}]
                       {:id (str id) :score score :rank rank :source "驴/m40"})
                     (:ranked m40))
        top (first ranked)]
    (when (and top (not (str/blank? (str (:id top)))))
      (cond-> {:segment/id :pattern
               :segment/value (str "~" (:id top))
               :segment/ranked ranked
               :segment/provider "futon3c.agency.pattern-card-provider/provider"
               :segment/observed-at (str (:at m40))
               :segment/basis {:scope {:agent-id (str agent-id)
                                       :session-id (str session-id)
                                       :basis-status :lu-m40}}
               :segment/header (str "驴/m40 " (:id top) " (score " (:score top) ")"
                                    (when-let [also (seq (keep :id (rest ranked)))]
                                      (str "; also " (str/join ", " also))))
               :segment/m40 m40
               :segment/shown-source "驴/m40"}
        (seq embedding-ranked) (assoc :segment/embedding-ranked embedding-ranked)))))

(defn- alternation-segment
  "Packet 2b: for a render context whose record has a source_text, read
  驴/m40 under the hard budget and show either it or the embedding segment
  by the record id's sha parity — even → 驴/m40 (only when the read's
  :source is non-nil), odd → the embedding. Whichever is shown carries the
  m40 read result, the embedding top 3 and :shown-source onto the record.
  Nil (the pre-2b paths) when there is no turn-record-id, no source text,
  or the off-switch file exists."
  [ctx]
  (try
    (let [record-id (some-> (:turn-record-id ctx) str)
          store (or prompt-line/*turn-record-store* (turn-store/store))
          record (when (and record-id (turn-store/record-id? record-id))
                   (turn-store/read-record store record-id))]
      (when (and (map? record)
                 (seq (str (:source_text record)))
                 (not (m40-off?)))
        (let [m40 (read-m40 record-id (:source_text record))
              embedding (embedding-segment ctx)
              embedding-ranked (some-> embedding :segment/ranked)]
          (if (and (m40-parity-even? record-id) (:source m40))
            (or (m40-segment ctx m40 embedding-ranked)
                ;; a nil m40 segment (blank top id) falls back to embedding
                (some-> embedding
                        (assoc :segment/m40 m40
                               :segment/shown-source "embedding"
                               :segment/embedding-ranked embedding-ranked)))
            (some-> embedding
                    (assoc :segment/m40 m40
                           :segment/shown-source "embedding"
                           :segment/embedding-ranked embedding-ranked))))))
    (catch Throwable _ nil)))

(def previous-round-off-switch
  "When this file exists the previous-round swap is off and the header shows
  what it showed before 2026-12-07 (the turn-end embedding pick, or 驴/m40 by
  parity)."
  (str (System/getProperty "user.home") "/code/data/minus40/lu-previous-round-off"))

(def ^:dynamic *previous-round-off-switch* nil)

(defn- previous-round-segment
  "驴's pick for the operator turn that opened the round just completed, shown
  in place of the turn-end embedding pick (Joe, 2026-12-07: 'take the starting
  pattern and swap it for one that suits the previous completed frame better').

  驴 reranks every operator turn about 14 s after it is recorded. The header
  for that same turn is rendered at once, so on 2026-12-07 only 2 of 53
  headers carried 驴's pick; the other picks sat on the record unread. By the
  time the NEXT operator turn is rendered the pick has been there for the
  whole agent turn. So: read this turn's record, follow
  :prev_operator_turn_id, and if that record is in the same session and
  carries a 驴 pick (not the embedding fallback), show it with its quote.
  Two store reads, no model call, nothing waited for.

  The alternation read still runs, so the record keeps :m40_ranked and
  :embedding_ranked for 馬's comparison of sources; :shown_source says
  \"驴/previous-round\". Nil -- and the provider falls through as before --
  when there is no turn record (park wakes, bells), no previous operator turn,
  a different session, no 驴 pick, or the off-switch file exists."
  [{:keys [agent-id session-id] :as ctx}]
  (try
    (let [id (some-> (:turn-record-id ctx) str)
          store (or prompt-line/*turn-record-store* (turn-store/store))]
      (when (and id (turn-store/record-id? id)
                 (not (.isFile (io/file (str (or *previous-round-off-switch*
                                                 previous-round-off-switch))))))
        (let [record (turn-store/read-record store id)
              prev-id (some-> (:prev_operator_turn_id record) str)
              prev (when (and prev-id (turn-store/record-id? prev-id))
                     (turn-store/read-record store prev-id))
              lu (:lu_ranked prev)]
          (when (and (map? prev)
                     (= (str (:session_id prev)) (str (:session_id record)))
                     (= "驴" (:source lu))
                     (seq (:ranked lu)))
            (let [ranked (mapv #(assoc (select-keys % [:id :rank :quote])
                                       :source "驴/previous-round")
                               (:ranked lu))
                  top (first ranked)
                  top-id (some-> (:id top) str)
                  carried (alternation-segment ctx)]
              (when-not (str/blank? top-id)
                (cond-> {:segment/id :pattern
                         :segment/value (str "~" top-id)
                         :segment/ranked ranked
                         :segment/quote (some-> (:quote top) str)
                         :segment/provider "futon3c.agency.pattern-card-provider/provider"
                         :segment/observed-at (str (or (:at lu) (Instant/now)))
                         :segment/basis {:evidence-ref prev-id
                                         :scope {:agent-id (str agent-id)
                                                 :session-id (str session-id)
                                                 :basis-status :lu-previous-round}}
                         :segment/header
                         (str "驴 on the previous round: " top-id
                              (when-let [also (seq (keep :id (rest ranked)))]
                                (str "; also " (str/join ", " also))))
                         :segment/shown-source "驴/previous-round"}
                  (:segment/m40 carried)
                  (assoc :segment/m40 (:segment/m40 carried))
                  (seq (:segment/embedding-ranked carried))
                  (assoc :segment/embedding-ranked
                         (:segment/embedding-ranked carried)))))))))
    (catch Throwable _ nil)))

(defn provider
  [{:keys [agent-id session-id] :as ctx}]
  (recheck-async! agent-id session-id)
  (or (active-pattern-card ctx)
      (provisional-pattern-card ctx)
      (lu-ranked-segment ctx)
      (previous-round-segment ctx)
      (alternation-segment ctx)
      (embedding-segment ctx)))

(defn register! []
  (prompt-line/register-provider!
   {:segment/id :pattern
    :provider "futon3c.agency.pattern-card-provider/provider"
    :fn provider
    ;; 200 ms so the 150 ms 驴/m40 read budget fits inside the provider
    ;; deadline (packet 2b); the whole-render budget (250 ms) still bounds it.
    :budget-ms 200}))

(register!)
