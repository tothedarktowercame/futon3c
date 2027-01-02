(ns futon3c.xiang.lu-rerank
  "驴, the retrieval reranker: re-pick the patterns shown to a turn.

  The embedding retrieval picks the top 3 patterns for a turn; the offline
  experiment (LAB-2026-10-24-lu-rerank-offline, 1badc90c8) showed a Haiku
  reranker over a classical candidate pool picks patterns that actually occur
  twice as often (chain_mapped >= 2: 12 vs 6 over 24 turns). This namespace
  is that reranker as a library: a candidate pool (embedding top 20 plus the
  giant-graph neighbours of the session's already-occurrent patterns), one
  bounded whistle to the 驴 seat with a verbatim-quote ground for every pick,
  and an embedding fallback so a timeout never blocks a render.

  Injectable :ask like futon3c.xiang.ma-reading / ma-occurrence; nothing here
  writes to any turn record."
  (:require [cheshire.core :as json]
            [futon3c.agency.pattern-use :as pattern-use]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [futon3c.agency.pattern-search :as pattern-search]
            [futon3c.arxana.pattern-occurrences :as occurrences]
            [futon3c.arxana.pattern-proposals :as proposals]
            [futon3c.arxana.turn-mention-writer :as mention-writer]
            [futon3c.circus.activity :as activity]
            [futon3c.xiang.ma-occurrence :as ma]
            [futon3c.xiang.turn-service :as turn-service]
            [futon3c.xiang.turn-store :as ts]
            [futon3c.xiang.whistle-ask :as wa])
  (:import [java.util.concurrent ExecutorService Executors ThreadFactory]))

(def defaults
  {:seat "驴-haiku"
   :ask nil
   :timeout-ms 30000
   :keep 3
   :embedding-top 20
   :neighbour-cap 15})

(def publication-edn
  "The published-graph pointer; the newest published graph is located through
  it. Configurable per call with :graph-path."
  "/home/joe/storage/serpent/pattern-graph/mined-pattern-graph.json.publication.edn")

(def edge-kind-order
  "Neighbours are ranked by edge kind, best first."
  ["why" "how" "used-together" "co-cited" "rejected-beside" "next-in-session"])

(def min-quote-words 5)

;; ------------------------------------------------------------- the graph leg

(defn graph-path
  "The newest published graph's path, read from the publication pointer (an
  EDN map with :graph-path). Falls back to the pointer's own directory's
  graph.json when the pointer is unreadable."
  ([]
   (graph-path publication-edn))
  ([pointer-path]
   (or (try (-> (edn/read-string (slurp pointer-path))
                :graph-path
                str
                not-empty)
            (catch Throwable _ nil))
       (str (io/file (.getParentFile (io/file pointer-path)) "graph.json")))))

(defn- stringify-keys*
  "Keyword keys back to strings, recursively (votes are consumed with
  string keys, as the miner wrote them)."
  [x]
  (cond
    (map? x) (into {} (map (fn [[k v]] [(if (keyword? k) (str (symbol k)) (str k))
                            (stringify-keys* v)])) x)
    (vector? x) (mapv stringify-keys* x)
    :else x))

(defn load-graph
  "The graph as {:edges [{:a .. :b .. :kind ..}] :votes {pattern-id
  [vote ..]} :redirects [{..}] :pattern_ids [..]}; nil when
  absent/unreadable."
  [path]
  (try
    (let [parsed (json/parse-string (slurp path) true)]
      (cond-> {:edges (vec (:edges parsed))}
        (:votes parsed) (assoc :votes (stringify-keys* (:votes parsed)))
        (:redirects parsed) (assoc :redirects (stringify-keys* (:redirects parsed)))
        (:standings parsed) (assoc :standings (stringify-keys* (:standings parsed)))
        (:pattern_ids parsed) (assoc :pattern_ids (vec (map str (:pattern_ids parsed))))))
    (catch Throwable _ nil)))

;; ------------------------------------------------------- cross-session votes
;;
;; M-winged-serpent step 2b: the published graph carries "votes" (蜴 step
;; 2a). The prompt shows earlier votes from OTHER sessions on the pooled
;; candidates, so relevance learned in one session reaches the next.
;; Same-session rejections stay with recent-rejections; votes carry no hash
;; of the pattern text, so a vote may concern an older wording.

(def votes-per-candidate
  "At most this many votes shown per candidate."
  2)

(def vote-line-limit
  "At most this many vote lines in the prompt overall."
  8)

(def vote-reason-max
  "Vote reasons are trimmed to this many characters."
  200)

(defn- vote-date [at]
  (let [s (str at)]
    (subs s 0 (min 10 (count s)))))

(defn vote-lines
  "The cross-session vote lines to show for POOL: votes on the pool's
  candidates from sessions other than SESSION-ID, skipping outcome-less
  votes and text-fault rejections (those concern the pattern's wording,
  not its relevance). Per candidate at most votes-per-candidate votes,
  preferring votes whose offered_with overlaps POOL most, then newest;
  at most vote-line-limit lines overall, candidates in pool order.
  VOTES is the graph's :votes map {pattern-id [vote ..]} with string
  keys. Returns [{:pattern .. :line ..}]."
  [votes pool session-id]
  (let [pool-set (set pool)
        showable? (fn [v]
                    (and (some? (get v "outcome"))
                         (not= "text" (get v "rejection_kind"))
                         (not= (str session-id) (str (get v "session")))))
        overlap (fn [v] (count (filter pool-set (get v "offered_with"))))
        reason (fn [v]
                 (let [t (str/replace (str (or (get v "text") "")) #"\s+" " ")]
                   (if (> (count t) vote-reason-max)
                     (str (subs t 0 vote-reason-max) "\u2026")
                     t)))]
    (vec
     (take vote-line-limit
           (mapcat (fn [pid]
                     (map (fn [v]
                            {:pattern pid
                             :line (str "- " pid " " (get v "outcome")
                                        " by " (or (get v "agent") "?")
                                        " (" (vote-date (get v "at")) "): "
                                        (reason v))})
                          (take votes-per-candidate
                                     ;; newest first, then stable-sort so
                                     ;; best pool-overlap comes first and
                                     ;; ties stay newest-first
                                     (sort-by (fn [v] (- (overlap v)))
                                              (sort-by (fn [v]
                                                         (str (get v "at")))
                                                       #(compare %2 %1)
                                                       (filter showable?
                                                               (get votes pid)))))))
                   pool)))))

;; ------------------------------------------------------- 🈘 redirects
;;
;; M-winged-serpent R3: the published graph carries "redirects" (R2) —
;; an agent rejected a candidate and named the pattern it would rather
;; have had. A pooled candidate redirected away from in ANOTHER session
;; shows that here, and the wanted target joins the pool so this turn can
;; pick it. Same-session redirects stay out (like same-session votes).

(def redirects-per-candidate
  "At most this many redirect lines shown per candidate."
  2)

(def max-redirect-lines
  "At most this many redirect lines in the prompt overall."
  6)

(def redirect-pool-add-limit
  "At most this many wanted redirect targets join the candidate pool."
  3)

(defn- cross-session-redirects-from
  "Redirects whose \"from\" is one of POOL, grouped by \"from\",
  excluding SESSION-ID's own session."
  [redirects pool session-id]
  (let [pool-set (set pool)]
    (group-by #(get % "from")
              (filter #(and (contains? pool-set (get % "from"))
                            (not= (str session-id) (str (get % "session"))))
                      redirects))))

(defn- redirect-intent-label
  "The redirect turn's short intents: distinct \"about\" labels of its
  acts, joined; nil when it carries none."
  [r]
  (let [abouts (distinct (keep #(get % "about") (get r "intents")))]
    (when (seq abouts)
      (str/join ", " abouts))))

(defn redirect-lines
  "The cross-session redirect lines to show for POOL: redirects whose
  \"from\" is a pool candidate, from sessions other than SESSION-ID. Per
  candidate at most redirects-per-candidate, newest first; at most
  max-redirect-lines overall, candidates in pool order. REDIRECTS is the
  graph's :redirects list with string keys. Returns [{:pattern :line
  :redirect}] where :redirect is the source entry."
  [redirects pool session-id]
  (let [by-from (cross-session-redirects-from redirects pool session-id)]
    (vec
     (take max-redirect-lines
           (mapcat (fn [pid]
                     (map (fn [r]
                            {:pattern pid
                             :redirect r
                             :line (str "- " pid ": rejected by "
                                        (or (get r "agent") "?")
                                        " on " (vote-date (get r "at"))
                                        (when-let [label (redirect-intent-label r)]
                                          (str " for a turn about " label))
                                        "; wanted " (get r "to"))})
                          (take redirects-per-candidate
                                (sort-by (fn [r] (str (get r "at")))
                                         #(compare %2 %1)
                                         (get by-from pid)))))
                   pool)))))

(defn redirect-additions
  "Wanted \"to\" ids of POOL candidates' cross-session redirects that are
  library patterns (in PATTERN-IDS, a set) and not already in POOL, in
  pool order, at most redirect-pool-add-limit."
  [redirects pool session-id pattern-ids]
  (let [pool-set (set pool)
        by-from (cross-session-redirects-from redirects pool session-id)]
    (vec
     (take redirect-pool-add-limit
           (remove pool-set
                   (distinct
                    (filter #(contains? pattern-ids %)
                            (mapcat (fn [pid]
                                      (map #(get % "to") (get by-from pid)))
                                    pool))))))))

;; ------------------------------------------------------------- standings
;;
;; M-winged-serpent O1b: the published graph carries "standings" (蜴 O1a)
;; — counts of past agent rulings per pattern. Display only: the pool and
;; every score stay as they were. Whether standings should weight the
;; choice is pilot S4's question.

(def max-standing-lines
  "At most this many standing lines in the prompt overall."
  12)

(defn operator-intent-kinds
  "This turn's operator intent kinds (its acts' kinds), in act order;
  nil when the record carries no operator acts at ranking time."
  [record]
  (not-empty
   (distinct
    (keep (fn [a]
            (when (and (map? a) (= "operator" (:author a)))
              (:kind a)))
          (:acts record)))))

(defn standing-lines
  "One standing line per pooled candidate that has any standing
  (fit+reject >= 1), in pool order, at most max-standing-lines.
  INTENT-KINDS: this turn's operator intent kinds (operator-intent-kinds);
  when nil, overall counts only — never an invented context. STANDINGS is
  the graph's :standings map with string keys. Returns [{:pattern
  :line}]."
  [standings pool intent-kinds]
  (vec
   (take max-standing-lines
         (keep (fn [pid]
                 (when-let [s (get standings pid)]
                   (let [f (long (get s "fit" 0))
                         r (long (get s "reject" 0))
                         t (long (get s "text_fault" 0))]
                     (when (pos? (+ f r))
                       {:pattern pid
                        :line (str "- " pid ": fit " f ", rejected " r
                                   (when (pos? t) (str ", text faults " t))
                                   (apply str
                                          (keep (fn [k]
                                                  (when-let [c (get-in s ["by_context" k])]
                                                    (str "; in " k " turns fit "
                                                         (long (get c "fit" 0))
                                                         ", rejected "
                                                         (long (get c "reject" 0)))))
                                                intent-kinds)))}))))
               pool))))

(def seed-turn-limit 8)
;; A turn's stored occurrences change only when 馬 re-reads it, and that
;; changes its record (:pattern_verdicts :at, :pattern_occurrences). Without
;; this, every operator turn re-read up to eight turns' claims and
;; attestations over HTTP: 6-9 s live on 2026-11-16. Only written turns are
;; cached; an unwritten one is cheap to read and may land at any moment.
(defonce ^:private occurrence-reads (atom {}))

(defn- read-occurrences [config {:keys [id record]}]
  (if-let [written (:written (:pattern_occurrences record))]
    (let [k [id written (get-in record [:pattern_verdicts :at])]]
      (or (get @occurrence-reads k)
          (let [r (occurrences/read-turn config (assoc record :id id))]
            (when (seq (:rows r))
              (swap! occurrence-reads #(assoc (if (< 4000 (count %)) {} %) k r)))
            r)))
    (occurrences/read-turn config (assoc record :id id))))

(defn seed-patterns
  "Distinct occurrence/partial pattern ids from the GCC for the last eight
  earlier operator turns in this session, first-seen turn order. Metadata
  :skipped-turns counts turns whose occurrence index is not populated yet."
  ([store record-id] (seed-patterns store record-id (mention-writer/default-config)))
  ([store record-id occurrence-config]
  (when-let [record (ts/read-record store record-id)]
    (let [session (:session_id record)
          at (str (:created_at record))
          earlier (->> (ts/list-records store :session-id session :limit 500)
                       (filter #(= "operator" (get-in % [:record :origin])))
                       (filter #(< (compare (str (get-in % [:record :created_at])) at) 0))
                       (sort-by #(str (get-in % [:record :created_at])))
                       (take-last seed-turn-limit))
          reads (mapv #(read-occurrences occurrence-config %) earlier)
          ids (->> reads (mapcat :rows)
                   (filter #(contains? #{"occurrence" "partial"} (:status %)))
                   (map #(str/replace-first (str (:pattern %)) #"^~" ""))
                   (remove str/blank?) distinct vec)]
      (with-meta ids {:skipped-turns (count (filter #(empty? (:rows %)) reads))})))))

(defn graph-neighbours
  "The neighbours of SEEDS in GRAPH, at most CAP, ordered by best edge kind
  (why, how, co-cited, rejected-beside, next-in-session), then by id."
  ([graph seeds] (graph-neighbours graph seeds (:neighbour-cap defaults)))
  ([graph seeds cap]
   (let [prio (into {} (map-indexed (fn [i k] [k i]) edge-kind-order))
         seeds (set seeds)
         best (reduce (fn [acc {:keys [a b kind]}]
                        (if (or (contains? seeds a) (contains? seeds b))
                          (let [other (if (contains? seeds a) b a)
                                rank (get prio kind 99)]
                            (if (or (contains? seeds other)
                                    (not (string? other)))
                              acc
                              (update acc other
                                      (fn [cur best-rank]
                                        (if cur (min cur best-rank) best-rank))
                                      rank)))
                          acc))
                      {} (:edges graph))]
     (->> (sort-by (fn [[id rank]] [rank (str id)]) (seq best))
          (mapv first)
          (take (long cap))))))

;; --------------------------------------------------------- the embedding leg

(defn embedding-top
  "The embedding top N ids for TEXT, the same search the pattern-card
  provider feeds from (futon3c.agency.pattern-search/search — the resident
  futon3a notions_search over minilm_pattern_embeddings.json), ~-stripped.
  Nil when the search yields nothing."
  ([text] (embedding-top text (:embedding-top defaults)))
  ([text n]
   (->> (pattern-search/search (str text) (long n))
        (keep #(some-> (:id %) str))
        (map #(str/replace-first % #"^~" ""))
        (remove str/blank?)
        vec
        not-empty)))

(defn candidate-pool
  "The 驴 candidate pool for RECORD-ID: (a) the embedding top 20 for the
  record's source_text, then (b) the graph neighbours (at most 15, ranked by
  edge kind) of the session's earlier occurrence/partial patterns. Deduped,
  (a) first. GRAPH may be nil (pool (a) alone)."
  ([store record-id] (candidate-pool store record-id (load-graph (graph-path))))
  ([store record-id graph] (candidate-pool store record-id graph (mention-writer/default-config)))
  ([store record-id graph occurrence-config]
   (when-let [record (ts/read-record store record-id)]
     (let [a (or (embedding-top (str (or (:source_text record) "")))
                 [])
           b (graph-neighbours graph (seed-patterns store record-id occurrence-config))]
       (vec (distinct (concat a b)))))))

;; ---------------------------------------------------------------- the rerank

(defn- candidate-block
  "One candidate's four parts for the prompt (ma-occurrence's read-pattern
  reads the parts the same way occurrence_square.py does, sha256 kept)."
  [pid]
  (let [{:keys [parts]} (ma/read-pattern pid)
        flat #(str/replace (or (get parts %) "MISSING") #"\s+" " ")]
    (format "--- pattern %s\nIF: %s\nHOWEVER: %s\nTHEN: %s\nBECAUSE: %s"
            pid (flat "IF") (flat "HOWEVER") (flat "THEN") (flat "BECAUSE"))))

(def rejection-turn-limit "Earlier operator turns searched for rejections." 8)
(def rejection-limit "Rejections listed in one prompt." 3)

(defn recent-rejections
  "M-pattern-donkey D4: patterns the agent was shown earlier in this session
  and reported as not fitting, newest last, as [{:pattern :reason}]. Reads
  each earlier operator turn's :pattern_use; when the settle hook has not
  written it yet, the same parse is run on the record's reply. Only a
  scope rejection given in the fixed form with a reason counts; faults in
  the pattern text itself do not count. Never throws."
  [store record-id]
  (try
    (when-let [record (and store (ts/read-record store record-id))]
      (let [at (str (:created_at record))]
        (->> (ts/list-records store :session-id (:session_id record) :limit 500)
             (filter #(= "operator" (get-in % [:record :origin])))
             (filter #(< (compare (str (get-in % [:record :created_at])) at) 0))
             (sort-by #(str (get-in % [:record :created_at])))
             (take-last rejection-turn-limit)
             (keep (fn [{:keys [record]}]
                     (let [use (or (:pattern_use record) (pattern-use/use-for record))]
                       (when (and (= "line" (:source use)) (= "rejected" (:outcome use))
                                  (not= "text" (:rejection_kind use))
                                  (not (str/blank? (str (:text use)))))
                         {:pattern (str (:pattern use))
                          :reason (let [t (str/replace (str (:text use)) #"\s+" " ")]
                                    (if (> (count t) 240) (str (subs t 0 240) "…") t))}))))
             (take-last rejection-limit)
             vec)))
    (catch Throwable _ [])))

(defn prompt-for
  "The 驴 whistle: rank the candidates whose IF names a situation element this
  operator turn actually contains, each pick with a verbatim quote from the
  operator text (string-checked afterwards). Ported from the offline script
  lu_rerank_offline.py. REJECTIONS (recent-rejections) are listed when there
  are any; with none the prompt is byte-identical to the two-argument form."
  ([source-text pool] (prompt-for source-text pool nil))
  ([source-text pool rejections] (prompt-for source-text pool rejections nil))
  ([source-text pool rejections votes]
   (prompt-for source-text pool rejections votes nil))
  ([source-text pool rejections votes redirects]
   (prompt-for source-text pool rejections votes redirects nil))
  ([source-text pool rejections votes redirects standings]
  (str
   "A reranking task. You write one JSON reply; nothing else.\n\n"
   "Below are candidate patterns and one operator turn. Rank the SIX "
   "patterns whose IF best names a situation element this operator turn "
   "actually contains. For each pick, give a verbatim quote of at least "
   "5 words, copied exactly from the operator text, that the pattern's "
   "IF names (it will be checked by string match).\n\n"
   "Operator turn:\n" (str (or source-text "")) "\n\n"
   (when (seq rejections)
     (str "Earlier in this session the agent was shown the patterns below and "
          "reported that they did not fit, for the reason given. Pick one of "
          "them again only if this turn's situation is different from the one "
          "it was rejected for, and do not pick another pattern that would "
          "fail for the same reason.\n"
          (str/join "\n" (map #(str "- " (:pattern %) ": " (:reason %)) rejections))
          "\n\n"))
   (when (seq votes)
     (str "Other agents judged some of these patterns in earlier, possibly "
          "different situations (no hash of the pattern text is recorded "
          "with a vote, so a vote may concern an older wording of the "
          "pattern). A pattern applied before may fit again where this "
          "turn's situation is similar; pick one rejected before for scope "
          "only if this turn differs from the reason given. Do not drop a "
          "candidate from the pool because of a vote.\n"
          (str/join "\n" (map :line votes))
          "\n\n"))
   (when (seq redirects)
     (str "Other sessions' redirects: an agent rejected one of these "
          "patterns in an earlier session and named the pattern it would "
          "rather have had for that turn. The wanted pattern may fit "
          "this turn if the turn is alike. Never drop a candidate only "
          "because of a redirect.\n"
          (str/join "\n" (map :line redirects))
          "\n\n"))
   (when (seq standings)
     (str "What past agents ruled on each candidate (counts only). "
          "Agents rate their own fits generously: a blind reader agreed "
          "with 17 of 69 fits but 18 of 20 rejections, so weigh "
          "rejections more than fits. Never drop a candidate for its "
          "counts alone.\n"
          (str/join "\n" (map :line standings))
          "\n\n"))
   (str/join "\n\n" (mapv candidate-block pool))
   "\n\nReply with strict JSON only, an array of at most 6 objects in ranked order:\n"
   "[{\"pattern\": \"family/name\", \"quote\": \"verbatim >=5 words from the operator text\"}]")))

(defn- norm [s] (str/replace (str (or s "")) #"\s+" " "))

(defn check-picks
  "The 驴 quote ground: a pick stands only if its quote, at least 5 words,
  occurs verbatim (whitespace-normalised) in SOURCE-TEXT and names a pooled
  pattern. A pattern id already kept is skipped, so a repeated pick cannot
  take two slots. Failed picks are dropped; the first KEEP survivors are
  taken. Rows are the parsed reply objects in ranked order."
  ([source-text pool rows] (check-picks source-text pool rows (:keep defaults)))
  ([source-text pool rows keep]
   (let [pool (set pool)
         text (norm source-text)]
     (reduce (fn [out row]
               (if (>= (count out) keep)
                 (reduced out)
                 (let [pid (-> row (get "pattern") str (str/replace-first #"^~" ""))
                       quote (-> row (get "quote") str norm str/trim)]
                   (cond
                     (not (contains? pool pid)) out
                     (some #(= (:id %) pid) out) out
                     (or (not (string? quote)) (< (count (str/split quote #"\s+")) min-quote-words)) out
                     (not (str/includes? text quote)) out
                     :else (conj out {:id pid :rank (inc (count out)) :quote quote})))))
             [] rows))))

(defn- extract-array [reply]
  (try
    (let [^String s (str reply)
          lo (.indexOf s "[")
          hi (.lastIndexOf s "]")]
      (when (and (not (neg? lo)) (> hi lo))
        (json/parse-string (subs s lo (inc hi)))))
    (catch Throwable _ nil)))

(defn rerank
  "Re-pick the patterns for RECORD-ID: the 驴 seat reranks the candidate pool
  and the first KEEP verbatim-grounded picks are kept. Returns
  {:ranked [{:id :rank :quote}] :source \"驴\" | \"embedding-fallback\"
   :ms n :reason ...}. On a timeout, an error, no reader wired, an empty pool
  or zero surviving picks, the embedding top 3 is returned with
  :source \"embedding-fallback\" and the reason. Never throws. Nothing is
  written to any record."
  [opts store record-id]
  (try
    (let [opts (merge defaults opts)
          record (and store (ts/read-record store record-id))
          source-text (str (or (:source_text record) ""))
          ;; The live listener's opts carry no :graph; until 2027-01-01
          ;; that passed nil, so live 驴 never had the graph leg. Read the
          ;; published graph unless the caller supplied one (nil included).
          graph (if (contains? opts :graph)
                  (:graph opts)
                  (load-graph (graph-path)))
          pool (candidate-pool store record-id
                               graph
                               (or (:occurrence-config opts)
                                   (mention-writer/default-config)))
          rejections (when-not (pattern-use/off?) (recent-rejections store record-id))
          votes (when-not (pattern-use/off?)
                  (vote-lines (:votes graph) pool (:session_id record)))
          redirects (when-not (pattern-use/off?)
                      (redirect-lines (:redirects graph) pool
                                      (:session_id record)))
          redirect-added (when-not (pattern-use/off?)
                           (redirect-additions (:redirects graph) pool
                                               (:session_id record)
                                               (set (:pattern_ids graph))))
          pool (vec (concat pool redirect-added))
          standings (when-not (pattern-use/off?)
                      (standing-lines (:standings graph) pool
                                      (operator-intent-kinds record)))
          t0 (System/nanoTime)
          {reply :result served-by :seat}
          (when (and (:ask opts) (seq pool))
            (try (wa/call-reader (:ask opts) {:seat (:seat opts)
                                              :prompt (prompt-for source-text pool rejections votes redirects standings)
                                              :timeout-ms (:timeout-ms opts)})
                 (catch Throwable t
                   (throw (ex-info "ask-failed" {:reason (.getMessage t)})))))
          ms (quot (- (System/nanoTime) t0) 1000000)]
      (if (and (seq pool) (string? reply))
        (let [rows (filter map? (or (extract-array reply) []))
              picks (check-picks source-text pool rows (:keep opts))]
          (if (seq picks)
            (cond-> {:ranked picks :source "驴" :seat served-by :ms ms
                     :pool-n (count pool) :candidate_ids (vec pool)}
              (seq rejections) (assoc :rejections_shown (mapv :pattern rejections))
              (seq votes) (assoc :votes_shown (mapv :pattern votes))
              (seq redirects) (assoc :redirects_shown (mapv :redirect redirects))
              (seq redirect-added) (assoc :redirect_added redirect-added)
              (seq standings) (assoc :standings_shown (mapv :pattern standings)))
            {:ranked (vec (map-indexed (fn [i id] {:id id :rank (inc i)})
                                       (embedding-top source-text (:keep opts))))
             :source "embedding-fallback" :ms ms
             :seat served-by :reason "zero-surviving-picks" :pool-n (count pool)
             :candidate_ids (vec pool)}))
        (let [outcome (cond
                        (map? reply) reply
                        (and (seq pool) (:ask opts))
                        (wa/model-failure "model/error" nil "ask returned nil"))]
          (cond-> {:ranked (vec (map-indexed (fn [i id] {:id id :rank (inc i)})
                                              (embedding-top source-text (:keep opts))))
                   :source "embedding-fallback" :ms ms
                   :candidate_ids (vec (or pool []))
                   :reason (cond
                             (not (seq pool)) "empty-pool"
                             (nil? (:ask opts)) "no-reader"
                             :else (:failure_kind outcome))}
            outcome (assoc :model_outcome outcome)))))
    (catch Throwable t
      (try
        (let [record (and store (ts/read-record store record-id))
              source-text (str (or (:source_text record) ""))]
          {:ranked (vec (map-indexed (fn [i id] {:id id :rank (inc i)})
                                     (embedding-top source-text (:keep (merge defaults opts)))))
           :candidate_ids []
           :source "embedding-fallback"
           :ms (:ms (ex-data t) 0)
           :reason (str "ask-error: " (or (.getMessage t) (class t)))})
        (catch Throwable _ {:ranked [] :candidate_ids [] :source "embedding-fallback" :ms 0
                            :reason "error"})))))

;; ------------------------------------------------------------ live wiring

(defn whistle-ask [request]
  (wa/ask-served (assoc request :caller "lu-rerank")))

;; ------------------------------------------- Packet B: the record-time trigger

(def off-switch-path
  "The 驴 off-switch: when this file exists the trigger does nothing. The
  path is an opts key (:off-switch) so tests never touch the real file."
  "/home/joe/code/data/minus40/lu-off")

(def ^:private ^ExecutorService trigger-executor
  ;; One daemon thread, as ma-occurrence's: the whistle can take seconds and
  ;; must never hold the turn service's scheduler or delay record-turn!.
  (Executors/newSingleThreadExecutor
   (reify ThreadFactory
     (newThread [_ r] (doto (Thread. ^Runnable r "lu-rerank") (.setDaemon true))))))

(defn- trigger-off?
  "True when the off-switch file exists (OPTS' :off-switch, else the real
  path above)."
  [opts]
  (try (.isFile (io/file (str (or (:off-switch opts) off-switch-path))))
       (catch Throwable _ false)))

(defn- listener-failure!
  [store id stage error]
  (try
    (activity/record-failure! :lu (str "lu/listener-error " (name stage)))
    (ts/update-record!
     store id
     #(assoc % :lu_ranked_failure
             {:at (str (java.time.Instant/now))
              :failure_kind "lu/listener-error"
              :stage (name stage)
              :attempts (inc (long (or (get-in % [:lu_ranked_failure :attempts]) 0)))
              :error (or (.getMessage ^Throwable error)
                         (str error))}))
    (catch Throwable receipt-error
      (binding [*out* *err*]
        (println "[lu-rerank] could not store listener failure receipt"
                 id (.getMessage ^Throwable receipt-error))))))

(def ^:private max-listener-attempts 3)
(def ^:private retry-window 20)

(defn- retry-candidates
  "Ids among the RETRY-WINDOW newest records, other than ID, that have no
  :lu_ranked and a listener failure receipt under the attempt cap."
  [store id]
  (->> (try (ts/list-records store :limit retry-window) (catch Exception _ nil))
       (keep (fn [{rid :id record :record}]
               (let [f (:lu_ranked_failure record)]
                 (when (and (not= rid id) (map? f) (not (:lu_ranked record))
                            (< (long (or (:attempts f) 1)) max-listener-attempts))
                   rid))))
       vec))

(declare rank-one!)

(defn handle-event
  "One turn-service event for the record-time 驴 rerank under OPTS: run it
  only for a :recorded event with a record id. The :recorded event is
  raised by record-turn! the moment the record is written, before the 小象
  draft, so 驴 works while 狗 does. Skips records with no :source_text,
  records already carrying :lu_ranked (idempotent), and everything when the
  off-switch file exists. Never throws."
  [{:keys [store] :as opts} {:keys [event id]}]
  (when (and (= :recorded event) id (not (trigger-off? opts)))
    (let [store (if (fn? store) (store) store)]
      (when store
        (rank-one! opts store id)
        ;; :recorded fires once per turn, so a failed run is retried by the
        ;; NEXT turn's event: the recent unranked records carrying a
        ;; failure receipt, each at most max-listener-attempts times.
        (doseq [other (retry-candidates store (str id))]
          (rank-one! opts store other))))))

(defn- rank-one! [opts store id]
  (activity/with-activity :lu {:turn (str id)}
    (let [stage (atom :read-record)]
      (try
      (when-let [record (and (ts/record-id? (str id)) (ts/read-record store (str id)))]
        (when (and (= "operator" (or (:origin record) "operator"))
                   (not (str/blank? (str (or (:source_text record) ""))))
                   (not (:lu_ranked record)))
          (reset! stage :rerank)
          (let [{:keys [ranked source seat ms reason model_outcome rejections_shown votes_shown redirects_shown redirect_added standings_shown candidate_ids]}
                (rerank opts store (str id))
                _ (activity/add-detail!
                   {:source (some-> source str)
                    :pool_n (count (or candidate_ids []))
                    :votes_shown (count (or votes_shown []))
                    :model_outcome model_outcome})
                lu (cond-> {:version 1
                    :at (str (java.time.Instant/now))
                    :ms (long (or ms 0)) :source (str source) :reason reason
                    :ranked (mapv (fn [r] (select-keys r [:id :rank :quote]))
                                  (or ranked []))
                    :candidate_ids (vec (or candidate_ids []))}
                     seat (assoc :seat seat)
                     model_outcome (assoc :model_outcome model_outcome)
                     (seq rejections_shown) (assoc :rejections_shown rejections_shown)
                     (seq votes_shown) (assoc :votes_shown votes_shown)
                     (seq redirects_shown) (assoc :redirects_shown redirects_shown)
                     (seq redirect_added) (assoc :redirect_added redirect_added)
                     (seq standings_shown) (assoc :standings_shown standings_shown))]
            (reset! stage :store-ranked)
            (ts/update-record! store (str id)
                               #(-> %
                                    (assoc :lu_ranked lu)
                                    (dissoc :lu_ranked_failure)))
            (reset! stage :write-proposals)
            (let [result (proposals/write! (or (:proposal-config opts)
                                               (mention-writer/default-config))
                                           (assoc record :id (str id)) lu)]
              (ts/update-record! store (str id) #(assoc % :lu_proposals result))
              ;; 馬 may already have read this turn and left a "proposals
              ;; pending" placeholder; tell it the proposals have landed.
              (when-let [notify! (:notify! opts)]
                (notify! {:event :lu-proposals :id (str id)}))))))
      (catch Throwable e
        (listener-failure! store (str id) @stage e))))))

(defn start!
  "Register the record-time 驴 listener on turn-service events. OPTS as per
  defaults plus :store (turn-store, or a 0-arg fn resolved at event time).
  The work runs on this namespace's own single daemon thread, so a slow
  whistle never holds the turn service's scheduler. Re-registering replaces
  the listener."
  [opts]
  (turn-service/add-turn-listener!
   ::lu-rerank
   (fn [event]
     (.submit trigger-executor ^Runnable #((resolve `handle-event) opts event))))
  nil)

(defn- live-service []
  (try (some-> (requiring-resolve 'futon3c.transport.http/xiang-bell-service) deref (apply []))
       (catch Throwable _ nil)))

(defn start-live!
  "Wire the listener to the running service: its store is found at event
  time, so this survives reloads of either namespace."
  []
  (start! {:ask whistle-ask
           :store (fn [] (some-> (live-service) :config :store))
           :notify! (fn [ev] (when-let [svc (live-service)]
                               (@(requiring-resolve 'futon3c.xiang.turn-service/notify-turn!)
                                svc ev)))}))
