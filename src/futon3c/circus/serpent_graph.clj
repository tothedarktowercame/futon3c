(ns futon3c.circus.serpent-graph
  "蜴 step 1a: incremental miner for the pattern graph.

  Pure Clojure port of scripts/mined_pattern_graph.py's build_graph, with
  incremental state: `advance` reads only analyses that are new or whose
  mtime changed since the last pass, keeps the mined per-record facts in
  state, and re-derives the merged graph. Authored edges (why/how) and
  used-together edges (applied diffs) are recomputed from the library and
  diffs directories on every pass -- those inputs are small, so no mtime
  caching is done for them (a deliberate choice; see the mission brief).

  Out-of-order arrivals: next-in-session edges are re-derived each pass from
  the per-session turn lists kept in state, sorted by (created_at, rel,
  cites) exactly as the Python does, so a turn whose created_at is earlier
  than the session's last mined turn is placed correctly.

  When a file's mtime changes its facts are re-read and REPLACE its old
  facts, so the old record's evidence disappears from the graph -- the state
  then equals a full re-mine of the current tree.

  Edge/evidence shapes mirror the Python: keys are string-keyed maps
  {\"a\" .. \"b\" .. \"kind\" .. \"evidence\" [..]}, merged under
  (min a b)/(max a b)/kind, evidence appended in input order."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io File]))

(def kinds
  "Edge kinds, strongest first (same order as the Python KINDS)."
  ["why" "how" "used-together" "co-cited" "rejected-beside" "next-in-session"])

(def ^:private id-in-prose
  "Python: re.compile(r\"[\\w\\-\\u4e00-\\u9fff]+/[\\w\\-\\u4e00-\\u9fff]+\")
  with re.UNICODE semantics for \\w."
  #"(?U)[\w\-\p{IsHan}]+/[\w\-\p{IsHan}]+")

;; ------------------------------------------------------------- library

(defn library-ids
  "Map of pattern id (path relative to lib, minus .flexiarg) to absolute
  file path, for every .flexiarg under lib-dir."
  [lib-dir]
  (let [root (io/file lib-dir)]
    (if-not (.isDirectory root)
      {}
      (into {}
            (comp (filter #(.isFile ^File %))
                  (filter #(str/ends-with? (.getName ^File %) ".flexiarg"))
                  (map (fn [^File f]
                         (let [rel (str (.relativize (.toPath root) (.toPath f)))]
                           [(subs rel 0 (- (count rel) (count ".flexiarg")))
                            (.getPath f)]))))
            (file-seq root)))))

(defn- flexiarg-lines [path]
  (str/split-lines (slurp path)))

(defn- why-tokens
  "Tokens of @why lines: Python splits line.strip()[4:] on [\\s,\\[\\]]+."
  [lines]
  (mapcat (fn [line]
            (let [s (str/trim line)]
              (when (str/starts-with? s "@why")
                (remove str/blank? (str/split (subs s 4) #"[\s,\[\]]+")))))
          lines))

(defn- how-tokens
  "Pattern-id citations in @how lines (prose regex findall)."
  [lines]
  (mapcat (fn [line]
            (when (str/starts-with? (str/trim line) "@how")
              (re-seq id-in-prose line)))
          lines))

(defn- authored-edges
  "Vector of {:a :b :ev {\"file\" path}} for one authored kind."
  [ids token-fn]
  (into []
        (comp (map (fn [[pid path]]
                     (let [tokens (token-fn (flexiarg-lines path))]
                       (keep (fn [tok]
                               (when (and (contains? ids tok) (not= tok pid))
                                 {:a pid :b tok :ev {"file" path}}))
                             tokens))))
              cat)
        (sort ids)))

;; ------------------------------------------------------------- diffs

(defn applied-diffs
  "Read applied pattern-graph diffs. Returns {:edges [{:a :b :ev}]
  :uses [{\"pattern\" .. \"run\" ..}]}. One run is one observation: a second
  file for the same run adds nothing."
  [directory ids]
  (let [dir (io/file (or directory ""))]
    (if-not (.isDirectory dir)
      {:edges [] :uses []}
      (let [files (->> (.listFiles dir)
                       (filter #(.isFile ^File %))
                       (filter #(str/ends-with? (.getName ^File %) ".json"))
                       (sort-by #(.getPath ^File %)))]
        (loop [fs files, seen #{}, edges [], uses []]
          (if-let [^File f (first fs)]
            (let [diff (json/parse-string (slurp f) false)]
              (if (or (not= "pattern-graph-diff-v1" (get diff "schema"))
                      (contains? seen (get-in diff ["source" "run"])))
                (recur (rest fs) seen edges uses)
                (let [es (for [item (get diff "add_edges" [])
                               :let [a (get item "a") b (get item "b")]
                               :when (and (not= a b)
                                          (contains? ids a)
                                          (contains? ids b))
                               ev (get item "evidence" [])]
                           {:a a :b b :ev ev})
                      us (for [item (get diff "add_uses" [])
                               :when (contains? ids (get item "pattern"))]
                           {"pattern" (get item "pattern")
                            "run" (get-in diff ["source" "run"])
                            "target" (get-in diff ["source" "target"])
                            "position" (get item "position")
                            "wants" (get item "wants" [])})]
                  (recur (rest fs)
                         (conj seen (get-in diff ["source" "run"]))
                         (into edges es)
                         (into uses us)))))
            {:edges edges :uses uses}))))))

;; ------------------------------------------------------------- analyses

(defn- analysis-inputs
  "Ordered [{:path :rel :group :fallback-session}]; batch files first
  (sorted by path), then live files (sorted by path). Group 0 = batch,
  1 = live, matching the Python's input order."
  [batches live]
  (let [batch-files (let [root (io/file (or batches ""))]
                      (if (.isDirectory root)
                        (for [^File d (.listFiles root)
                              :when (.isDirectory d)
                              ^File f (.listFiles d)
                              :when (and (.isFile f)
                                         (str/ends-with? (.getName f) ".analysis.json"))]
                          f)
                        []))
        live-files (let [root (io/file (or live ""))]
                     (if (and (seq (or live "")) (.isDirectory root))
                       (filter (fn [^File f]
                                 (and (.isFile f)
                                      (str/starts-with? (.getName f) "turn-")
                                      (str/ends-with? (.getName f) ".json.analysis.json")))
                               (.listFiles root))
                       []))
        mk (fn [group root]
             (fn [^File f]
               {:path (.getPath f)
                :rel (str (.relativize (.toPath (io/file root)) (.toPath f)))
                :group group}))
        batch (map (mk 0 batches) (sort-by #(.getPath ^File %) batch-files))
        live' (map (fn [m] (update m :rel #(str "live/" %)))
                   (map (mk 1 live) (sort-by #(.getPath ^File %) live-files)))]
    (into []
          (map (fn [m] (assoc m :fallback-session
                                (first (str/split (:rel m) #"/")))))
          (concat batch live'))))

(defn- expanduser [s]
  (if (str/starts-with? s "~")
    (str (System/getProperty "user.home") (subs s 1))
    s))

(defn- request-json
  "The analysis' request file (session_id, created_at); {} when absent."
  [d ^File analysis-file]
  (let [p (get d "request_file")]
    (if (or (nil? p) (str/blank? p))
      {}
      (let [p (expanduser p)
            f (io/file (if (.isAbsolute (io/file p))
                         p
                         (str (.getParentFile analysis-file) File/separator p)))]
        (if (.isFile f)
          (try (json/parse-string (slurp f) false)
               (catch Throwable _ {}))
          {})))))

(defn- pairs
  "Sorted unique pairs of xs (Python pairs())."
  [xs]
  (let [v (vec (sort xs))]
    (for [i (range (count v))
          j (range (inc i) (count v))]
      [(v i) (v j)])))

(defn- analysis-facts
  "Mined facts for one analysis file: its cited pattern set, expanded
  rejected-beside evidence, and session placement."
  [^File f rel group fallback-session ids mtime]
  (let [d (json/parse-string (slurp f) false)
        req (request-json d f)
        cites (java.util.HashSet.)
        rejected (transient [])]
    (doseq [s (get d "sentences" [])
            :let [sid (get s "id")]
            [k fr] (map-indexed vector (get s "fragments" []))]
      (let [where (str rel "#" sid "." k)
            cited (into #{}
                        (keep #(let [id (get % "id")]
                                 (when (contains? ids id) id)))
                        (get fr "pattern_refs" []))
            rejs (filter #(contains? ids (get % "id"))
                         (get fr "pattern_rejections" []))]
        (doseq [c cited] (.add cites c))
        ;; Python iterates the cited set in hash order; we use sorted order
        ;; for determinism (evidence is compared as a set per edge).
        (doseq [r rejs
                c (sort cited)
                :when (not= c (get r "id"))]
          (let [m {:a (get r "id") :b c
                   :ev {"at" where
                        "reason" (get r "reason" "")}}]
            (conj! rejected m)))))
    {:rel rel
     :group group
     :mtime mtime
     :cites (vec (sort cites))
     :rejected (persistent! rejected)
     :session (or (get req "session_id") fallback-session)
     :created-at (or (get req "created_at") "")}))

;; ------------------------------------------------------------- mining

(defn- mined-edge-kinds
  "Co-cited, rejected-beside and next-in-session edges from ordered facts,
  in the Python's append order."
  [ordered]
  (let [co-cited (into []
                       (mapcat (fn [{:keys [rel cites]}]
                                 (map (fn [[a b]] {:a a :b b :ev {"at" rel}})
                                      (pairs cites))))
                       ordered)
        rejected (into [] (mapcat :rejected) ordered)
        sessions (group-by :session (filter #(seq (:cites %)) ordered))
        next-in (into []
                      (mapcat
                       (fn [[_session turns]]
                         (let [ts (vec (sort-by (juxt :created-at :rel :cites)
                                                turns))]
                           (mapcat (fn [[t1 t2]]
                                     (for [x (:cites t1)
                                           y (:cites t2)
                                           :when (not= x y)]
                                       {:a x :b y
                                        :ev {"at" (str (:rel t1)
                                                       " -> "
                                                       (:rel t2))}}))
                                   (partition 2 1 ts)))))
                      sessions)]
    {"co-cited" co-cited
     "rejected-beside" rejected
     "next-in-session" next-in}))

(defn- merge-edges
  "Merge triples under (min a b)/(max a b)/kind, evidence appended in
  KINDS order then input order; return the sorted vector of edge maps."
  [edges-by-kind]
  (let [m (reduce (fn [acc kind]
                    (reduce (fn [acc {:keys [a b ev]}]
                              (let [[lo hi] (if (neg? (compare a b)) [a b] [b a])
                                    k [lo hi kind]]
                                (update acc k
                                        (fn [e]
                                          (if e
                                            (update e "evidence" conj ev)
                                            {"a" lo "b" hi "kind" kind
                                             "evidence" [ev]})))))
                            acc
                            (get edges-by-kind kind)))
                  {}
                  kinds)]
    (vec (sort-by (fn [e] [(get e "kind") (get e "a") (get e "b")])
                  (vals m)))))

;; ------------------------------------------------------------- components

(defn- components
  "Union-find components of nodes over triples, sorted by descending size.
  Tie order follows (sort nodes); the Python ties on dict order, so compare
  components as sets, not by index order."
  [triples nodes]
  (let [parent (atom (into {} (map (juxt identity identity)) nodes))]
    (letfn [(find-root [x]
              (loop [x x]
                (let [p (get @parent x x)]
                  (if (= p x)
                    x
                    (recur p)))))]
      (doseq [{:keys [a b]} triples]
        (swap! parent assoc (find-root a) (find-root b)))
      (let [groups (group-by find-root nodes)]
        (vec (sort-by count #(compare %2 %1) (vals groups)))))))

(defn- summary-row [through kind-triples acc-triples nodes]
  (let [comps (components acc-triples nodes)
        n (count (distinct (map (fn [{:keys [a b]}] (sort [a b]))
                                kind-triples)))]
    {"through" through
     "edges" n
     "giant" (count (first comps))
     "components" (count comps)
     "singletons" (count (filter #(= 1 (count %)) comps))}))

(defn- build-summary [edges-by-kind nodes]
  (loop [ks kinds, acc [], out []]
    (if-let [k (first ks)]
      (let [acc' (into acc (get edges-by-kind k))]
        (recur (rest ks) acc'
               (conj out (summary-row k (get edges-by-kind k) acc' nodes))))
      out)))

;; ------------------------------------------------------------- turn votes
;;
;; Cross-session votes (step 2a): every settled operator turn record's
;; pattern_use, keyed by pattern. Turn records are turn-*.json under the
;; :turns dir (NOT *.analysis.json, NOT *.candidates.json); files that parse
;; to a non-map are skipped. The vote shape mirrors the stored fields:
;; {"outcome" "text" "rejection_kind" "session" "turn" "at" "agent"
;;  "offered_with"}. Nothing identifies the pattern TEXT the vote was made
;; on: neither pattern_use nor pattern_choice carries a sha/hash.

(defn- turn-inputs
  "Ordered [{:path :rel}] of turn record files under TURNS-DIR."
  [turns-dir]
  (let [root (io/file (or turns-dir ""))]
    (if-not (.isDirectory root)
      []
      (into []
            (comp (filter #(.isFile ^File %))
                  (filter (fn [^File f]
                            (let [n (.getName f)]
                              (and (str/starts-with? n "turn-")
                                   (str/ends-with? n ".json")
                                   (not (str/ends-with? n ".analysis.json"))
                                   (not (str/ends-with? n ".candidates.json"))))))
                  (map (fn [^File f]
                         {:path (.getPath f)
                          :rel (str "turns/" (.getName f))})))
            (sort-by #(.getPath ^File %) (.listFiles root))))))

(defn- turn-intents
  "The turn's analysed intents: the operator's acts, stripped to their
  short labels. [] when the record carries no acts."
  [d]
  (into []
        (keep (fn [a]
                ;; The operator's own acts are the turn's context; the
                ;; reply's acts (port?/target) describe the agent, not the
                ;; situation the pattern was offered for.
                (when (and (map? a) (= "operator" (get a "author")))
                  (select-keys a ["id" "kind" "about" "author" "target"
                                  "port?"]))))
        (get d "acts")))

(defn- id-shaped-name?
  "Red-link keep rule: split the name on /; keep it only when it has at
  least two segments, every segment contains a letter, and no segment is
  a single character. Drops word-noise like \"and/or\"-misses such as
  \"a/b\" or \"123/456\" while keeping \"and/or\" itself."
  [s]
  (let [segs (str/split (str s) #"/")]
    (and (<= 2 (count segs))
         (every? (fn [seg]
                   (and (<= 2 (count seg))
                        (some? (re-find #"[A-Za-z]" seg))))
                 segs))))

(defn- redirect-facts
  "One operator turn record's 🈘 facts (R1's parsed redirect/request
  keys): {:redirects [edge ..] :requests [entry ..] :red-links [[name
  turn] ..]}. A rejected pattern_use with redirect ids yields one
  {:from pid :to target :kind \"use\"} edge per target; a choice-none
  pattern_choice yields one {:from candidate :to target :kind \"choice\"}
  edge per offered candidate x target. A choice with \"request\" true or
  a redirect-none is a helpdesk request. Missing names that pass
  id-shaped-name? are red links."
  [d]
  (let [pu (get d "pattern_use")
        pc (get d "pattern_choice")
        at-of (fn [m] (or (get m "at") (get d "created_at")))
        base {"turn" (get d "turn_id")
              "session" (get d "session_id")
              "agent" (get d "agent_id")
              "intents" (turn-intents d)}
        edge (fn [from to raw at kind]
               (assoc base "from" from "to" to "raw" raw "at" at
                      "kind" kind))
        pu-redir (get pu "redirect")
        pc-redir (get pc "redirect")
        use-edges (when (and (map? pu) (map? pu-redir)
                             (= "rejected" (get pu "outcome"))
                             (string? (get pu "pattern")))
                    (map #(edge (get pu "pattern") %
                                (get pu-redir "raw") (at-of pu) "use")
                         (get pu-redir "ids")))
        choice-none? (and (map? pc) (= "none" (get pc "choice")))
        choice-edges (when (and choice-none? (map? pc-redir))
                       (for [cand (get pc "candidate_ids")
                             to (get pc-redir "ids")]
                         (edge cand to (get pc-redir "raw") (at-of pc)
                               "choice")))
        request (when (and (map? pc)
                           (or (true? (get pc "request"))
                               (true? (get pc-redir "none"))))
                  {"turn" (get d "turn_id")
                   "session" (get d "session_id")
                   "agent" (get d "agent_id")
                   "at" (at-of pc)
                   "raw" (or (get pc-redir "raw") "")
                   "text" (get pc "text")
                   "source" "pattern-line"})
        words-request (when (and (map? pu) (map? pu-redir)
                                 (= "rejected" (get pu "outcome"))
                                 (not (str/blank? (str (get pu-redir "raw"))))
                                 (empty? (get pu-redir "ids"))
                                 (not (true? (get pu-redir "none"))))
                        {"turn" (get d "turn_id")
                         "session" (get d "session_id")
                         "agent" (get d "agent_id")
                         "at" (at-of pu)
                         "raw" (get pu-redir "raw")
                         "text" (get pu "text")
                         "source" "redirect-words"})
        missing (concat (when (map? pu-redir) (get pu-redir "missing"))
                        (when (map? pc-redir) (get pc-redir "missing")))]
    {:redirects (vec (distinct (concat use-edges choice-edges)))
     :requests (vec (keep identity [request words-request]))
     :red-links (vec (distinct (map #(vector % (get d "turn_id"))
                                    (filter id-shaped-name? missing))))}))

(defn- helpdesk-facts
  "One turn record's ㊡ helpdesk facts (R4b-2): {:helpdesk [request ..]
  :withdrawn [act-id ..]}. Paragraph requests are the record's
  request-help acts (R4b-1: the reply's marks on agent records, the
  operator's own -o- acts on operator records); kind is \"unclassified\"
  until R4b-3/4 routes them. Withdraw acts name their target act id."
  [d]
  {:helpdesk
   (vec (keep (fn [a]
                (when (and (map? a) (= "request-help" (get a "kind")))
                  (let [text (str (get a "text"))]
                    {"id" (get a "id")
                     "kind" "unclassified"
                     "source" "paragraph"
                     "turn" (get d "turn_id")
                     "session" (get d "session_id")
                     "asker" (if (= "operator" (get a "author"))
                               "joe" (get a "author"))
                     "at" (get a "at")
                     "text" (subs text 0 (min 500 (count text)))
                     "raw" (get a "text")})))
              (get d "acts")))
   :withdrawn
   (vec (keep (fn [a]
                (when (and (map? a) (= "withdraw" (get a "kind")))
                  (get a "target")))
              (get d "acts")))})

(defn- pattern-line-requests
  "The file's mined pattern-line requests, helpdesk-shaped (R4b-2):
  id <turn>-pattern (-2 for a second request in one turn), kind
  \"pattern\", source \"pattern-line\"."
  [facts]
  (vec (map-indexed
        (fn [idx r]
          (let [text (str (get r "text"))]
            {"id" (str (get r "turn") "-pattern"
                       (when (pos? idx) (str "-" (inc idx))))
             "kind" "pattern"
             "source" "pattern-line"
             "turn" (get r "turn")
             "session" (get r "session")
             "asker" (get r "agent")
             "at" (get r "at")
             "text" (subs text 0 (min 500 (count text)))
             "raw" (get r "raw")}))
        (:requests facts))))

(defn helpdesk-list
  "The ㊡ helpdesk queue (R4b-2): paragraph and pattern-line requests
  from every scanned turn, sorted by (\"at\", \"id\") (the endpoint
  reverses for newest-first). State: \"answered\" when the answers map
  (R4b-3 will fill it; empty today) keys the id, \"withdrawn\" when a
  later 🈡 act targets the request's act id, else \"open\"."
  ([turn-facts] (helpdesk-list turn-facts {}))
  ([turn-facts answers]
   (let [withdrawn (into #{} (mapcat :withdrawn (vals turn-facts)))]
     (vec (sort-by (fn [r] [(str (get r "at")) (str (get r "id"))])
                   (map (fn [r]
                          (assoc r "state"
                                 (cond (contains? answers (get r "id")) "answered"
                                       (contains? withdrawn (get r "id")) "withdrawn"
                                       :else "open")))
                        (mapcat (fn [facts]
                                  (concat (:helpdesk facts)
                                          (pattern-line-requests facts)))
                                (vals turn-facts))))))))

(defn- turn-vote-facts
  "One turn record's vote facts: {:votes [[pid vote] ..] :redirects ..
  :requests .. :red-links ..}. Empty when the file is not a settled
  operator turn."
  [^File f rel mtime ids]
  (let [d (try (json/parse-string (slurp f) false)
               (catch Throwable _ nil))
        operator? (and (map? d)
                       (= "operator" (get d "origin")))]
    (merge
     {:rel rel
      :mtime mtime
      :redirects [] :requests [] :red-links []}
     (helpdesk-facts d)
     (when operator?
       (redirect-facts d))
     {:votes (if operator?
              (let [pu (get d "pattern_use")
                    pid (get pu "pattern")]
                (if (and (map? pu) (contains? ids pid))
                  (let [offered (->> (get-in d ["pattern_choice" "candidate_ids"] [])
                                     (remove #(= % pid))
                                     (filter #(contains? ids %))
                                     vec)]
                    [[pid {"outcome" (get pu "outcome")
                           "text" (get pu "text")
                           "rejection_kind" (get pu "rejection_kind")
                           "session" (get d "session_id")
                           "turn" (get d "turn_id")
                           "at" (or (get pu "at") (get d "created_at"))
                           "agent" (get d "agent_id")
                           "intents" (turn-intents d)
                           "offered_with" offered}]])
                  []))
              [])})))

(defn- votes-map
  "Merge per-file vote facts into {pid [vote ..]}, each list sorted by
  (\"at\", \"turn\")."
  [turn-facts]
  (into {}
        (map (fn [[pid votes]]
               [pid (vec (sort-by (fn [v] [(str (get v "at"))
                                           (str (get v "turn"))])
                                  (map second votes)))]))
        (group-by first (mapcat :votes (vals turn-facts)))))

(defn- redirects-list
  "Merge per-file redirect edges into one list sorted by (\"at\", \"turn\",
  \"from\", \"to\")."
  [turn-facts]
  (vec (sort-by (fn [r] [(str (get r "at")) (str (get r "turn"))
                         (str (get r "from")) (str (get r "to"))])
                (mapcat :redirects (vals turn-facts)))))

(defn- requests-list
  "Merge per-file helpdesk requests into one list sorted by (\"at\",
  \"turn\")."
  [turn-facts]
  (vec (sort-by (fn [r] [(str (get r "at")) (str (get r "turn"))])
                (mapcat :requests (vals turn-facts)))))

(defn- red-links-map
  "Merge per-file red-link [name turn] pairs into {name {\"count\" n
  \"turns\" [..]}}; count is pairs, turns the sorted distinct turn ids."
  [turn-facts]
  (into {}
        (map (fn [[name pairs]]
               [name {"count" (count pairs)
                      "turns" (vec (sort (distinct (map second pairs))))}]))
        (group-by first (mapcat :red-links (vals turn-facts)))))

;; ------------------------------------------------------------- standings
;;
;; O1a (online learning, first half): per-pattern standings learned from
;; votes and redirects. Plain counts only — no decay, no weighting, no
;; scores, so the counts stay prior+data for O1b's 驴 prior.

(def standing-fields
  "The numeric standing fields (by_context is the sixth, nested one)."
  ["fit" "reject" "text_fault" "redirected_from" "redirected_to"])

(defn- empty-standing []
  {"fit" 0 "reject" 0 "text_fault" 0
   "redirected_from" 0 "redirected_to" 0 "by_context" {}})

(defn- intent-kinds
  "Distinct intent kinds on a vote's/redirect's turn (its operator acts)."
  [entry]
  (distinct (keep #(get % "kind") (get entry "intents"))))

(defn- bump
  "Increment FIELD in STANDING; when CONTEXT-FIELD is given, also under
  each of KINDS in by_context."
  [standing field kinds context-field]
  (let [s (update standing field (fnil inc 0))]
    (if context-field
      (reduce (fn [s2 k]
                (update-in s2 ["by_context" k context-field] (fnil inc 0)))
              s kinds)
      s)))

(defn standings-map
  "Per-pattern standings from turn facts: {pid {\"fit\" n \"reject\" n
  \"text_fault\" n \"redirected_from\" n \"redirected_to\" n \"by_context\"
  {intent-kind {\"fit\" n \"reject\" n \"redirected_to\" n}}}}. fit counts
  applied/adapted/obvious votes; reject counts rejected votes except
  text faults; text_fault counts rejection_kind \"text\" (the pattern
  text is wrong, not evidence about fit — kept out of by_context)."
  [turn-facts]
  (reduce
   (fn [acc facts]
     (let [acc (reduce
                (fn [acc [pid vote]]
                  (let [oc (get vote "outcome")
                        kinds (intent-kinds vote)
                        up (fn [field context-field]
                             (update acc pid
                                     #(bump (or % (empty-standing))
                                            field kinds context-field)))]
                    (cond
                      (contains? #{"applied" "adapted" "obvious"} oc)
                      (up "fit" "fit")

                      (and (= "rejected" oc)
                           (= "text" (get vote "rejection_kind")))
                      (up "text_fault" nil)

                      (= "rejected" oc)
                      (up "reject" "reject")

                      :else acc)))
                acc (:votes facts))]
       (reduce
        (fn [acc r]
          (let [kinds (intent-kinds r)]
            (-> acc
                (update (get r "from")
                        #(bump (or % (empty-standing))
                               "redirected_from" kinds nil))
                (update (get r "to")
                        #(bump (or % (empty-standing))
                               "redirected_to" kinds "redirected_to")))))
        acc (:redirects facts))))
   {}
   (vals turn-facts)))

(defn edges-learned
  "{\"redirect\" [[from to n] ..]} aggregated from the redirect edges,
  sorted."
  [turn-facts]
  {"redirect"
   (vec (sort (map (fn [[[from to] n]] [from to n])
                   (frequencies (map (fn [r] [(get r "from") (get r "to")])
                                     (mapcat :redirects
                                             (vals turn-facts)))))))})

(defn- facts-turn-ids
  "Turn ids named by one per-file facts entry's votes/redirects/requests."
  [facts]
  (into #{}
        (keep identity)
        (concat (map (fn [[_pid vote]] (get vote "turn")) (:votes facts))
                (map #(get % "turn") (:redirects facts))
                (map #(get % "turn") (:requests facts))
                (map #(get % "turn") (:helpdesk facts)))))

(defn load-answers-file
  "The librarian's answers log (R4b-3) as {request-id answer-entry},
  last line wins. {} when absent/unreadable."
  [path]
  (let [f (io/file (or path ""))]
    (if-not (.isFile f)
      {}
      (into {}
            (keep (fn [line]
                    (when-not (str/blank? line)
                      (try (let [m (json/parse-string line false)]
                             (when (and (map? m) (get m "id"))
                               [(get m "id") m]))
                           (catch Throwable _ nil)))))
            (str/split-lines (slurp f))))))

;; ------------------------------------------------------------- state

(defn empty-state
  "An empty incremental-miner state for `advance`."
  []
  {:cursor {} :facts {} :graph nil})

(defn- build-graph-value
  "Assemble the build_graph-shaped value from parts (string keys, same as
  the Python's JSON), plus \"votes\" (step 2a: not part of the Python
  comparator fields)."
  [ids edges-by-kind uses records turn-facts answers]
  (let [nodes (vec (sort (keys ids)))
        merged (merge-edges edges-by-kind)
        summary (build-summary edges-by-kind nodes)
        strong (into []
                     (mapcat #(get edges-by-kind %))
                     ["used-together" "co-cited" "rejected-beside"])
        giant (first (components (into strong
                                       (concat (get edges-by-kind "why")
                                               (get edges-by-kind "how")))
                                 nodes))
        final-comps (components (reduce into [] (map #(get edges-by-kind %) kinds))
                                nodes)
        comp-by-pattern (into {}
                              (comp (map-indexed (fn [idx comp]
                                                   (map (fn [p] [p (inc idx)]) comp)))
                                    cat)
                              final-comps)
        xiang (vec (sort (filter #(str/starts-with? % "象/") (keys ids))))
        xiang-comps (vec (sort (distinct (map comp-by-pattern xiang))))]
    {"records" records
     "patterns" (count ids)
     "pattern_ids" nodes
     "summary" summary
     "giant_without_weak_edges" (vec (sort giant))
     "象_family" {"patterns" xiang
                 "components" xiang-comps
                 "giant_component" (when (seq final-comps) 1)
                 "in_giant_component" (and (seq xiang)
                                           (= [1] xiang-comps))}
     "uses" uses
     "edges" merged
     "votes" (votes-map turn-facts)
     "redirects" (redirects-list turn-facts)
     "requests" (requests-list turn-facts)
     "helpdesk" {"requests" (helpdesk-list turn-facts answers)
                 "answers" answers}
     "red_links" (red-links-map turn-facts)
     "standings" (standings-map turn-facts)
     "edges_learned" (edges-learned turn-facts)}))

(defn advance
  "One incremental pass. Reads only analyses that are new or whose mtime
  changed since the last pass (and forgets any that vanished); recomputes
  authored (why/how) and used-together edges from the library and diffs
  directories, which are small. Returns a new state; the graph value is
  under :graph."
  [state {:keys [batches live library diffs turns answers] :as _dirs}]
  (let [ids (library-ids library)
        inputs (analysis-inputs batches live)
        current (into {} (map (juxt :rel identity)) inputs)
        facts0 (into {}
                     (filter #(contains? current (key %)))
                     (:facts state))
        facts (reduce (fn [acc {:keys [rel path group fallback-session]}]
                        (let [^File f (io/file path)
                              m (.lastModified f)]
                          (if (= m (get-in acc [rel :mtime]))
                            acc
                            (assoc acc rel
                                   (analysis-facts f rel group
                                                   fallback-session ids m)))))
                      facts0
                      (vals current))
        turn-inputs' (turn-inputs turns)
        turn-current (into {} (map (juxt :rel identity)) turn-inputs')
        turn-facts0 (into {}
                          (filter #(contains? turn-current (key %)))
                          (:turn-facts state))
        dropped-turn-ids (into #{}
                               (mapcat facts-turn-ids)
                               (map (:turn-facts state)
                                    (remove #(contains? turn-current %)
                                            (keys (:turn-facts state)))))
        changed-turn-ids (atom #{})
        turn-facts (reduce (fn [acc {:keys [rel path]}]
                             (let [^File f (io/file path)
                                   m (.lastModified f)]
                               (if (= m (get-in acc [rel :mtime]))
                                 acc
                                 (let [facts' (turn-vote-facts f rel m ids)]
                                   (swap! changed-turn-ids into
                                          (facts-turn-ids (get acc rel)))
                                   (swap! changed-turn-ids into
                                          (facts-turn-ids facts'))
                                   (assoc acc rel facts')))))
                           turn-facts0
                           (vals turn-current))
        ordered (vec (sort-by (juxt :group :rel) (vals facts)))
        mined (mined-edge-kinds ordered)
        {ut :edges uses :uses} (applied-diffs diffs ids)
        edges-by-kind (assoc mined
                             "why" (authored-edges ids why-tokens)
                             "how" (authored-edges ids how-tokens)
                             "used-together" ut)
        graph (build-graph-value ids edges-by-kind uses (count facts)
                                 turn-facts (load-answers-file answers))]
    (assoc state
           :cursor (into {} (map (fn [[rel f]] [rel (:mtime f)])) facts)
           :facts facts
           :turn-cursor (into {}
                              (map (fn [[rel f]] [rel (:mtime f)]))
                              turn-facts)
           :turn-facts turn-facts
           :last-turn-changes (into dropped-turn-ids @changed-turn-ids)
           :graph graph)))

(defn graph-value
  "The graph value of the last `advance`: the same JSON-shaped map the
  Python build_graph returns (string keys)."
  [state]
  (:graph state))
