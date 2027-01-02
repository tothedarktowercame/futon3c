(ns futon3c.circus.routes
  "Read-only HTTP-facing adapter for Circus QA. Maps and keyword values are
  normalized here so transport/http remains a thin Ring adapter."
  (:require [futon3c.scripts.mission-scope-view :as scope-view]
            [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [futon3c.circus.activity :as activity]
            [futon3c.circus.chain-record :as chain]
            [futon3c.circus.qa :as qa]
            [futon3c.circus.serpent :as serpent]
            [futon3c.circus.trace :as trace]
            [futon3c.giraffe.run :as giraffe]
            [futon3c.xiang.turn-service :as turn-service]
            [futon3c.xiang.turn-store :as turns]))

(def default-root giraffe/default-root)
(def default-certificate-root
  (str (or (System/getenv "FUTON3C_ROOT")
           (io/file (System/getProperty "user.home") "code" "futon3c"))
       "/data/circus-certificates"))

(defn json-ready [x]
  (cond
    (map? x) (into {} (map (fn [[k v]] [(if (keyword? k) (name k) (str k))
                                         (json-ready v)])) x)
    (keyword? x) (name x)
    (set? x) (mapv json-ready (sort-by pr-str x))
    (sequential? x) (mapv json-ready x)
    :else x))

(defn- run-generated-at [manifest]
  (or (:generated_at manifest) (:generated-at manifest)
      (when-let [[_ stamp] (re-find #"^(\d{8}T\d{6}\.\d{3}Z)-" (str (:run-id manifest)))]
        (try
          (str (java.time.Instant/from
                (.parse (java.time.format.DateTimeFormatter/ofPattern
                         "yyyyMMdd'T'HHmmss.SSSX") stamp)))
          (catch Exception _ stamp)))))

(defn- safe-run-id? [s]
  (boolean (and (string? s) (re-matches #"[A-Za-z0-9._-]+" s))))

(defn- resolve-run [{:keys [root latest-run-fn verify-run-fn] :as _cfg} requested]
  (let [root (or root default-root)
        latest-run-fn (or latest-run-fn giraffe/newest-field-run)
        verify-run-fn (or verify-run-fn giraffe/verify-run)
        run-id (if (or (nil? requested) (= "latest" requested))
                 (:run-id (latest-run-fn root)) requested)
        dir (when (safe-run-id? run-id) (io/file root run-id))]
    (cond
      (or (nil? run-id) (nil? dir) (not (.isDirectory dir)))
      {:error {:status 404 :reason "run-not-found" :run requested}}

      :else
      ;; newest-field-run returns only a run that verifies; re-check an
      ;; explicitly named run only.
      (let [verification (if (or (nil? requested) (= "latest" requested))
                           {:ok? true}
                           (verify-run-fn dir))]
        (if (:ok? verification)
          {:run-id run-id :run-dir (.getAbsolutePath dir)
           :manifest (edn/read-string (slurp (io/file dir "manifest.edn")))}
          {:error {:status 409 :reason "run-unverified" :run run-id
                   :verification verification}})))))

(defn- certificate [cfg run-id turn-id]
  (let [root (or (:certificate-root cfg) default-certificate-root)
        file (io/file root (str turn-id "-" run-id ".lean"))
        sidecar (io/file (str (.getAbsolutePath file) ".check.json"))]
    (if (.isFile file)
      {:path (.getAbsolutePath file)
       :check (when (.isFile sidecar) (json/parse-string (slurp sidecar)))}
      {:path nil :check nil})))

(defn- attach-certificates [cfg run-id result]
  (letfn [(attach [relation]
            (if-let [turn-id (get-in relation [:turn :id])]
              (assoc relation :certificate (certificate cfg run-id turn-id))
              relation))]
    (cond-> result
      (:items result)
      (update :items
              #(mapv (fn [item]
                       (update item :focus-relations
                               (fn [rows] (mapv attach (or rows []))))) %))
      (:focus-relations result)
      (update :focus-relations #(mapv attach %)))))

(def ^:private cache-limit 64)

(defonce ^:private !qa-cache
  ;; A verified run never changes, so its QA answer is cached by run id
  ;; (top-items ~7 s live, 2026-11-17). Certificates are attached after the
  ;; cache, so a newly checked certificate shows at once. run=latest still
  ;; resolves on every call, so a new run is picked up.
  (atom {}))

(defn- cached-qa [k compute]
  (or (get @!qa-cache k)
      (let [v (compute)]
        (when (= :ok (:status v))
          (swap! !qa-cache #(assoc (if (>= (count %) cache-limit) {} %) k v)))
        v)))

(defn- error-response [status reason & [extra]]
  {:status status :body (json-ready (merge {:status :error :reason reason} extra))})

(defn top-items-response [cfg params]
  (try
    (let [resolved (resolve-run cfg (get params "run"))]
      (if-let [error (:error resolved)]
        (error-response (:status error) (:reason error) (dissoc error :status :reason))
        (let [{:keys [run-id run-dir manifest]} resolved
              n (try (Long/parseLong (str (or (get params "n") 10)))
                     (catch Exception _ 10))
              top-fn (or (:qa-top-fn cfg) qa/top-items)
              result (cached-qa [:top-items top-fn run-id n]
                                #(top-fn (merge (:qa-opts cfg) {:run-dir run-dir :n n})))]
          {:status 200
           :body (json-ready
                  (assoc (attach-certificates cfg run-id result)
                         :run run-id :generated_at (run-generated-at manifest)))})))
    (catch Throwable t
      (error-response 503 "qa-unavailable"
                      {:message (.getMessage t)
                       :failure (some-> t ex-data :reason)}))))

(defn why-not-response [cfg params]
  (if (str/blank? (get params "item"))
    (error-response 400 "item-required")
    (try
      (let [resolved (resolve-run cfg (get params "run"))]
        (if-let [error (:error resolved)]
          (error-response (:status error) (:reason error) (dissoc error :status :reason))
          (let [{:keys [run-id run-dir manifest]} resolved
                why-fn (or (:qa-why-fn cfg) qa/why-not)
                item (get params "item")
                result (cached-qa [:why-not why-fn run-id item]
                                  #(why-fn (merge (:qa-opts cfg)
                                                  {:run-dir run-dir :item item})))]
            {:status 200
             :body (json-ready
                    (assoc (attach-certificates cfg run-id result)
                           :run run-id :generated_at (run-generated-at manifest)))})))
      (catch Throwable t
        (error-response 503 "qa-unavailable"
                        {:message (.getMessage t)
                         :failure (some-> t ex-data :reason)})))))

;; ------------------------------------------------------- growing turn strand

(defn strand-cache [] {:entries (atom {}) :dirty (atom {})})

(defonce ^:private default-strand-cache (strand-cache))

(defn mark-strand-dirty!
  "Invalidate the cached projection for a turn after any turn-service event."
  ([turn-id] (mark-strand-dirty! default-strand-cache turn-id))
  ([cache turn-id]
   (when turn-id (swap! (:dirty cache) update (str turn-id) (fnil inc 0)))
   nil))

;; Reload-safe: re-evaluating this namespace replaces the keyed listener.
(turn-service/add-turn-listener!
 ::strand-cache
 (fn [{:keys [id]}] (mark-strand-dirty! id)))

(defn- gcc-counts [gcc]
  (into {}
        (map (fn [[animal reading]]
               [animal (cond-> {:status (:status reading)}
                         (= :present (:status reading))
                         (assoc :count (count (:clusion-ids reading)))
                         (= :absent (:status reading))
                         (assoc :reason (:reason reading)))])
             gcc)))

(def ^:private ma-parts [:I1 :I2 :G :B])

(defn- mapped-part [part]
  (when (and (map? part) (some? (:element part)) (some? (:turn part)))
    part))

(defn- ma-thread [row]
  (let [parts (into {}
                    (keep (fn [part]
                            ;; Prefer the chain reading when both windows map
                            ;; the same role: that is the longer-reach strand.
                            (when-let [[window reading]
                                       (or (when-let [v (mapped-part (get-in row [:chain part]))]
                                             [:chain v])
                                           (when-let [v (mapped-part (get-in row [:turn part]))]
                                             [:turn v]))]
                              [part {:window window :from (:turn reading)}])))
                    ma-parts)]
    (when (and (contains? #{:partial :occurrence "partial" "occurrence"}
                          (:status row))
               (seq parts))
      {:pattern (:pattern row) :status (:status row) :parts parts})))

(defn- ma-projection [verdict]
  (let [rows (vec (:patterns verdict))]
    {:status (or (:state verdict) :read)
     :window (vec (:window verdict))
     :threads (into [] (keep ma-thread) rows)
     :void-count (count (filter #(contains? #{:void "void"} (:status %)) rows))}))

(defn- ma-quote-edges [turn-id verdict]
  (->> (:patterns verdict)
       (mapcat (fn [row]
                 (for [window [:turn :chain]
                       part ma-parts
                       :let [reading (mapped-part (get-in row [window part]))
                             from (:turn reading)]
                       :when (and reading (not= (str turn-id) (str from)))]
                   {:from turn-id :to from :kind :quotes
                    :pattern (:pattern row) :part part})))
       distinct
       vec))

(defn- open-acts [rows]
  (mapv #(select-keys % [:act :author :kind]) (or rows [])))

;; The intents a turn opened or closed, for Mojira's intent graph (Joe
;; 2026-11-18: "a flowchart that runs top to bottom, a bit like a git merge
;; diagram, but showing the intents that are realised"). Only acts that
;; open a port or target another act; each with its short "about" label,
;; never its full text.
(defn- intent-acts [acts]
  (->> (or acts [])
       (filter #(or (:port? %) (:target %)))
       (mapv #(select-keys % [:id :kind :about :author :target :port?]))))

(defn- closed-acts [rows]
  (mapv #(select-keys % [:act :kind]) (or rows [])))

(defn- turn-edges [{:keys [turn gcc item-links pattern-verdicts]}]
  (let [id (:id turn)
        prev (:prev_operator_turn_id turn)]
    (vec
     (concat
      (when prev [{:from id :to prev :kind :strand}])
      (map (fn [{:keys [item-id kind]}]
             {:from id :to item-id :kind kind}) item-links)
      (map (fn [pattern-id] {:from id :to pattern-id :kind :proposed})
           (get-in gcc [:驴 :clusion-ids]))
      (map (fn [{:keys [pattern status]}]
             {:from id :to pattern :kind status})
           (:threads (ma-projection pattern-verdicts)))
      (ma-quote-edges id pattern-verdicts)))))

(defn- distinct-ids [ids]
  (vec (distinct (remove #(or (nil? %) (str/blank? (str %))) ids))))

(defn- turn-patterns [ranked verdict]
  {:proposed (distinct-ids (map :id (:ranked ranked)))
   :occurs (distinct-ids
            (keep #(when (contains? #{:partial :occurrence "partial" "occurrence"}
                                    (:status %))
                     (:pattern %))
                  (:patterns verdict)))})

(defn- compute-turn [cfg turn-id]
  (let [gcc-fn (or (:turn-gcc-fn cfg) chain/turn-gcc)
        light (gcc-fn (merge (:gcc-opts cfg)
                             {:turn-store (:turn-store cfg) :turn-id turn-id}))]
    {:id turn-id
     :evidence_ref (get-in light [:turn :evidence-ref])
     :session_id (get-in light [:turn :session_id])
     :mission_id (get-in light [:turn :mission_id])
     :patterns (turn-patterns (:lu-ranked light) (:pattern-verdicts light))
     :created_at (get-in light [:turn :created_at])
     :prev_operator_turn_id (get-in light [:turn :prev_operator_turn_id])
     :next_operator_turn_id (get-in light [:turn :next_operator_turn_id])
     :ma_connection (:ma-connection light)
     :ma (ma-projection (:pattern-verdicts light))
     :open_acts (open-acts (:still-open light))
     :closed_acts (closed-acts (:closed-this-turn light))
     :acts (intent-acts (:acts light))
     :gcc (gcc-counts (:gcc light))
     :items (:items light)
     :item_absence (:item-absence light)
     :edges (turn-edges light)}))

(defn- unavailable-turn
  "One turn the graph cannot answer for now (futon1b's index lagging,
  :stale-index, seen live 2026-11-18 during a backfill) is a typed row that
  keeps the walk going, not a failed strand or herd response."
  [cfg turn-id e]
  (let [d (ex-data e)
        record (turns/read-record (:turn-store cfg) turn-id)]
    (when-not record (throw e))
    {:id turn-id :created_at (:created_at record)
     :session_id (:session_id record)
     :mission_id (:mission_id record)
     :patterns (turn-patterns (:lu_ranked record) (:pattern_verdicts record))
     :prev_operator_turn_id (:prev_operator_turn_id record)
     :next_operator_turn_id (:next_operator_turn_id record)
     :unavailable (or (get-in d [:answer :ok :status]) (:reason d) :graph-read-failed)
     :edges (if-let [p (:prev_operator_turn_id record)]
              [{:from turn-id :to p :kind :strand}]
              [])}))

(defn- cached-turn [cfg turn-id force?]
  (let [cache (or (:strand-cache cfg) default-strand-cache)
        dirty-version (get @(:dirty cache) turn-id)
        dirty? (some? dirty-version)
        cached (get @(:entries cache) turn-id)]
    (if (and (not force?) (not dirty?)
             ;; Refresh a pre-common-ground row once after a code reload.
             (contains? cached :mission_id) (contains? cached :patterns)
             (contains? cached :acts) (contains? cached :session_id))
      cached
      (let [result (try (compute-turn cfg turn-id)
                        (catch clojure.lang.ExceptionInfo e
                          (unavailable-turn cfg turn-id e)))]
        ;; A typed unavailable row is not cached: the next poll retries it.
        (when-not (:unavailable result)
          (swap! (:entries cache) assoc turn-id result)
          ;; Do not consume an event that arrived while the projection ran.
          (swap! (:dirty cache)
                 (fn [dirty]
                   (if (= dirty-version (get dirty turn-id))
                     (dissoc dirty turn-id)
                     dirty))))
        result))))

(defn- parse-n [s]
  (try (-> (Long/parseLong (str (or s 20))) (max 1) (min 200))
       (catch Exception _ 20)))

(defn strand-response
  "Return a newest-first, incrementally cached Circus graph for one session.
  Traversal reads the durable session head and stored predecessor pointers;
  it never lists the turn store. SINCE is exclusive and the returned cursor
  is the head observed by this request."
  [cfg params]
  (let [session (get params "session")]
    (cond
      (str/blank? session)
      (error-response 400 "session-required")

      :else
      (let [store (or (:turn-store cfg) (turns/store))
            head-fn (or (:session-head-fn cfg) turns/session-head)
            head (head-fn store session)]
        (if-not head
          (error-response 404 "session-not-found" {:session session})
          (try
            (let [n (parse-n (get params "n"))
                  since (get params "since")
                  rows (loop [id head i 0 out [] seen #{}]
                         (if (or (nil? id) (= id since) (>= i n) (seen id))
                           out
                           (let [row (cached-turn (assoc cfg :turn-store store)
                                                  id (< i 2))]
                             (recur (:prev_operator_turn_id row) (inc i)
                                    (conj out row) (conj seen id)))))
                  edges (vec (mapcat :edges rows))
                  turns (mapv #(dissoc % :edges) rows)]
              {:status 200
               :body (json-ready {:status :ok :session session :head head
                                  :cursor head :turns turns :edges edges})})
            (catch clojure.lang.ExceptionInfo e
              (error-response 503 "strand-unavailable"
                              {:failure (or (:reason (ex-data e)) :read-failed)
                               :message (.getMessage e)}))
            (catch Throwable t
              (error-response 503 "strand-unavailable" {:message (.getMessage t)}))))))))

;; ------------------------------------------------------- parallel session herd

(defn- instant [s] (java.time.Instant/parse (str s)))

(defn- in-window? [at since until]
  (and at (.isAfter (instant at) since) (not (.isAfter (instant at) until))))

(defn- known-session [s]
  (when (and (some? s) (not (str/blank? (str s))) (not= "pending" s)) s))

(defn- herd-lane [cfg store {:keys [session head]} since until agents]
  (loop [id head seen #{} rows [] agent nil]
    (if (or (nil? id) (seen id))
      (when (seq rows)
        (let [ordered (vec (sort-by (comp instant :created_at) rows))]
          {:session session :agent agent :first (:created_at (first ordered))
           :last (:created_at (peek ordered)) :turns ordered
           :missions (distinct-ids (map :mission_id ordered))}))
      (if-let [record (turns/read-record store id)]
        (let [at (:created_at record)
              owner (or agent (:agent_id record))]
          (if (or (and at (not (.isAfter (instant at) since)))
                  (and (seq agents) (not (agents owner))))
            (recur nil seen rows owner)
            (let [projection (when (in-window? at since until)
                               ;; The strand's exact cache and dirty-event versions;
                               ;; a herd poll does not force a second projection.
                               (cached-turn (assoc cfg :turn-store store) id false))
                  row (when projection
                        {:id id :created_at at :ma_status (get-in projection [:ma :status])
                         :mission_id (:mission_id projection)
                         :patterns (:patterns projection)
                         :threads_n (count (get-in projection [:ma :threads]))
                         :quotes_n (count (filter #(= :quotes (:kind %)) (:edges projection)))})]
              (recur (:prev_operator_turn_id record) (conj seen id)
                     (cond-> rows row (conj row)) owner))))
        (recur nil seen rows agent)))))

(defn- herd-bells [store since until agents]
  (->> (turns/bell-indexes store)
       (mapcat :turns)
       (filter #(in-window? (:created_at %) since until))
       (keep (fn [{:keys [id]}]
               (when-let [r (turns/read-record store id)]
                 (when (and (= "agent" (:origin r))
                            (in-window? (:created_at r) since until)
                            (or (empty? agents) (agents (:caller r)) (agents (:agent_id r))))
                   (cond-> {:at (:created_at r) :from_agent (:caller r)
                            :to_agent (:agent_id r) :turn_id id
                            :kind (or (:surface r) "agent")}
                     (known-session (:caller_session r)) (assoc :from_session (:caller_session r))
                     (known-session (:session_id r)) (assoc :to_session (:session_id r)))))))
       (sort-by (juxt (comp instant :at) :turn_id)) vec))

(defn- common-ground
  "Shared keys from windowed lane rows only. More lanes rank first, then the
  latest supporting turn. Mission membership needs no pattern-strength label."
  [lanes]
  (let [observations
        (for [lane lanes
              turn (:turns lane)
              :let [at (instant (:created_at turn))]
              [kind key via] (concat
                              (for [id (distinct-ids [(:mission_id turn)])]
                                ["mission" id nil])
                              (for [via [:proposed :occurs]
                                    id (get-in turn [:patterns via])]
                                ["pattern" id (name via)]))]
          {:kind kind :key key :via via :at at :turn (:id turn)
           :lane (select-keys lane [:session :agent])})]
    (->> observations
         (group-by (juxt :kind :key))
         (keep (fn [[[kind key] rows]]
                 (let [by-lane (group-by :lane rows)]
                   (when (>= (count by-lane) 2)
                     {:kind kind :key key
                      :lanes (->> by-lane
                                  (map (fn [[lane hits]]
                                         (let [ordered (sort-by :at hits)]
                                           (assoc lane
                                                  :turns (vec (distinct (map :turn ordered)))
                                                  :first_at (str (:at (first ordered)))))))
                                  (sort-by (juxt :session :agent)) vec)
                      :via (filterv (set (keep :via rows)) ["proposed" "occurs"])
                      :latest-at (:at (last (sort-by :at rows)))}))))
         (sort-by (juxt #(count (:lanes %)) :latest-at :kind (comp str :key))
                  #(compare %2 %1))
         (take 50)
         (mapv #(dissoc % :latest-at)))))

(defn herd-response
  "Parallel operator strands plus indexed agent-origin interactions. Window is
  (since, until], defaulting to the last six hours. Cursor is latest served time;
  an empty result retains since. Pending bell sessions stay agent-addressed."
  [cfg params]
  (try
    (let [until (instant (or (get params "until")
                             (str ((or (:now-fn cfg) #(java.time.Instant/now))))))
          since (if-let [s (get params "since")] (instant s) (.minusSeconds until (* 6 3600)))
          agents (set (remove str/blank? (map str/trim (str/split (or (get params "agents") "") #","))))]
      (if (.isAfter since until)
        (error-response 400 "invalid-window")
        (let [store (or (:turn-store cfg) (turns/store))
              lanes (->> (turns/active-session-heads store (.toEpochMilli since))
                         (keep #(herd-lane cfg store % since until agents))
                         (sort-by (juxt :agent :session)) vec)
              bells (herd-bells store since until agents)
              cursor (reduce (fn [latest at] (let [t (instant at)] (if (.isAfter t latest) t latest)))
                             since (concat (map :last lanes) (map :at bells)))]
          {:status 200 :body (json-ready {:lanes lanes :bells bells :cursor (str cursor)
                                          :common_ground (common-ground lanes)})})))
    (catch java.time.format.DateTimeParseException _ (error-response 400 "invalid-time"))
    (catch Exception e (error-response 503 "herd-unavailable" {:message (.getMessage e)}))))


(defn mission-session-patterns-response
  "The mission x session x pattern join: patterns that 驴 proposed or 馬 found
  used in the mission's newest indexed turns, with the sessions they occurred
  in. Not the mission document's own pattern scopes (Joe, 2026-11-18).
  Newest bounded mission receipts, projected through the shared strand cache.
  Missing indexes are explicit; there is no scan fallback."
  [cfg params]
  (let [mission (get params "mission")]
    (if (str/blank? mission)
      (error-response 400 "mission-required")
      (try
        (let [store (or (:turn-store cfg) (turns/store))
              index (turns/mission-index store mission)
              receipts (->> (:turns index) (sort-by (juxt #(str (:created_at %)) :id)) reverse
                            (take (parse-n (or (get params "n") 200))))
              rows (mapv #(cached-turn (assoc cfg :turn-store store) (:id %) false) receipts)
              patterns (reduce
                         (fn [acc row]
                           ;; A turn may have subsequently moved to another mission.
                           (if (not= mission (:mission_id row)) acc
                             (reduce (fn [a [via id]]
                                       (let [old (get a id {:id id :proposed 0 :occurs 0 :sessions []})
                                             newer? (>= (compare (str (:created_at row)) (str (:latest_at old))) 0)]
                                         (assoc a id (cond-> (update old via inc)
                                                       (:session_id row) (update :sessions #(vec (distinct (conj % (:session_id row)))))
                                                       newer? (assoc :latest_at (:created_at row) :latest_turn (:id row))))))
                                     acc (for [via [:proposed :occurs] id (distinct (get-in row [:patterns via]))] [via id]))))
                         {} rows)
              ordered (->> (vals patterns)
                           (sort-by (juxt :occurs :proposed #(str (:latest_at %)) :id)) reverse
                           (take 100) vec)]
          {:status 200 :body (json-ready {:mission mission :turns_read (count rows)
                                         :patterns ordered :unindexed (nil? index)})})
        (catch Exception e (error-response 503 "mission-session-patterns-unavailable" {:message (.getMessage e)}))))))


(def ^:private pattern-binders ["pattern" "psr" "pur"])

(defn mission-pattern-scopes-response
  "The mission's own patterns: the pattern/psr/pur scopes mission-mode finds in
  the mission document (ingested into substrate-2), each with its anchored
  passage. Joe 2026-11-18: these are the \"mission patterns\"; the turn-side
  join is mission-session-patterns. One substrate read per binder type."
  ([params] (mission-pattern-scopes-response params scope-view/fetch-view))
  ([params fetch]
   (let [mission (get params "mission")]
     (if (str/blank? mission)
       (error-response 400 "mission-required")
       (try
         (let [view (fetch mission (scope-view/substrate-url) pattern-binders)
               scopes (->> (:scopes view)
                           (filter #(some #{(:type %)} pattern-binders))
                           (mapv #(-> (select-keys % [:id :pattern_id :pattern_ref :type :title :passage :anchor_state :hx_id])
                                      (update :passage (fn [p] (when p (subs p 0 (min 200 (count p)))))))))]
           {:status 200 :body (json-ready {:mission mission :scopes scopes})})
         (catch Exception e
           (error-response 503 "mission-pattern-scopes-unavailable" {:message (.getMessage e)})))))))

(def ^:private max-related-patterns 100)

(defn- rarity-weight [mission-count]
  (/ 1.0 (/ (Math/log (inc mission-count)) (Math/log 2.0))))

(defn mission-related-missions-response
  "Other missions citing this mission's pattern/psr/pur scopes. Pattern
  rarity is computed from distinct mission ids returned by substrate-2.
  Reads are capped at 100 own patterns and delegated to a bounded, paginated
  hyperedge query per typed pattern."
  ([params]
   (mission-related-missions-response params scope-view/fetch-view
                                      scope-view/fetch-pattern-missions))
  ([params fetch-view fetch-missions]
   (let [mission (get params "mission")]
     (if (str/blank? mission)
       (error-response 400 "mission-required")
       (try
         (let [base-url (scope-view/substrate-url)
               view (fetch-view mission base-url pattern-binders)
               pattern-rows (->> (:scopes view)
                                 (filter #(and (some #{(:type %)} pattern-binders)
                                               (not (str/blank? (:pattern_id %)))))
                                 (map (juxt :pattern_id :type))
                                 distinct
                                 (sort-by (juxt first second))
                                 (take max-related-patterns)
                                 vec)
               patterns (->> pattern-rows (map first) distinct sort vec)
               citations (reduce
                          (fn [acc [pattern binder]]
                            (update acc pattern (fnil into #{})
                                    (fetch-missions pattern binder base-url)))
                          {} pattern-rows)
               related (->> citations
                            (reduce-kv
                             (fn [acc pattern missions]
                               (let [weight (rarity-weight (count missions))]
                                 (reduce (fn [a other]
                                           (if (= mission other)
                                             a
                                             (-> a
                                                 (update-in [other :mission] #(or % other))
                                                 (update-in [other :shared] (fnil conj #{}) pattern)
                                                 (update-in [other :score] (fnil + 0.0) weight))))
                                         acc missions)))
                             {})
                            vals
                            (map #(update % :shared (comp vec sort)))
                            (sort-by (juxt (comp - :score) :mission))
                            (take (parse-n (or (get params "n") 50)))
                            vec)]
           {:status 200
            :body (json-ready {:mission mission
                               :patterns patterns
                               :related related
                               :sources {:futon1b base-url}})})
         (catch Exception e
           (error-response 503 "mission-related-missions-unavailable"
                           {:message (.getMessage e)})))))))

(def ^:private max-related-sessions 60)
(def ^:private max-related-session-turns 30)
(def ^:private max-related-turns 200)

(defn- parse-since-hours [s]
  (try (-> (Long/parseLong (str (or s 24))) (max 1) (min 168))
       (catch Exception _ 24)))

(defn- walk-session-turns
  "Walk HEAD only through durable predecessor pointers. Rows from another
  session are not projected into the result, but still consume the bound."
  [cfg store head {:keys [max-turns session since]}]
  (let [read-turn (or (:read-turn-fn cfg) turns/read-record)
        project-turn (:related-turn-fn cfg)]
    (loop [id head seen #{} visited 0 out []]
      (if (or (nil? id) (seen id) (>= visited max-turns))
        out
        (if-let [record (read-turn store id)]
          (let [at (:created_at record)]
            (if (or (nil? at) (and since (not (.isAfter (instant at) since))))
              out
              (let [row (when (or (nil? (:session_id record))
                                  (= session (:session_id record)))
                          (if project-turn
                            (project-turn id)
                            {:mission_id (:mission_id record)
                             :patterns (turn-patterns (:lu_ranked record)
                                                      (:pattern_verdicts record))}))]
                (recur (:prev_operator_turn_id record) (conj seen id) (inc visited)
                       (cond-> out
                         row (conj (merge row
                                          (select-keys record
                                                       [:origin :source_text :original_text
                                                        :caller :agent_id])
                                          {:id id :created_at at})))))))
          out)))))

(defn- session-pattern-summary [cfg store {:keys [session head]} since]
  (let [rows (walk-session-turns cfg store head
                                 {:max-turns max-related-session-turns
                                  :session session :since since})
        pattern-counts (frequencies
                        (mapcat (fn [row]
                                  (distinct-ids
                                   (concat (get-in row [:patterns :proposed])
                                           (get-in row [:patterns :occurs]))))
                                rows))
        latest (first rows)]
    {:session session
     :agent (some :agent_id rows)
     :mission (some :mission_id rows)
     :latest_at (:created_at latest)
     :latest_turn (:id latest)
     :pattern-counts pattern-counts
     :turns-read (count rows)}))

(defn session-related-sessions-response
  "Other current sessions sharing patterns with SESSION. Current means its
  durable head receipt is inside the bounded time window. Each session is
  walked only through predecessor pointers, for at most 30 turns; at most 60
  head receipts are considered."
  [cfg params]
  (let [session (get params "session")]
    (if (str/blank? session)
      (error-response 400 "session-required")
      (try
        (let [hours (parse-since-hours (get params "since-hours"))
              now ((or (:now-fn cfg) #(java.time.Instant/now)))
              since (.minusSeconds now (* hours 3600))
              store (or (:turn-store cfg) (turns/store))
              active-heads (or (:active-session-heads-fn cfg) turns/active-session-heads)
              all-heads (->> (active-heads store (.toEpochMilli since))
                             (sort-by :session) vec)
              target-head (some #(when (= session (:session %)) %) all-heads)
              heads (if target-head
                      (into [target-head]
                            (take (dec max-related-sessions)
                                  (remove #(= session (:session %)) all-heads)))
                      (vec (take max-related-sessions all-heads)))]
          (if-not target-head
            {:status 200
             :body (json-ready {:session session :patterns [] :related []
                                :window {:since_hours hours
                                         :sessions_seen (count heads)
                                         :turns_read 0}})}
            (let [summaries (mapv #(session-pattern-summary cfg store % since) heads)
                  target (some #(when (= session (:session %)) %) summaries)
                  patterns (->> (:pattern-counts target)
                                (sort-by (juxt (comp - val) key))
                                (mapv key))
                  sessions-by-pattern
                  (reduce (fn [acc summary]
                            (reduce (fn [a pattern]
                                      (update a pattern (fnil conj #{}) (:session summary)))
                                    acc (keys (:pattern-counts summary))))
                          {} summaries)
                  related (->> summaries
                               (keep (fn [summary]
                                       (when-not (= session (:session summary))
                                         (let [shared (->> patterns
                                                           (filter #(contains?
                                                                     (:pattern-counts summary) %))
                                                           sort vec)]
                                           (when (seq shared)
                                             (cond-> {:session (:session summary)
                                                      :latest_at (:latest_at summary)
                                                      :latest_turn (:latest_turn summary)
                                                      :shared shared
                                                      :score (reduce
                                                              + 0.0
                                                              (map #(rarity-weight
                                                                     (count (get sessions-by-pattern %)))
                                                                   shared))}
                                               (:agent summary) (assoc :agent (:agent summary))
                                               (:mission summary) (assoc :mission (:mission summary))))))))
                               (sort-by (juxt (comp - :score) :session))
                               (take (parse-n (or (get params "n") 10)))
                               vec)]
              {:status 200
               :body (json-ready
                      {:session session :patterns patterns :related related
                       :window {:since_hours hours
                                :sessions_seen (count summaries)
                                :turns_read (reduce + 0 (map :turns-read summaries))}})})))
        (catch Exception e
          (error-response 503 "session-related-sessions-unavailable"
                          {:message (.getMessage e)}))))))

(defn- turn-speaker [row]
  (case (:origin row)
    "operator" "operator"
    "agent" (or (:caller row) (:agent_id row) "agent")
    (or (:caller row) (:agent_id row) (:origin row))))

(defn- turn-excerpt [row]
  (let [text (or (:source_text row) (:original_text row) "")]
    (subs text 0 (min 120 (count text)))))

(defn turn-related-turns-response
  "Other turns in TURN's current session that share its patterns. The window
  starts at the durable session head and follows at most 200 predecessor
  links; turns whose stored session differs are never returned."
  [cfg params]
  (let [turn-id (get params "turn")]
    (if (str/blank? turn-id)
      (error-response 400 "turn-required")
      (try
        (let [store (or (:turn-store cfg) (turns/store))
              read-turn (or (:read-turn-fn cfg) turns/read-record)
              target-record (read-turn store turn-id)
              session (:session_id target-record)
              head-fn (or (:session-head-fn cfg) turns/session-head)
              head (when session (head-fn store session))
              rows (if head
                     (walk-session-turns cfg store head
                                         {:max-turns max-related-turns
                                          :session session})
                     [])
              target (some #(when (= turn-id (:id %)) %) rows)
              patterns (if target
                         (distinct-ids
                          (concat (get-in target [:patterns :proposed])
                                  (get-in target [:patterns :occurs])))
                         [])
              turns-by-pattern
              (reduce (fn [acc row]
                        (reduce (fn [a pattern]
                                  (update a pattern (fnil conj #{}) (:id row)))
                                acc
                                (distinct-ids
                                 (concat (get-in row [:patterns :proposed])
                                         (get-in row [:patterns :occurs])))))
                      {} rows)
              related (if (seq patterns)
                        (->> rows
                             (keep (fn [row]
                                     (when-not (= turn-id (:id row))
                                       (let [row-patterns
                                             (set (distinct-ids
                                                   (concat
                                                    (get-in row [:patterns :proposed])
                                                    (get-in row [:patterns :occurs]))))
                                             shared (->> patterns
                                                         (filter row-patterns) sort vec)]
                                         (when (seq shared)
                                           (cond-> {:turn (:id row)
                                                    :created_at (:created_at row)
                                                    :excerpt (turn-excerpt row)
                                                    :shared shared
                                                    :score (reduce
                                                            + 0.0
                                                            (map #(rarity-weight
                                                                   (count (get turns-by-pattern %)))
                                                                 shared))}
                                             (turn-speaker row)
                                             (assoc :speaker (turn-speaker row))))))))
                             (sort-by (juxt (comp - :score)
                                            (comp - #(.toEpochMilli (instant %)) :created_at)
                                            :turn))
                             (take (parse-n (or (get params "n") 11)))
                             vec)
                        [])]
          {:status 200
           :body (json-ready {:turn turn-id :session session
                              :patterns patterns :related related
                              :window {:turns_read (count rows)}})})
        (catch Exception e
          (error-response 503 "turn-related-turns-unavailable"
                          {:message (.getMessage e)}))))))

;; ------------------------------------------------------- circus activity
;; E-circus-in-practice packet 3: one read-only endpoint for Joe's
;; mode-line block — the JVM-resident animals' in-flight counters, the
;; Agency seats' roster status, and one status per animal on the latest
;; operator turn.

(def ^:private seat-prefixes ["驴-" "象-" "馬-" "颈-"])

(defn- circus-seat? [aid]
  (some #(str/starts-with? (str aid) %) seat-prefixes))

(defn- seat-row [[aid a]]
  {:id aid
   :type (:type a)
   :status (:status a)
   :running-jobs (:running-jobs a)
   :last-active (:last-active a)})

(defn- default-registry-fn []
  ((requiring-resolve 'futon3c.agency.registry/registry-status)))

(defn- circus-seats [registry-fn]
  (->> (:agents (registry-fn))
       (filter (comp circus-seat? key))
       (map seat-row)
       (sort-by :id)
       vec))

;; ---- per-animal turn status: "done" | "failed" | "pending" | "absent",
;; with the field the status came from. Checked against live records
;; 2027-01-01 (turn-GWP9tq, turn-R1CKo1, turn-3YP34q).

(defn- xiang-status [record]
  (let [s (:analysis_status record)]
    (cond
      (contains? #{"analyzed" "drafted" "declared" "not-requested"} s)
      {:status "done" :field "analysis_status"}
      (contains? #{"refused" "failed"} s)
      {:status "failed" :field "analysis_status"}
      (= "requested" s)
      {:status "pending" :field "analysis_status"}
      :else {:status "absent" :field "analysis_status"})))

(defn- lu-status [record]
  (cond
    (map? (:lu_ranked_failure record))
    {:status "failed" :field "lu_ranked_failure"}
    (map? (:lu_ranked record))
    {:status "done" :field "lu_ranked"}
    :else {:status "absent" :field "lu_ranked"}))

(def ^:private dog-failure-fields [:dog_recall :dog_use :dog_buried])

(defn- dog-status [record]
  (if-let [failed (some (fn [f]
                          (let [v (get record f)]
                            (when (and (map? v)
                                       (or (:failure_kind v) (= "failed" (:status v))))
                              f)))
                        dog-failure-fields)]
    {:status "failed" :field (name failed)}
    (if-let [done (some (fn [f] (when (map? (get record f)) f))
                        [:dog_use :dog_recall])]
      {:status "done" :field (name done)}
      {:status "absent" :field "dog_recall"})))

(defn- ma-status [record]
  (cond
    (map? (:pattern_verdicts record))
    {:status "done" :field "pattern_verdicts"}
    (map? (:alignment record))
    {:status "done" :field "alignment"}
    (map? (:ma_listener_failure record))
    {:status "failed" :field "ma_listener_failure"}
    (map? (:alignment_pending record))
    {:status "pending" :field "alignment_pending"}
    :else {:status "absent" :field "pattern_verdicts"}))

(defn- hou-status [record]
  (let [fb (:pattern_feedback record)]
    (cond
      (and (map? fb) (:written fb))
      {:status "done" :field "pattern_feedback"}
      (map? (:mentions_failure record))
      {:status "failed" :field "mentions_failure"}
      (and (map? fb) (:pending fb))
      {:status "pending" :field "pattern_feedback"}
      :else {:status "absent" :field "pattern_feedback"})))

(defn turn-animal-statuses
  "One status per Circus animal for an operator turn RECORD, each with the
   record field it was derived from. 颈 has no turn fields: always absent
   (the mode line reads 颈 from its seat and the reread queue)."
  [record]
  {:xiang (xiang-status record)
   :lu (lu-status record)
   :dog (dog-status record)
   :ma (ma-status record)
   :hou (hou-status record)
   :giraffe {:status "absent" :field nil}})

(def ^:private activity-window-ms (* 60 60 1000))

(defn- latest-operator-turn
  "The turn the mode line should show: with PARAMS' \"session\", that
   session's head; else the newest-created head record among session-head
   receipts touched in the last hour. Reads head receipts and the head
   records only; never lists or scans the store."
  [store params]
  (let [session (get params "session")]
    (if-not (str/blank? session)
      (when-let [head (turns/session-head store session)]
        (when (turns/record-id? head)
          (assoc (turns/read-record store head) ::record-id head)))
      (->> (turns/active-session-heads store (- (System/currentTimeMillis)
                                                activity-window-ms))
           (keep (fn [{:keys [head]}]
                   (when (and (string? head) (turns/record-id? head))
                     (assoc (turns/read-record store head) ::record-id head))))
           (sort-by (comp str :created_at))
           last))))

(defn trace-response
  "GET /api/alpha/circus/trace?turn=<turn-id>: the event and span trace
   lines for one turn (M-winged-serpent packet T1), ordered by time.
   Reads today's and yesterday's trace files only. CFG key
   :trace-read-fn (default trace/trace-for-turn) for tests."
  [cfg params]
  (try
    (let [turn (get params "turn")]
      (if (str/blank? turn)
        {:status 400 :body (json-ready {:error "missing-turn-param"})}
        {:status 200
         :body (json-ready
                {:turn turn
                 :lines ((or (:trace-read-fn cfg) trace/trace-for-turn) turn)})}))
    (catch Throwable t
      (error-response 503 "circus-trace-unavailable"
                      {:message (.getMessage t)}))))

(defn helpdesk-response
  "GET /api/alpha/circus/helpdesk?state=open|all: the ㊡ helpdesk queue
  (M-winged-serpent R4b-2), read from 蜴's published graph, newest
  first. No store scan. CFG key :graph-read-fn (default
  serpent/current-graph) for tests."
  [cfg params]
  (try
    (let [graph ((or (:graph-read-fn cfg) serpent/current-graph))
          answers (get-in graph ["helpdesk" "answers"] {})
          requests (mapv (fn [r]
                           (if-let [a (get answers (get r "id"))]
                             (assoc r "answer" (get a "answer")
                                    "answered_at" (get a "at"))
                             r))
                         (get-in graph ["helpdesk" "requests"] []))
          counts (frequencies (map #(get % "state") requests))
          shown (if (= "all" (get params "state"))
                  requests
                  (filterv #(= "open" (get % "state")) requests))]
      {:status 200
       :body (json-ready
              {:requests (vec (reverse shown))
               :counts {"open" (get counts "open" 0)
                        "answered" (get counts "answered" 0)
                        "withdrawn" (get counts "withdrawn" 0)}})})
    (catch Throwable t
      (error-response 503 "circus-helpdesk-unavailable"
                      {:message (.getMessage t)}))))

(defn activity-response
  "GET /api/alpha/circus/activity: the JVM animals' activity snapshot, the
   Circus seats' roster rows, and per-animal statuses of the latest
   operator turn. CFG keys: :turn-store (required), :snapshot-fn (default
   activity/snapshot), :registry-fn (default the live registry-status)."
  [cfg params]
  (try
    (let [store (:turn-store cfg)
          snapshot-fn (or (:snapshot-fn cfg) activity/snapshot)
          registry-fn (or (:registry-fn cfg) default-registry-fn)
          record (when store (latest-operator-turn store params))]
      {:status 200
       :body (json-ready
              {:animals (snapshot-fn)
               :seats (circus-seats registry-fn)
               :turn (when record
                       ;; The store id the record was read by (turn-…).
                       ;; :turn_id is a per-agent label (claude-67-turn-1138)
                       ;; that the store rejects as an id.
                       {:id (::record-id record)
                        :turn-label (:turn_id record)
                        :session (:session_id record)
                        :recorded (:created_at record)
                        :statuses (turn-animal-statuses record)})})})
    (catch Throwable t
      (error-response 503 "circus-activity-unavailable"
                      {:message (.getMessage t)}))))
