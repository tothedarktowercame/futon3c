(ns futon3c.circus.operator-focus
  "Read-only cross-seat attention window. No publications."
  (:require [clojure.edn :as edn]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [futon3c.arxana.digest :as digest]
            [futon3c.arxana.giraffe-needs :as giraffe-needs]
            [futon3c.arxana.item-inventory :as inventory]
            [futon3c.arxana.store :as store]
            [futon3c.circus.hou :as hou]
            [futon3c.circus.hou-store :as hou-store]
            [futon3c.giraffe.missions :as missions]
            [futon3c.xiang.turn-store :as turns])
  (:import [java.net URI URLEncoder]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.time Duration Instant]))

(defonce ^:private clock-client
  (-> (HttpClient/newBuilder) (.connectTimeout (Duration/ofSeconds 2)) .build))

(defn millis [t]
  (if (number? t) (long t) (.toEpochMilli (Instant/parse (str t)))))

(defn in-window? [until hours at]
  (< (- (millis until) (* hours 3600000)) (millis at) (inc (millis until))))

(defn- graph-query!
  "bounded-query! that retries a lagging index briefly. Any answer that is not
  a complete :ok answer throws :supersession-unread: an index that is behind
  returns no edge ids, and reading that as \"no successor\" would be cached
  by the clock decision until the mission file changed."
  [graph-store query]
  (loop [tries 0]
    (let [answer (store/bounded-query! graph-store query)
          status (get-in answer [:ok :status])]
      (cond
        (and (nil? (:error answer)) (= :ok status)
             (not (get-in answer [:ok :truncated?])))
        (:ok answer)

        (and (= :stale-index status) (< tries 3))
        (do (Thread/sleep 50) (recur (inc tries)))

        :else
        (throw (ex-info "Supersession graph unreadable"
                        {:reason :supersession-unread :answer answer}))))))

(defn read-successors
  "Current, exactly attested successor IDs for ITEM. A claim whose attested
  predecessor source SHA no longer matches the inventory is stale (including
  an un-superseded item) and is ignored."
  [cfg item]
  (let [predecessor (:id (inventory/item-record (:id item)))
        q (graph-query! (:graph-store cfg)
                        {:query/type :role-reverse
                         :edge-type [:supersedes 1]
                         :endpoint-role :predecessor
                         :endpoint-id predecessor
                         :limit 200 :order :desc})
        claims (mapv (fn [id]
                       (let [r (store/get-entity (:graph-store cfg) id)]
                         (or (:ok r)
                             (throw (ex-info "Supersession claim unreadable"
                                             {:reason :supersession-unread :answer r})))))
                     (:edge-ids q))]
    (->> claims
         (keep (fn [claim]
                 (let [aq (graph-query! (:graph-store cfg)
                                        {:query/type :attestations
                                         :subject-id (:id claim)
                                         :limit 50})
                       current? (some (fn [aid]
                                        (let [r (store/get-entity (:graph-store cfg) aid)
                                              a (or (:ok r)
                                                    (throw (ex-info "Supersession attestation unreadable"
                                                                    {:reason :supersession-unread
                                                                     :answer r})))]
                                          (and (= "futon3c/item-inventory" (:producer a))
                                               (= :supersession-census (get-in a [:method :name]))
                                               (= (get-in item [:source :sha256])
                                                  (get-in a [:content :file/sha256])))))
                                      (:attestation-ids aq))]
                   (when current?
                     (some (fn [{:keys [role target]}]
                             (when (= :successor role)
                               ((:item-id-by-clusion cfg) (:clusion/id target))))
                           (:endpoints claim))))))
         distinct vec)))

(defn with-gcc-successors
  "Attach GCC successor sets for ROOTS and the chains reachable from them."
  [cfg items roots]
  (let [by-id (into {} (map (juxt :id identity)) items)
        cfg (assoc cfg :items-by-id by-id
                   :item-id-by-clusion
                   (into {} (map (fn [id] [(:id (inventory/item-record id)) id]))
                         (keys by-id)))]
    (loop [todo (vec (distinct (filter by-id roots))) seen #{} successors {}]
      (if-let [id (first todo)]
        (if (seen id)
          (recur (subvec todo 1) seen successors)
          (let [ids (read-successors cfg (by-id id))]
            (recur (into (subvec todo 1) (filter by-id ids))
                   (conj seen id) (assoc successors id ids))))
        (mapv (fn [item] (assoc item :successors (get successors (:id item) []))) items)))))

(defn resolve-tag
  "Follow at most eight explicit SUPERSEDED successors. Named
  occurrences never call this resolver. Cycles/overlong chains keep the tag
  and emit a notice rather than inventing a successor."
  [by-id tag]
  (loop [id tag path []]
    (let [successors (:successors (by-id id))
          successor (first successors)]
      (cond
        (some #{id} path) {:item tag :notice {:item tag :reason :supersession-cycle :path (conj path id)}}
        (> (count successors) 1) {:item tag :notice {:item id :reason :supersession-ambiguous}}
        (nil? successor) {:item id :path (conj path id)}
        (>= (count path) 8) {:item tag :notice {:item tag :reason :supersession-limit :path (conj path id)}}
        :else (recur successor (conj path id))))))

(defn focus-window
  "Pure core. named/reply-named contain only unquoted occurrences. Unknown
  tags are reported, never invented as open items. Window is (start, until].
  A pending turn (reply not landed) with no named items and a mission tag is
  credited to that mission through the same resolve-tag path as an answered
  turn, but every such pending turn from one (seat, session, mission) counts
  as ONE turn (:turn-count 1, :most-recent the latest of the group), so an
  autorunner session's unanswered prompts cannot dominate the window.
  Answered turns are counted exactly as before. Turns whose mission tag was
  joined from a durable clock decision (:mission-from :clock) are counted by
  :turn-kinds :clock-joined; the join itself happens in operator-focus."
  [{:keys [until window-hours items turns needs pins notices needs-members
           needs-expected]
    :or {window-hours 6}}]
  (let [ts (filter #(in-window? until window-hours (:created-at %)) turns)
        by-id (into {} (map (juxt :id identity)) items)
        pending-tagged? (fn [t] (and (:pending-reason t) (empty? (:named t))
                                     (seq (:mission-id t))))
        pending-groups (vals (group-by (juxt :seat :session :mission-id)
                                       (filter pending-tagged? ts)))
        pending-representatives (set (map (fn [xs] (apply max-key #(millis (:created-at %)) xs))
                                          pending-groups))
        credited (concat (remove pending-tagged? ts) pending-representatives)
        resolved (into {} (for [t credited :when (and (empty? (:named t)) (seq (:mission-id t)))]
                            [(:id t) (resolve-tag by-id (:mission-id t))]))
        assignments (for [t credited id (distinct (if (seq (:named t)) (:named t)
                                               (when-let [id (:item (get resolved (:id t)))] [id])))]
                      [id t])
        grouped (group-by first assignments)
        summarize (fn [id]
                    (let [xs (map second (get grouped id))]
                      {:item id :turn-count (count xs) :seats (vec (sort (distinct (map :seat xs))))
                       :most-recent (when (seq xs) (:created-at (apply max-key #(millis (:created-at %)) xs)))}))
        focus (->> (keys grouped) (filter #(= :open (:state (by-id %))))
                   (map summarize)
                   (sort-by (juxt (comp - :turn-count) #(-> % :most-recent millis -) :item)) vec)
        closed (->> items
                    (filter #(and (= :closed (:state %)) (:closed-at %)
                                  (in-window? until window-hours (:closed-at %))))
                    (map #(merge (summarize (:id %)) (select-keys % [:closed-at :closing-commit])))
                    (sort-by :item) vec)
        no-mission (->> ts (filter #(and (not (:pending-reason %)) (empty? (:named %))
                                         (not (seq (:mission-id %)))))
                        (group-by :seat)
                        (map (fn [[seat xs]] {:seat seat :turn-count (count xs)})) (sort-by :seat) vec)
        relations (hou/focus-rule :mission-and-named
                                  {:operator-items (map :item focus) :reply-items (mapcat :reply-named ts)
                                   :needs needs :associated-radius 1})
        pin (vec (sort-by first (distinct (concat pins (mapcat :pin ts)))))
        header-ids (vec (distinct (mapcat :header-ids ts)))
        unknown (for [id (sort (remove by-id (keys grouped)))] {:item id :reason :unknown-item})
        inactive (for [id (sort (keys grouped))
                       :when (and (= :closed (:state (by-id id)))
                                  (not (some #(= id (:item %)) closed)))]
                   (merge (summarize id) {:reason :not-open :status-class (:status-class (by-id id))}))]
    {:report {:until (str until) :window-hours window-hours :turns (count ts)
              :turn-kinds {:headered (count (filter #(and (:header-id %) (seq (:named %))) ts))
                           :pending (count (filter :pending-reason ts))
                           :pending-mission-tag-sessions (count pending-groups)
                           :clock-joined (count (filter :mission-from ts))
                           :mission-tag (count (filter #(and (not (:pending-reason %))
                                                            (empty? (:named %)) (seq (:mission-id %))) ts))
                           :no-mission (count (filter #(and (not (:pending-reason %))
                                                           (empty? (:named %)) (not (seq (:mission-id %)))) ts))}
              :focus focus :just-closed closed :no-mission no-mission
              :associated (mapv first (filter #(= :associated (second %)) relations))
              :notices (vec (concat notices (keep :notice (vals resolved)) unknown inactive))}
     :focus-input {:relations (into {} relations) :evidence-pin pin :header-ids header-ids
                   :needs-members (vec needs-members)
                   :needs-expected (vec needs-expected)}}))

(def status-line #"(?i)^\s*(?:[-*]\s*)?(?:#+\s*)?(?:\*\*)?Status:?(?:\*\*)?\s*:?\s*(.+)$")

(defn closing-change
  "Compare the first status line (the registry's grammar) in full before/after
  versions. DONE/COMPLETE count as completed, as in the Giraffe adapter.
  Later edits of an already closed status sentence do not reset closure time."
  [before after]
  (let [group (fn [text] (some->> (str/split-lines text)
                                 (keep #(second (re-matches status-line %))) first
                                 missions/status->group))
        closed? #(contains? #{:completed :cancelled} (group %))]
    (and (closed? after) (not (closed? before)))))

(defn- git [root & args]
  (let [r (apply shell/sh "git" "-C" root args)]
    (when-not (zero? (:exit r)) (throw (ex-info "closure history unavailable" {:root root :args args})))
    (:out r)))

(defn- version-text [root revision path]
  (let [r (shell/sh "git" "-C" root "show" (str revision ":" path))]
    (cond (zero? (:exit r)) (:out r)
          (or (str/includes? (:err r) "does not exist in")
              (str/includes? (:err r) "exists on disk, but not in")
              (str/includes? (:err r) "invalid object name")) ""
          :else (throw (ex-info "git version unavailable" {:root root :revision revision :path path})))))

(defn with-closures
  "Git committer timestamps of status transitions within the requested window.
  First find changed paths per repository, then inspect only closed candidates.
  No mtime/date-in-prose inference. Uncommitted closures have no commit time."
  [items until hours]
  (let [start (str (Instant/ofEpochMilli (- (millis until) (* hours 3600000))))
        roots (group-by #(first (str/split (:path %) #"/holes/")) items)
        closures
        (into {}
              (mapcat
               (fn [[root rows]]
                 (let [changed (set (str/split-lines
                                     (git root "log" (str "--since=" start) (str "--until=" until)
                                          "--format=" "--name-only" "--" "holes")))]
                   (for [{:keys [id path state]} rows
                         :let [relative (subs path (inc (count root)))]
                         :when (and (= :closed state) (contains? changed relative))
                         :let [history (git root "log" (str "--since=" start) (str "--until=" until)
                                            "--format=%H %cI" "--" relative)
                               hit (some (fn [line]
                                           (let [[sha at] (str/split line #" ")]
                                             (when (closing-change (version-text root (str sha "^") relative)
                                                                   (version-text root sha relative))
                                               {:closed-at at :closing-commit sha})))
                                         (remove str/blank? (str/split-lines history)))]]
                     [id hit]))) roots))]
    (mapv #(merge % (get closures (:id %))) items)))

(defn read-turn-focus
  "Read the stored Hou focus projection used by mission-tag fallback. Public so
  QA can explain the same decision without recreating header semantics."
  [cfg {:keys [id record]}]
  (let [record (assoc record :id id)
        result (hou-store/headers-for-turn cfg record)
        header (last (:headers result))
        base {:id id :seat (or (:agent_id record) "unknown-seat") :created-at (:created_at record)
              :mission-id (:mission_id record)
              :pin [[(str "turn/" id) (digest/canonical-digest record)]]}]
    (if header
      {:turn (assoc base
                    :session (:session_id record)
                    :header-id (:id header)
                    :header-ids (mapv :id (:headers result))
                    :named (->> (get-in header [:asserted-content :hou/relations])
                                (keep (fn [[item relation]] (when (= :focus relation) item))) distinct vec)
                    :reply-named []
                    :pin (into (:pin base) (map (fn [h] [(:id h) (digest/canonical-digest h)])
                                                (:headers result))))}
      {:turn (assoc base :session (:session_id record)
                    :named [] :reply-named [] :pending-reason (:pending result))
       :notice {:turn id :reason :pending :detail (:pending result)}})))

(defn- clock-decision-rows
  "Durable clock-decision evidence rows for SEAT (and SESSION when non-nil)
  from futon1b's evidence API, paged through its cursor protocol (entries
  ascend; :next-cursor is the server's authoritative continuation). A page
  budget of 8 (8000 rows) bounds the read; exhausting it refuses with a typed
  :clocks-unavailable rather than silently truncating."
  [evidence-url seat session]
  (letfn [(page [cursor]
            (let [url (str (str/replace evidence-url #"/$" "")
                           "/api/alpha/evidence?author="
                           (URLEncoder/encode (str seat) "UTF-8")
                           "&tags=clock-decision&limit=1000"
                           (when (seq (str session))
                             (str "&session-id=" (URLEncoder/encode (str session) "UTF-8")))
                           (when cursor
                             (str "&cursor-at=" (URLEncoder/encode (str (:at cursor)) "UTF-8")
                                  "&cursor-id=" (URLEncoder/encode (str (:id cursor)) "UTF-8"))))
                  request (-> (HttpRequest/newBuilder (URI/create url))
                              (.timeout (Duration/ofSeconds 30))
                              (.header "Accept" "application/edn") .GET .build)
                  response (.send ^HttpClient clock-client request
                                  (HttpResponse$BodyHandlers/ofString))]
              (when-not (= 200 (.statusCode response))
                (throw (ex-info "clock decisions unreadable"
                                {:reason :clocks-unavailable
                                 :status (.statusCode response) :seat seat})))
              (edn/read-string (.body ^String response))))
          (all-pages []
            (loop [cursor nil requests 0 entries []]
              (let [body (page cursor)
                    entries' (into entries (:entries body))]
                (cond
                  (:next-cursor body)
                  (if (>= (inc requests) 8)
                    (throw (ex-info "clock decisions page budget exhausted"
                                    {:reason :clocks-unavailable :seat seat :requests requests}))
                    (recur (:next-cursor body) (inc requests) entries'))

                  (not (vector? (:entries body)))
                  (throw (ex-info "clock decisions malformed response"
                                  {:reason :clocks-unavailable :seat seat}))

                  :else entries'))))]
    (all-pages)))

(defn read-durable-clocks
  "Default clock source for the report: futon1b's durable clock decisions
  (evidence tagged :clock-decision, appended by futon3c.agency.clock-decision
  at turn admission and on Claude edit activity; the JVM atom in
  clock-store.clj is only the projection). SEATS is a collection of
  [seat session] pairs. Returns {[seat session] decisions} with each decision
  {:at decided-at :mission-id :status}, ascending by :at, filtered to the
  exact session (nil session matches rows carrying no session-id)."
  [evidence-url seats]
  (into {}
        (map (fn [[seat session :as k]]
               [k (->> (clock-decision-rows evidence-url seat session)
                       (keep (fn [e]
                               (let [b (:evidence/body e)]
                                 (when (and (= (str seat) (str (:agent-id b)))
                                            (= session (:session-id b))
                                            (:decided-at b))
                                   {:at (:decided-at b)
                                    ;; A clock is on a mission, an excursion (tickets
                                    ;; are filed under :excursion-id too) or a campaign.
                                    :mission-id (some #(get-in b [:clock %])
                                                      [:mission-id :excursion-id :campaign-id])
                                    :status (:status b)}))))
                       (sort-by :at)
                       vec)]))
        seats))

(defn- clock-joined-turn
  "Join the target of the latest durable decision AT OR BEFORE the turn.
  That decision alone decides: if it is an unclocking, or carries no target,
  the turn is not joined (an older clock must not be revived past it).
  Turns with named items or an existing mission tag are returned unchanged."
  [turn clocks]
  (if (or (seq (:named turn)) (seq (:mission-id turn)))
    turn
    (let [decisions (get clocks [(:seat turn) (:session turn)])
          picked (last (filter #(<= (millis (:at %)) (millis (:created-at turn)))
                               decisions))]
      (if (seq (:mission-id picked))
        (assoc turn :mission-id (:mission-id picked) :mission-from :clock)
        turn))))

(defn operator-focus
  ([opts] (operator-focus (hou-store/default-config) opts))
  ([cfg {:keys [until window-hours] :or {window-hours 6} :as opts}]
   (let [raw-items (with-closures (inventory/current-items cfg) until window-hours)
         records (filter #(and (= "operator" (get-in % [:record :origin]))
                               (in-window? until window-hours (get-in % [:record :created_at])))
                         (turns/list-records (:turn-store cfg) :limit Long/MAX_VALUE))
         items (with-gcc-successors cfg raw-items
                                    (keep #(get-in % [:record :mission_id]) records))
         ;; This read-only report recognizes the current census, including IDs
         ;; not yet published as clusions. It writes no dangling references.
         cfg (assoc cfg :item-ids (mapv :id items))
         read (mapv #(read-turn-focus cfg %) records)
         seats (distinct (keep (fn [t] (when (and (empty? (:named t))
                                                  (not (seq (:mission-id t))))
                                        [(:seat t) (:session t)]))
                               (keep :turn read)))
         clock-read (try (let [reader (or (:read-clocks cfg)
                                          (fn [s] (read-durable-clocks
                                                    (or (:evidence-url cfg) "http://localhost:7073") s)))
                             result (reader seats)]
                           (if (map? result) {:clocks result}
                               {:notice {:reason :clocks-unavailable :detail :not-a-map}}))
                 (catch Exception e
                   {:notice {:reason :clocks-unavailable
                             :detail (str (.getName (class e)) ": " (.getMessage e))}}))
         read (if-let [clocks (:clocks clock-read)]
                (mapv (fn [{:keys [turn] :as row}]
                        (if turn (assoc row :turn (clock-joined-turn turn clocks)) row))
                      read)
                read)
         nd (try {:data ((or (:read-needs cfg) giraffe-needs/read-needs-gcc) cfg)}
                 (catch Exception e {:notice {:reason :needs-unavailable :detail (:reason (ex-data e))}}))
         data (:data nd)
         pins (concat (map (fn [{:keys [id record]}] [(str "turn/" id) (digest/canonical-digest (assoc record :id id))]) records)
                      (map #(vector (str "item/" (:id %)) (digest/canonical-digest %)) items)
                      (map #(vector (:id %) (digest/canonical-digest %))
                           (concat (:basis-records data) (map :record (:readings data)))))]
     (focus-window (merge opts {:items items :turns (keep :turn read)
                               :needs (mapcat :needs (:readings data)) :pins pins
                               :needs-members (mapv #(str/replace (get-in % [:record :id])
                                                                  #"^giraffe-reading/" "")
                                                    (:readings data))
                               :needs-expected (:expected-members data)
                               :notices (concat (keep :notice read) (when (:notice clock-read) [(:notice clock-read)])
                                                (when (:notice nd) [(:notice nd)]))})))))

(defn -main [& [until]]
  (try (prn (operator-focus {:until (or until (str (Instant/now))) :window-hours 6}))
       (finally (shutdown-agents))))
