(ns futon3c.live-efe-map
  "Read-only live EFE-map projection for M-live-efe-map VERIFY.

   This namespace joins already-existing live surfaces: agent registry,
   invoke jobs, durable clock-lineage, wm-tick evidence, and the static
   June-12 EFE coordinate set. It never writes substrate state and never
   feeds agent selection."
  (:require [cheshire.core :as json]
            [clj-http.client :as http]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [futon3c.agency.clock-lineage :as clock-lineage]
            [futon3c.agency.clock-store :as clock-store]
            [futon3c.evidence.store :as estore]
            [futon3c.social.coordination-ledger :as coordination-ledger])
  (:import [java.time Instant]))

(def ^:private code-root
  (or (System/getenv "FUTON_CODE_ROOT") "/home/joe/code"))

(def ^:private coord-path
  "/home/joe/code/futon6/data/mission-carpet-pos-embed.json")

(def ^:private bge-path
  "/home/joe/code/futon3a/resources/notions/bge_mission_embeddings.json")

(def ^:private capability-zones-path
  "/home/joe/code/futon3c/resources/capability_zones/live-map-pca3-v1.json")

(def ^:private coordinate-variant "embed")

(def ^:private substrate-url
  (or (System/getenv "FUTON_SUBSTRATE_URL")
      (System/getenv "FUTON1B_URL")
      "http://localhost:7073"))

(def ^:private placement-weights
  {:scope-edge 3.0
   :explicit-ref 2.0
   :clock-or-coordination 2.0
   :bge-knn 1.0
   :doc-mention 1.0
   :tau 0.45
   :active-terms [:explicit-ref :bge-knn]
   :provenance "arbitrary-starting-values; tune under VERIFY. v1 computes only :active-terms; scope-edge/clock-or-coordination/doc-mention are declared for the D2 formula but not yet wired."})

(defn- now-ms [] (System/currentTimeMillis))

(defn- instant-ms
  [x]
  (cond
    (integer? x) (long x)
    (number? x) (long x)
    (instance? Instant x) (.toEpochMilli ^Instant x)
    (string? x) (try
                  (.toEpochMilli (Instant/parse x))
                  (catch Exception _ nil))
    :else nil))

(defn- coordination-edge-row
  [now edge]
  (let [at (or (instant-ms (:at edge)) now)]
    {:from (:from edge)
     :to (:to edge)
     :at at
     :age-ms (max 0 (- now at))
     :kind (some-> (:kind edge) name)}))

(defn- recent-coordination
  []
  (try
    (let [now (now-ms)
          edges (->> (coordination-ledger/recent-mesh-edges 50)
                     (keep (fn [edge]
                             (when (and (:from edge) (:to edge))
                               (coordination-edge-row now edge))))
                     vec)]
      {:count (count edges)
       :items edges})
    (catch Throwable _
      {:count 0
       :items []})))

(defn- read-json
  [path]
  (try
    (when (.exists (io/file path))
      (json/parse-string (slurp path) false))
    (catch Exception _ nil)))

;; The coordinate set and BGE embeddings are multi-MB JSON files; parsing them
;; per request made the endpoint ~2s. Cache on file mtime so a re-embed is
;; picked up on the next request without a reload.
(def ^:private file-cache (atom {}))

(defn- read-json-cached
  [path]
  (let [f (io/file path)
        mtime (.lastModified f)
        cached (get @file-cache path)]
    (if (and cached (= (:mtime cached) mtime))
      (:value cached)
      (let [v (read-json path)]
        (swap! file-cache assoc path {:mtime mtime :value v})
        v))))

(defn- coordinate-map
  []
  (or (read-json-cached coord-path) {}))

(defn- bge-records
  []
  (let [raw (read-json-cached bge-path)]
    (cond
      (vector? raw) raw
      (map? raw) (or (get raw "records") [])
      :else [])))

(defn- capability-zones
  []
  (or (read-json-cached capability-zones-path)
      {"schema" "capability-zones-live-map.v1"
       "available" false
       "items" []
       "legend" []}))

(defn- mission-docs
  []
  (let [root (io/file code-root)]
    (if-not (.exists root)
      []
      (->> (.listFiles root)
           (filter #(.isDirectory ^java.io.File %))
           (filter #(str/starts-with? (.getName ^java.io.File %) "futon"))
           (mapcat file-seq)
           (filter #(.isFile ^java.io.File %))
           (filter #(re-matches #"M-[^/]+\.md" (.getName ^java.io.File %)))
           (filter #(str/includes? (.getPath ^java.io.File %) "/holes/"))
           (remove #(str/includes? (.getPath ^java.io.File %) "/.git/"))
           vec))))

;; The doc index walks every futon* repo; cache it for 60s — mission docs
;; appear at human cadence, the map polls at machine cadence.
(def ^:private doc-index-cache (atom nil))
(def ^:private excursion-index-cache (atom nil))

(defn- endpoint->mission-id [endpoint]
  (when-let [[_ stem] (re-matches #"[^/]+/mission/(.+)" (str endpoint))]
    (str "M-" stem)))

(defn- fetch-excursion-index []
  (try
    (let [resp (http/get (str substrate-url "/api/alpha/hyperedges")
                         {:query-params {:type "code/v05/excursion-doc"
                                         ;; The substrate endpoint currently returns an empty
                                         ;; page above its 1000-row cap rather than a refusal.
                                         :limit 1000 :include-total false
                                         :fields "hx/props"}
                          :headers {"Accept" "application/json"}
                          :throw-exceptions false :socket-timeout 10000 :connection-timeout 3000})]
      (when (= 200 (:status resp))
        (into {}
              (keep (fn [edge]
                      (let [props (get edge "hx/props")
                            id (get props "excursion/id")]
                        (when (seq id)
                          [(str "E-" id)
                           {:scope-kind :excursion
                            :parent-mission (endpoint->mission-id (get props "excursion/parent-mission"))
                            :status (get props "excursion/status")
                            :title (get props "excursion/title")
                            :source :substrate-2}]))))
              (get (json/parse-string (:body resp)) "hyperedges"))))
    (catch Exception _ nil)))

(defn- excursion-index []
  (let [{:keys [at value]} @excursion-index-cache
        now (now-ms)]
    (if (and value (< (- now (long at)) 60000))
      value
      (let [value (or (fetch-excursion-index) {})]
        (reset! excursion-index-cache {:at now :value value})
        value))))

(defn- mission-doc-index
  []
  (let [{:keys [at value]} @doc-index-cache
        now (now-ms)]
    (if (and value (< (- now (long at)) 60000))
      value
      (let [v (into {}
                    (map (fn [^java.io.File f]
                           [(str/replace (.getName f) #"\.md$" "") f]))
                    (mission-docs))]
        (reset! doc-index-cache {:at now :value v})
        v))))

(defn- mission-refs
  [text]
  (->> (re-seq #"M-[A-Za-z0-9][A-Za-z0-9-]*" (or text ""))
       distinct
       vec))

(defn- explicit-ref-anchors
  [mission-id positions doc-index]
  (when-let [^java.io.File f (get doc-index mission-id)]
    (let [text (slurp f)]
      (->> (mission-refs text)
           (remove #{mission-id})
           (filter #(contains? positions %))
           distinct
           (mapv (fn [anchor]
                   {:mission-id anchor
                    :weight (:explicit-ref placement-weights)
                    :reason :explicit-ref
                    :position (get positions anchor)}))))))

(defn- cosine
  [a b]
  (let [dot (reduce + (map * a b))
        na (Math/sqrt (double (reduce + (map #(* % %) a))))
        nb (Math/sqrt (double (reduce + (map #(* % %) b))))]
    (if (or (zero? na) (zero? nb)) 0.0 (/ dot (* na nb)))))

(defn- native-bge-anchors
  [mission-id positions]
  (let [records (bge-records)
        by-id (into {} (keep (fn [r]
                               (when-let [b (get r "basename")]
                                 [b r])))
                    records)]
    (when-let [target (get-in by-id [mission-id "vector"])]
      (->> records
           (keep (fn [r]
                   (let [anchor (get r "basename")]
                     (when (and anchor
                                (not= anchor mission-id)
                                (contains? positions anchor)
                                (vector? (get r "vector")))
                       (let [c (cosine target (get r "vector"))
                             w (max 0.0 (- c (:tau placement-weights)))]
                         (when (pos? w)
                           {:mission-id anchor
                           :weight w
                            :reason :native-bge-knn
                            :cosine c
                            :position (get positions anchor)}))))))
           (sort-by (comp - :weight))
           (take 6)
           vec))))

(defn- frontier-shelf-position
  [mission-id]
  (let [slot (mod (Math/abs (hash mission-id)) 20)
        row (mod (quot (Math/abs (hash mission-id)) 20) 3)]
    [(double (+ 120 (* slot 170)))
     (double (+ 3430 (* row 48)))]))

(defn- weighted-centroid
  [anchors]
  (let [total (double (reduce + (map :weight anchors)))]
    (when (pos? total)
      [(double (/ (reduce + (map (fn [{:keys [weight position]}]
                                   (* weight (first position)))
                                 anchors))
                  total))
       (double (/ (reduce + (map (fn [{:keys [weight position]}]
                                   (* weight (second position)))
                                 anchors))
                  total))])))

(defn- placement
  [mission-id positions doc-index excursions]
  (cond
    (str/blank? (str mission-id))
    nil

    (contains? positions mission-id)
    (let [[x y] (get positions mission-id)]
      {:mission-id mission-id
       :x x
       :y y
       :placement :embedded
       :method :embedded
       :anchors []
       :anchor-depth 0
       :confidence 1.0
       :as-of (now-ms)
       :source-coordinate-set coord-path})

    (and (str/starts-with? mission-id "E-")
         (get-in excursions [mission-id :parent-mission])
         (contains? positions (get-in excursions [mission-id :parent-mission])))
    (let [parent (get-in excursions [mission-id :parent-mission])
          [px py] (get positions parent)
          angle (* 2 Math/PI (/ (mod (Math/abs (hash mission-id)) 32) 32.0))
          radius 42.0]
      {:mission-id mission-id
       :x (+ (double px) (* radius (Math/cos angle)))
       :y (+ (double py) (* radius (Math/sin angle)))
       :placement :approximate
       :method :substrate-parent
       :anchors [{:mission-id parent :weight 1.0 :reason :excursion-parent}]
       :anchor-depth 1
       :confidence 0.95
       :scope-kind :excursion
       :parent-mission parent
       :as-of (now-ms)
       :source-coordinate-set coord-path})

    :else
    (let [ref-anchors (explicit-ref-anchors mission-id positions doc-index)
          bge-anchors (when (empty? ref-anchors)
                        (native-bge-anchors mission-id positions))
          anchors (vec (or (seq ref-anchors) bge-anchors []))]
      (if-let [[x y] (weighted-centroid anchors)]
        {:mission-id mission-id
         :x x
         :y y
         :placement :approximate
         :method (if (seq ref-anchors) :relational-centroid :native-bge-knn)
         :anchors (mapv #(dissoc % :position) anchors)
         :anchor-depth 1
         :confidence (min 0.85 (+ 0.35 (* 0.08 (count anchors))))
         :as-of (now-ms)
         :source-coordinate-set coord-path
         :weights placement-weights}
        (let [[x y] (frontier-shelf-position mission-id)]
          {:mission-id mission-id
           :x x
           :y y
           :placement :frontier-shelf
           :method :unanchored-frontier
           :anchors []
           :anchor-depth nil
           :confidence 0.0
           :as-of (now-ms)
           :source-coordinate-set coord-path
           :weights placement-weights})))))

(defn- durable-clock-by-agent
  []
  (let [rows (get (clock-lineage/reconstitute {:limit 200}) :missions [])]
    (reduce (fn [acc row]
              (reduce (fn [m agent]
                        (update m agent
                                (fn [old]
                                  (if (or (nil? old)
                                          (> (long (:last-clock-ms row 0))
                                             (long (:last-clock-ms old 0))))
                                    row
                                    old))))
                      acc
                      (:agents row)))
            {}
            rows)))

(defn- job-by-agent
  [jobs]
  (reduce (fn [acc job]
            (assoc acc (:agent-id job) job))
          {}
          jobs))

(defn- active-this-epoch?
  "Warrant: turn-c12-saucers F3-diagnose-the-false-attachment agent/state-is-hypothesis —
   presence is a witnessed hypothesis about current state, so 'attached' requires an
   agent alive this server epoch (same predicate ship-position already uses for its
   contributors): status invoking/idle, not merely restored."
  [status]
  (contains? #{"invoking" "idle" :invoking :idle} status))

(defn- agent-row
  [positions doc-index excursions jobs-by-agent durable-by-agent [agent-id info]]
  (let [session-id (:session-id info)
        durable (get durable-by-agent agent-id)
        live-clock (:clock (clock-store/current-state agent-id session-id))
        live-mission (or (:excursion-id live-clock)
                         (:mission-id live-clock)
                         (:campaign-id live-clock))
        durable-mission (:target durable)
        active? (active-this-epoch? (:status info))
        ;; Warrant: turn-c12-saucers F5-prune-the-inactive code-coherence/dead-code-hygiene,
        ;; hygiene/exempt-the-in-use — non-active roster entries are pruned from the
        ;; mission attachment list so the display points only at active paths; active
        ;; agents are exempt from the pruning by structural fact (alive this epoch),
        ;; decided before and independent of any scoring of their attachment.
        ;; Warrant: turn-c12-saucers HOLE-1 [196,368] — a family-wide enumeration of
        ;; attachments ('from codex-1 onwards') is a fallback rendering, not per-agent
        ;; witnessed presence; the pruned attachment is not deleted but downgraded to
        ;; a recorded hypothesis under :attachment so it stays distinguishable.
        mission-id (when active? (or live-mission durable-mission))
        place (placement mission-id positions doc-index excursions)
        job (get jobs-by-agent agent-id)]
    {:agent-id agent-id
     :type (:type info)
     :status (:status info)
     :session-id session-id
     :mission-id mission-id
     :attachment (if active?
                   ;; Warrant: turn-c12-saucers F2-confirm-the-true-attachment
                   ;; corps/working-where-others-can-see — the witnessed case (live
                   ;; clock on an active agent, e.g. claude saucers on M-wm-wiring)
                   ;; is affirmed unchanged and now says so explicitly.
                   {:witnessed (boolean live-mission)
                    :basis (cond
                             live-mission :live-clock-store
                             durable-mission :durable-clock-lineage
                             :else :none)}
                   {:witnessed false
                    :pruned true
                    :pruned-mission-id (or live-mission durable-mission)
                    :reason :agent-not-active-this-server-epoch})
     :clock-source (cond
                     live-mission :live-clock-store
                     durable :durable-clock-lineage
                     :else nil)
     :last-active (:last-active info)
     :invoke-activity (:invoke-activity info)
     :job-state (:state job)
     :running-job-id (when (#{"running" "queued"} (str (:state job)))
                       (:job-id job))
     :placement place}))

(defn- wm-ticks
  [evidence-store limit]
  (try
    (->> (estore/query* evidence-store
                        {:query/author "war-machine"
                         :query/tags [:wm-tick]
                         :query/limit limit
                         :query/include-ephemeral? true})
         (take limit)
         vec)
    (catch Exception _ [])))

(defn- wm-row
  [positions doc-index excursions entry]
  (let [body (:evidence/body entry)
        enacted (:enacted body)
        target (:target body)]
    {:evidence-id (:evidence/id entry)
     :at (:evidence/at entry)
     :body-at (:at body)
     :decision (:decision body)
     :mode (:mode body)
     :trigger (:trigger body)
     :G (:G body)
     :expected-G (:expected-G body)
     :realized-G (:realized-G body)
     :gates (:gates body)
     :candidates (:candidates body)
     :enacted {:mission-id enacted
               :placement (placement enacted positions doc-index excursions)}
     :target {:mission-id target
              :placement (placement target positions doc-index excursions)}}))

(defn- ship-position
  "Joe's rocket (operator decision 2026-07-04, resolving T3/C2): not a cursor
   stream — the unweighted centroid of ACTIVE sessions' map positions. Active =
   status invoking/idle (alive this server epoch, not merely restored) with an
   :embedded or :approximate placement; frontier-shelf coordinates are synthetic
   and excluded. No live contributors -> nil (the rocket is honestly absent)."
  [agents]
  (let [contributing (->> agents
                          (filter #(contains? #{"invoking" "idle" :invoking :idle}
                                              (:status %)))
                          (filter #(contains? #{:embedded :approximate}
                                              (get-in % [:placement :placement]))))]
    (when (seq contributing)
      (let [n (count contributing)
            x (/ (reduce + (map #(double (get-in % [:placement :x])) contributing)) n)
            y (/ (reduce + (map #(double (get-in % [:placement :y])) contributing)) n)]
        {:x x
         :y y
         :method :active-session-centroid
         :contributing (mapv (fn [a] {:agent-id (:agent-id a)
                                      :mission-id (:mission-id a)})
                             contributing)
         :session-count n
         :as-of (now-ms)}))))

(defn build-response
  [{:keys [registry invoke-jobs evidence-store wm-limit]
    :or {wm-limit 25}}]
  (let [positions (coordinate-map)
        doc-index (mission-doc-index)
        excursions (excursion-index)
        jobs (vec (or invoke-jobs []))
        jobs-by-agent (job-by-agent jobs)
        durable-by-agent (durable-clock-by-agent)
        agents-map (:agents registry)
        agents (->> agents-map
                    (mapv (partial agent-row positions doc-index excursions jobs-by-agent durable-by-agent))
                    (sort-by (juxt #(if (:mission-id %) 0 1) :agent-id))
                    vec)
        wm (mapv (partial wm-row positions doc-index excursions)
                 (wm-ticks evidence-store wm-limit))
        frontier (->> (concat (keep :placement agents)
                              (mapcat (fn [row]
                                        [(get-in row [:enacted :placement])
                                         (get-in row [:target :placement])])
                                      wm))
                      (remove nil?)
                      (remove #(= :embedded (:placement %)))
                      (group-by :mission-id)
                      vals
                      (mapv first))]
    {:ok true
     :read-only? true
     :generated-at-ms (now-ms)
     :coordinate-set {:source coord-path
                      :variant coordinate-variant
                      :mission-count (count positions)}
     :scope-index {:source :substrate-2
                   :excursion-count (count excursions)}
     :placement-weights placement-weights
     :agents {:count (count agents)
              :with-placement (count (filter :placement agents))
              :items agents}
     :war-machine {:count (count wm)
                   :items wm}
     :coordination (recent-coordination)
     :capability-zones (capability-zones)
     :ship (ship-position agents)
     :frontier {:count (count frontier)
                :items frontier}}))
