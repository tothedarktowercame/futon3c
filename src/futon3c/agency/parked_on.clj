(ns futon3c.agency.parked-on
  "Durable continuation records for REPL turns — E-repl-continuations INSTANTIATE.

   An agent ends a turn by PARKING it on a join of dispatched dep-ids (the bell/job
   ids it is waiting on). When every dep reaches a terminal state, exactly ONE
   resume fires for the parked agent, carrying the joined results. This is
   autobell-back generalised: autobell-back is the n=1, caller-keyed case; a
   `parked-on` record is the n>=1, dep-keyed case, with a durable payload + a
   runaway budget.

   DESIGN NOTES (from E-repl-continuations §3-§5):
   - Persisted DISK-backed (spit/slurp edn, like `transport/http` invoke-jobs-ledger
     and `agency/turn_queue`), NOT substrate-2 — so it survives pouch teardown with
     ZERO :7071 write. A substrate-2 hyperedge projection for WebArxana visibility is
     a later, optional layer; disk is the source of truth.
   - Atomic single-fire (R1): release decisions ride a `swap-vals!` so exactly the
     thread that flips a record's join to complete fires its resume — double-delivery
     of the same dep is additionally a no-op because the dep's index edge is consumed.
   - Release AND budget-exhaustion RETRACT the record (R2) — no zombie awaiting-forever.
   - `rehydrate!` (R3) reconciles parked records against the recovered ledger on boot.
   - `sweep-deadlines!` (R4) enforces `:deadline-ms` (the liveness backstop) + fires
     due no-dep timer parks.

   The ns is dependency-injected: callers pass `resume!` (fn of a record),
   `ledger-lookup` (dep-id -> {:state :result :result-summary}), and `now-ms`, so the five
   hard cases are unit-testable without the live JVM."
  (:require [clojure.string :as str]
            [futon3c.agency.atomic-file :as atomic-file]
            [futon3c.dev.config :as config]
            [futon3c.agency.promise-record :as promise-record]
            [futon3c.agency.promise-history :as history]
            [futon3c.agency.promise-capture :as capture])
  (:import [java.util UUID]))

(def ^:private default-store "/tmp/futon3c-parked-on.edn")

(defn- store-path [] (or (config/env "FUTON3C_PARKED_ON_PATH") default-store))

;; state = {:records {rid record} :index {dep-id #{rid}}
;;          :coalesced {[agent dep-id] rid | [agent :timer session mode] rid}
;;          :ready-inbox {[agent session] [{:park-id :prompt} ...]}
;;          :leased {park-id {:agent :session :prompt :lease-deadline-ms}}}
;; where :index maps each still-awaited dep-id to the records waiting on it
;; (the reverse join index); :ready-inbox is the per-[agent session] FIFO queue
;; of assembled resume prompts whose join completed, waiting for the repl buffer
;; to poll; :leased holds items that were popped but not yet acked (lease/ack
;; redelivery, E-park-delivery-losses bug 3).
(defonce ^:private !parked (atom nil))

(defn- empty-state []
  {:records {} :index {} :coalesced {} :ready-inbox {} :leased {}
   :history-outbox {}})

;; Default lease duration for a popped ready item (ms). After this without an
;; ACK, the sweep returns the item to the front of its queue for redelivery.
(def ^:private default-lease-ms 90000)

;; Non-terminal invoke-ledger states. Keep this identical to transport/http's
;; durable job lifecycle: `activating` and `overrun` are still live jobs, not
;; completion evidence. Accept keywords as well as strings for recovered/test
;; ledgers.
(def ^:private non-terminal-states
  #{"announced" "accepted" "held" "queued" "activating" "running" "overrun"
    "invoking" "parked"})

(defn- state-name [state]
  (if (or (keyword? state) (symbol? state)) (name state) (str state)))

(defn- terminal-state? [state]
  (and (some? state)
       (not (contains? non-terminal-states (state-name state)))))

(defn- completion-result
  "Return a terminal ledger entry's complete result. The summary is a legacy
   fallback for failed/old records that have no nonblank :result; it must never
   replace a present result because parked delivery suppresses auto-bellback."
  [job]
  (let [result (:result job)]
    (if (or (nil? result)
            (and (string? result) (str/blank? result)))
      (:result-summary job)
      result)))

(defn- load-state []
  (merge (empty-state)
         (dissoc (atomic-file/load-edn-map! :parked (store-path) (empty-state))
                 :just-released)))

(defn- persist! [state]
  (try
    (atomic-file/write! (store-path) (pr-str (dissoc state :just-released)))
    (catch Exception e
      (throw (ex-info "Park state persist failed"
                      {:reason :state-persist-failed :path (store-path)} e))))
  state)

(defn- ensure! []
  (history/capture! :parked
    (fn []
      (when (nil? @!parked)
        (capture/reset-state! :parked !parked (load-state))
        (history/register-pending! (vals (:history-outbox @!parked)))
        (when (seq (:history-outbox @!parked))
          (history/drain! !parked persist!)))
      @!parked)))

(defn clear!
  "Reset the store (tests/dev)."
  []
  (history/capture! :parked (fn []
  (capture/reset-state! :parked !parked (empty-state))
  (persist! (empty-state)))))

(defn snapshot [] (ensure!) (dissoc @!parked :just-released :history-outbox))

(defn- persist-parked-transitions!
  "Stage ready-queue TRANSITIONS in the authoritative park state, persist state
   and outbox together, then schedule the single-writer drain. OLD and ALLOCATOR
   restore both authorities if the atomic replacement fails."
  [old allocator transitions]
  ;; Staging is inside the rollback: a throw in stage! (as the defonce counters
  ;; did at the P2c-2-1 reload) must not leave in-memory state changed but
  ;; unpersisted.
  (let [eids (atom [])]
    (try
      (doseq [[type rec now-ms details] transitions]
        (swap! eids conj (history/stage! !parked type rec now-ms details)))
      (persist! @!parked)
      (catch Throwable e
        (reset! !parked old)
        (history/release-reservations! @eids)
        (history/restore-allocator! allocator)
        (capture/drain!)
        (throw e)))
    (when history/*after-outbox-persist* (history/*after-outbox-persist*))
    (history/drain! !parked persist!)
    @!parked))

;; ---------------------------------------------------------------------------;;
;; Ready-inbox + lease/ack (E-park-delivery-losses bugs 2-3)
;;
;; The ready-inbox is part of the DURABLE state (survives JVM restart). A popped
;; item becomes LEASED (not consumed) until the repl buffer ACKs it; expired
;; unacked leases are returned to the FRONT of their queue by sweep-leased!.
;; ---------------------------------------------------------------------------;;

(defn ready-push!
  "Push an assembled resume prompt for [AGENT SESSION] into the durable
   ready-inbox (FIFO). Called when a buffer-surfaced park's join completes."
  ([agent session park-id prompt]
   (history/capture! :parked
     (fn [] (ready-push! agent session park-id prompt :within-turn))))
  ([agent session park-id prompt mode]
   (ready-push! agent session park-id prompt mode nil))
  ([agent session park-id prompt mode arrived]
   (history/capture! :parked
     (fn []
       (ensure!)
       (let [old @!parked
             allocator (history/allocator-snapshot)]
         (capture/swap-state!
          :parked !parked
          (fn [st]
            (let [already-queued? (some #(= park-id (:park-id %))
                                        (mapcat identity (vals (:ready-inbox st))))
                  already-leased? (contains? (:leased st) park-id)]
              (if (or already-queued? already-leased?)
                st
                (let [k [(str agent) (str session)]
                      item (cond-> {:park-id park-id :prompt prompt
                                    :mode (or mode :within-turn)}
                             (seq arrived) (assoc :arrived arrived))]
                  (update-in st [:ready-inbox k] (fnil conj []) item))))))
         (if (= old @!parked)
           @!parked
           (persist-parked-transitions!
            old allocator
            [[:promise/ready-enqueued
              {:id park-id :agent (str agent) :session (str session)
               :prompt prompt :mode mode}
              (System/currentTimeMillis) {}]])))))))

(defn- ready-key [agent session] [(str agent) (str session)])

(defn ready-lease-one!
  "Atomically pop ONE ready item for [AGENT SESSION] from the FRONT of its FIFO
   queue and mark it LEASED with an absolute lease-deadline (now + lease-ms).
   Returns the leased item {:park-id :prompt :lease-deadline-ms} or nil if the
   queue is empty. The item stays in :leased until ready-ack! confirms delivery
   (sweep-leased! returns expired unacked leases for redelivery)."
  ([agent session]
  (history/capture! :parked (fn [] (ready-lease-one! agent session (System/currentTimeMillis) default-lease-ms))))
  ([agent session now-ms lease-ms]
  (history/capture! :parked (fn []
   (ensure!)
   (let [k (ready-key agent session)
         old @!parked
         allocator (history/allocator-snapshot)
         leased-item (atom nil)]
     (capture/swap-state! :parked !parked
            (fn [st]
              (let [items (get-in st [:ready-inbox k])]
                (if (seq items)
                  (let [item (first items)
                        deadline (+ now-ms lease-ms)
                        leased-entry (assoc item :agent (str agent) :session (str session)
                                            :mode (or (:mode item) :within-turn)
                                            :lease-deadline-ms deadline)]
                    (reset! leased-item (assoc (dissoc item :arrived) :lease-deadline-ms deadline))
                    (-> st
                        (assoc-in [:leased (:park-id item)] leased-entry)
                        (assoc-in [:ready-inbox k] (subvec items 1))))
                  st))))
     (when-let [item @leased-item]
       (persist-parked-transitions!
        old allocator
        [[:promise/ready-leased
          (assoc item :id (:park-id item) :agent (str agent) :session (str session))
          now-ms {}]]))
     @leased-item)))))

(defn ready-ack!
  "Confirm delivery of a leased ready item (clear its lease). Returns true if the
   item was found and cleared, false if unknown (already acked or expired+requeued)."
  [park-id]
  (history/capture! :parked (fn []
  (ensure!)
  (let [old @!parked
        allocator (history/allocator-snapshot)
        found? (atom false)
        prior (get-in @!parked [:leased park-id])]
    (capture/swap-state! :parked !parked
           (fn [st]
             (if (contains? (:leased st) park-id)
               (do (reset! found? true)
                   (-> st
                       (update :leased dissoc park-id)
                       (update :coalesced
                               (fn [entries]
                                 (into {} (remove (fn [[_ rid]]
                                                    (= park-id rid)))
                                       entries)))))
               st)))
    (when @found?
      (persist-parked-transitions!
       old allocator
       [[:promise/ready-acked (assoc prior :id park-id) (System/currentTimeMillis) {}]]))
    @found?))))

(defn sweep-leased!
  "Return expired unacked leases to the FRONT of their ready-inbox queue for
   redelivery. ON-EXPIRE (optional) is called per expired item for observability.
   Returns {:requeued [park-id ...]}."
  ([{:keys [now-ms on-expire] :or {now-ms (System/currentTimeMillis)}}]
  (history/capture! :parked (fn []
   (ensure!)
   (let [old @!parked
         allocator (history/allocator-snapshot)
         expired (atom [])
         prior (:leased @!parked)]
     (capture/swap-state! :parked !parked
            (fn [st]
              (let [expired-entries (for [[_pid entry] (:leased st)
                                          :when (>= now-ms (:lease-deadline-ms entry))]
                                      entry)]
                (when (seq expired-entries)
                  (reset! expired (mapv :park-id expired-entries)))
                (as-> st s
                  ;; Process in REVERSE so the first-expired item ends up at the
                  ;; FRONT of the queue (FIFO redelivery: pk-1 leased before pk-2,
                  ;; so pk-1 should be redelivered first).
                  (reduce (fn [s' entry]
                            (let [k [(str (:agent entry)) (str (:session entry))]
                                  item (assoc (select-keys entry [:park-id :prompt :arrived])
                                              :mode (or (:mode entry) :within-turn))]
                              (-> s'
                                  (assoc-in [:ready-inbox k]
                                            (into [item] (get-in s' [:ready-inbox k])))
                                  (update :leased dissoc (:park-id entry)))))
                          s
                          (reverse expired-entries))
                  ;; If any queue became empty, clean up the key.
                  (reduce (fn [s' [_agent _session :as k]]
                            (if (empty? (get-in s' [:ready-inbox k]))
                              (update s' :ready-inbox dissoc k)
                              s'))
                          s
                          (for [e expired-entries] [(:agent e) (:session e)]))))))
     (when (seq @expired)
       (persist-parked-transitions!
        old allocator
        (mapv (fn [pid]
                [:promise/ready-requeued (assoc (get prior pid) :id pid) now-ms
                 {:reason :lease-expired}])
              @expired)))
     (doseq [pid @expired]
       (when on-expire (on-expire pid)))
     {:requeued (vec @expired)})))))

(defn ready-inbox-pending?
  "True when [AGENT SESSION] has ready items OR leased items pending (for the
   more-pending check — a leased resume is still 'coming' until acked)."
  ([agent session] (ready-inbox-pending? agent session nil))
  ([agent session mode]
   (ensure!)
   (let [k (ready-key agent session)
         match-mode? (fn [e] (or (nil? mode)
                                 (= (or (:mode e) :within-turn) mode)))]
     (or (seq (filter match-mode? (get-in @!parked [:ready-inbox k])))
         (some (fn [[_ e]] (and (= (:agent e) (str agent))
                                (= (:session e) (str session))
                                (match-mode? e)))
               (:leased @!parked))))))

;; ---------------------------------------------------------------------------
;; index helpers
;; ---------------------------------------------------------------------------

(defn- index-add [index rid awaiting]
  (reduce (fn [idx dep] (update idx dep (fnil conj #{}) rid)) index awaiting))

(defn- index-disj [index dep rid]
  (let [s (disj (get index dep #{}) rid)]
    (if (empty? s) (dissoc index dep) (assoc index dep s))))

(defn- drop-record
  "Remove record RID and all its remaining index edges (release/expire/exhaust)."
  [state rid]
  (let [rec (get-in state [:records rid])]
    (-> (reduce (fn [st dep] (update st :index index-disj dep rid)) state (:awaiting rec))
        (update :records dissoc rid))))

(defn- forget-record
  "Drop RID and its singleton coalescing key when no delivery will fire."
  [state rid]
  (let [key (get-in state [:records rid :coalesce-key])]
    (cond-> (drop-record state rid)
      key (update :coalesced dissoc key))))

(defn- queued-ready-entry
  [state park-id]
  (some (fn [[key items]]
          (when-let [item (some #(when (= park-id (:park-id %)) %) items)]
            {:key key :item item}))
        (:ready-inbox state)))

(defn cancel!
  "Cancel PARK-ID when AGENT and SESSION own it. Active parks are removed from
   their dependency index; released-but-unleased parks are removed from the
   ready inbox. A leased prompt cannot be revoked because the polling client
   may already hold it, so that state is refused unchanged. Records one
   :promise/cancelled transition and returns the arrived results to the owner."
  ([park-id agent session reason]
   (cancel! park-id agent session reason {}))
  ([park-id agent session reason {:keys [now-ms]
                                  :or {now-ms (System/currentTimeMillis)}}]
   (history/capture! :parked
     (fn []
       (ensure!)
       (let [old @!parked
             allocator (history/allocator-snapshot)
             outcome (atom nil)
             owner? (fn [record]
                      (and (= (str agent) (str (:agent record)))
                           (= (str session) (str (:session record)))))]
         (capture/swap-state!
          :parked !parked
          (fn [state]
            (reset! outcome nil)
            (let [active (get-in state [:records park-id])
                  leased (get-in state [:leased park-id])
                  queued (queued-ready-entry state park-id)]
              (cond
                active
                (if (owner? active)
                  (do (reset! outcome {:status :cancelled :record active})
                      (forget-record state park-id))
                  (do (reset! outcome {:error :park/owner-mismatch}) state))

                leased
                (if (owner? leased)
                  (do (reset! outcome {:error :park/already-leased}) state)
                  (do (reset! outcome {:error :park/owner-mismatch}) state))

                queued
                (let [items-key (:key queued)
                      [queued-agent queued-session] items-key
                      record (merge (:item queued)
                                    {:id park-id :agent queued-agent
                                     :session queued-session})]
                  (if (owner? record)
                    (do
                      (reset! outcome {:status :cancelled :record record})
                      (let [remaining (filterv #(not= park-id (:park-id %))
                                               (get-in state [:ready-inbox items-key]))]
                        (cond-> (-> state
                                    (assoc-in [:ready-inbox items-key] remaining)
                                    (update :coalesced
                                            (fn [entries]
                                              (into {} (remove (fn [[_ rid]]
                                                                 (= park-id rid)))
                                                    entries))))
                          (empty? remaining) (update :ready-inbox dissoc items-key))))
                    (do (reset! outcome {:error :park/owner-mismatch}) state)))

                :else
                (do (reset! outcome {:error :park/not-cancellable}) state)))))
         (if-let [error (:error @outcome)]
           (throw (ex-info "Park cannot be cancelled" {:reason error :park-id park-id}))
           (let [record (:record @outcome)]
             (persist-parked-transitions!
              old allocator
              [[:promise/cancelled record now-ms {:reason reason}]])
             {:status :cancelled :park-id park-id :arrived (or (:arrived record) {})})))))))

;; ---------------------------------------------------------------------------
;; completion -> dep-keyed JOIN release (the genuine new logic, §3.3)
;; ---------------------------------------------------------------------------

(defn- release-or-retract
  "RID's join just completed. If budget allows, mark released (it will be fired and
   then dropped); else retract (history is emitted after the committed swap). Stashes released recs in :just-released."
  [state rid now-ms]
  (let [rec (get-in state [:records rid])
        left (get-in rec [:budget :resumes-left] 1)]
    (if (pos? left)
      (let [rec* (assoc rec :released? true :released-at-ms now-ms
                        :budget (update (:budget rec) :resumes-left dec))]
        (-> state
            (assoc-in [:records rid] rec*)
            (update :just-released (fnil conj []) rec*)))
      ;; budget exhausted -> retract, do not fire
      (forget-record state rid))))

(defn- apply-completion [state dep-id result now-ms]
  (let [rids (get-in state [:index dep-id])]
    (reduce
     (fn [st rid]
       (let [rec (get-in st [:records rid])]
         (if (or (nil? rec) (:released? rec))
           st
           (let [rec* (-> rec (update :awaiting disj dep-id)
                          (assoc-in [:arrived dep-id] result))
                 st (-> st
                        (assoc-in [:records rid] rec*)
                        (update :index index-disj dep-id rid))]
             (if (seq (:awaiting rec*))
               st                                   ; join not complete yet
               (release-or-retract st rid now-ms))))))
     (assoc state :just-released [])
     rids)))

(defn note-completion!
  "Fold dep DEP-ID (terminal, carrying RESULT) into every record awaiting it.
   Fires RESUME! exactly once for each record whose join just completed (budget
   permitting); budget-exhausted records are retracted and recorded. Returns
   :released and :released-records identify completed joins. :absorbed-records
   contains the updated pending joins that can deliver the result by their deadline."
  [dep-id result {:keys [resume! now-ms] :or {now-ms (System/currentTimeMillis)}}]
  (history/capture! :parked (fn []
  (ensure!)
  (if-not (contains? (:index @!parked) dep-id)
    {:released [] :released-records [] :absorbed-records []}
    (let [[old new] (capture/swap-vals-state! :parked !parked #(apply-completion % dep-id result now-ms))
          fired (:just-released new)
          ;; Use the committed swap's snapshots, even if another dep completes
          ;; or the owner cancels before finalize makes its bellback decision.
          affected (for [rid (get-in old [:index dep-id])
                         :let [rec (get-in old [:records rid])]
                         :when (and rec (not (:released? rec)))] rec)
          absorbed (for [prior affected
                         :let [rec (get-in new [:records (:id prior)])]
                         :when (and (:deadline-ms rec) (seq (:awaiting rec))
                                    (pos? (get-in rec [:budget :resumes-left] 1)))]
                     rec)
          allocator (history/allocator-snapshot)]
      (when (seq fired)
        (capture/swap-state! :parked !parked (fn [st] (reduce (fn [s rec] (drop-record s (:id rec))) st fired))))
      (let [exhausted (filterv #(and (not (get-in new [:records (:id %)]))
                                     (not (pos? (get-in % [:budget :resumes-left] 1))))
                               affected)
            transitions
            (vec (concat
                  (for [rec affected]
                    [:promise/dependency-terminated rec now-ms
                     {:dep-id dep-id :result result}])
                  (mapcat (fn [rec]
                            (cond-> []
                              resume! (conj [:promise/woken rec now-ms {}])
                              true (conj [:promise/released rec now-ms {}])))
                          fired)
                  (for [rec exhausted]
                    [:promise/budget-exhausted rec now-ms {}])))]
        (persist-parked-transitions! old allocator transitions))
      (doseq [rec fired]
        (when resume! (resume! rec)))
      {:released (mapv :id fired)
       :released-records (mapv #(dissoc % :just-released) fired)
       :absorbed-records (vec absorbed)})))))

;; ---------------------------------------------------------------------------
;; park! — register a continuation (§3.2) + reconcile-on-park (case 1)
;; ---------------------------------------------------------------------------

(defn- valid-epoch-ms?
  [v]
  (or (nil? v)
      (and (integer? v) (<= 0 v) (<= v Long/MAX_VALUE))))

(defn park!
  "Register a continuation: park AGENT/SESSION's turn until all AWAITING dep-ids are
   terminal, then RESUME! once with the join. Reconciles against already-terminal
   deps via LEDGER-LOOKUP at park time (closes the lost-wakeup race). With no deps:
   resumes immediately unless a :timer-due-ms is set (then it waits for the sweep).
   Optional :beneficiary, :deadline (absolute ISO-8601), and :fulfilment-criterion
   are validated promise metadata, not wake conditions. See promise-record/fields.
   Returns {:id rid :status :parked|:released|:released-immediately}."
  [{:keys [agent session surface awaiting payload timer-due-ms deadline-ms budget mode] :as request}
   {:keys [ledger-lookup resume! now-ms] :or {now-ms (System/currentTimeMillis)}}]
  (history/capture! :parked (fn []
  (ensure!)
  (when-not (valid-epoch-ms? timer-due-ms)
    (throw (ex-info "timer-due-ms must be a canonical non-negative integer"
                    {:field :timer-due-ms :value timer-due-ms})))
  (when-not (valid-epoch-ms? deadline-ms)
    (throw (ex-info "deadline-ms must be a canonical non-negative integer"
                    {:field :deadline-ms :value deadline-ms})))
  (let [rid (str "park-" (UUID/randomUUID))
        awaiting (set awaiting)
        budget (merge {:resumes-left 1 :max-depth 8} budget)
        mode (or mode :within-turn)
        ;; A cadence/retry loop has one timer continuation per buffer identity.
        ;; Re-parking must replace that timer, not stack a second wake.  Keep
        ;; single-dependency coalescing unchanged and distinguish timer keys by
        ;; session + mode so unrelated buffers/background work cannot collide.
        coalesce-key (cond
                       (= 1 (count awaiting))
                       [(str agent) (str (first awaiting))]

                       (and (empty? awaiting) timer-due-ms)
                       [(str agent) :timer (str session) mode]

                       :else nil)
        rec (merge (promise-record/fields request)
                   {:id rid :agent agent :session session :surface surface
             :awaiting awaiting :arrived {}
             :payload payload :timer-due-ms timer-due-ms :deadline-ms deadline-ms
             :budget budget :parked-at-ms now-ms :released? false :mode mode
             :coalesce-key coalesce-key})]
    (cond
      (and (empty? awaiting) (not timer-due-ms))
      (let [before @!parked allocator (history/allocator-snapshot)]
        (persist-parked-transitions!
         before allocator
         (cond-> [[:promise/park-made rec now-ms {}]]
           resume! (conj [:promise/woken rec now-ms {}])
           true (conj [:promise/released rec now-ms {}])))
        (when resume! (resume! rec))
        {:id rid :status :released-immediately})

      :else
      (let [before @!parked
            allocator (history/allocator-snapshot)
            chosen-id (atom nil)
            active? (atom false)]
        (capture/swap-state! :parked !parked
               (fn [st]
                 (if-let [existing-id (and coalesce-key
                                           (get-in st [:coalesced coalesce-key]))]
                   (do
                     (reset! chosen-id existing-id)
                     (if (get-in st [:records existing-id])
                       (do
                         (reset! active? true)
                         (assoc-in st [:records existing-id]
                                   (assoc rec :id existing-id)))
                       st))
                   (do
                     (reset! chosen-id rid)
                     (reset! active? true)
                     (cond-> (-> st
                                 (assoc-in [:records rid] rec)
                                 (update :index index-add rid awaiting))
                       coalesce-key (assoc-in [:coalesced coalesce-key] rid))))))
        (if @active?
          (persist-parked-transitions!
           before allocator
           [[:promise/park-made (assoc rec :id @chosen-id) now-ms {}]])
          (persist! @!parked))
        ;; Reconcile only a live record. A duplicate whose first entry already
        ;; released shares that entry's delivery and must not queue another.
        (when (and @active? ledger-lookup)
          (doseq [dep awaiting]
            (let [j (ledger-lookup dep)]
              (when (and j (terminal-state? (:state j)))
                (note-completion! dep (completion-result j)
                                  {:resume! resume! :now-ms now-ms})))))
        (if (get-in @!parked [:records @chosen-id])
          {:id @chosen-id :status :parked}
          {:id @chosen-id :status :released})))))))

;; ---------------------------------------------------------------------------
;; rehydrate! (R3, boot) + sweep-deadlines! (R4, the required timer)
;; ---------------------------------------------------------------------------

(defn rehydrate!
  "On boot: reload persisted records and reconcile each awaited dep against the
   (already recovered) ledger — fold now-terminal deps in (a dep marked failed by
   recover-inflight-jobs counts as arrived, not a hang), releasing any join that
   completed during downtime. Also returns any stale leased ready items to their
   ready-inbox queue for redelivery (the JVM restart invalidated the leases — the
   buffer that was supposed to ACK them no longer exists). Old files without
   :leased / :ready-inbox keys are tolerated (merge with empty-state). Returns
   {:loaded n :released [...] :requeued-leases n}."
  [{:keys [ledger-lookup resume! now-ms] :or {now-ms (System/currentTimeMillis)}}]
  (history/capture! :parked (fn []
  (capture/reset-state! :parked !parked (load-state))
  ;; Return stale leased items to the FRONT of their ready-inbox for redelivery.
  (let [old @!parked
        allocator (history/allocator-snapshot)
        stale-leased (-> @!parked :leased vals vec)
        requeued (atom 0)]
    (when (seq stale-leased)
      (capture/swap-state! :parked !parked
             (fn [st]
               ;; Reverse to preserve FIFO order (first leased → front of queue).
               (reduce (fn [s entry]
                         (let [k [(:agent entry) (:session entry)]
                               item (assoc (select-keys entry [:park-id :prompt :arrived])
                                           :mode (or (:mode entry) :within-turn))]
                           (-> s
                               (assoc-in [:ready-inbox k]
                                         (into [item] (get-in s [:ready-inbox k])))
                               (update :leased dissoc (:park-id entry)))))
                       (assoc st :leased {})
                       (reverse stale-leased))))
      (reset! requeued (count stale-leased))
      (persist-parked-transitions!
       old allocator
       (mapv (fn [entry]
               [:promise/ready-requeued (assoc entry :id (:park-id entry)) now-ms
                {:reason :boot-recovery}])
             stale-leased)))
    (let [recs (vals (:records @!parked))
          released (atom [])]
      (doseq [rec recs
              dep (vec (:awaiting rec))]
        (when ledger-lookup
          (let [j (ledger-lookup dep)]
            (when (and j (terminal-state? (:state j)))
              (let [r (note-completion! dep (completion-result j)
                                        {:resume! resume! :now-ms now-ms})]
                (swap! released into (:released r)))))))
      {:loaded (count recs) :released @released :requeued-leases @requeued})))))

(defn sweep-deadlines!
  "Force-terminate records past :deadline-ms (the liveness backstop) and fire due
   no-dep :timer-due-ms parks. ON-EXPIRE is called per expired record; RESUME! fires
   due timers. Returns {:expired [rid ...] :timer-fired [rid ...]}."
  [{:keys [now-ms resume! on-expire] :or {now-ms (System/currentTimeMillis)}}]
  (history/sweep-outcomes!)
  (history/capture! :parked (fn []
  (ensure!)
  (let [recs (vals (:records @!parked))
        expired (filterv (fn [r] (and (not (:released? r)) (:deadline-ms r)
                                      (>= now-ms (:deadline-ms r)))) recs)
        timers  (filterv (fn [r] (and (not (:released? r)) (empty? (:awaiting r))
                                      (:timer-due-ms r) (>= now-ms (:timer-due-ms r))
                                      (not (some #{(:id r)} (map :id expired))))) recs)]
    (when (or (seq expired) (seq timers))
      (let [old @!parked
            allocator (history/allocator-snapshot)]
      (capture/swap-state! :parked !parked (fn [st]
                       (reduce (fn [s r] (forget-record s (:id r)))
                               st (concat expired timers))))
      (persist-parked-transitions!
       old allocator
       (vec
        (concat
         (mapcat (fn [r]
                   (let [expired-r (assoc r :deadline-expired? true)]
                     (cond-> [[:promise/deadline-expired r now-ms {}]]
                       resume! (conj [:promise/woken expired-r now-ms {}])
                       true (conj [:promise/released expired-r now-ms {}]))))
                 expired)
         (mapcat (fn [r]
                   (cond-> []
                     resume! (conj [:promise/woken r now-ms {}])
                     true (conj [:promise/released r now-ms {}])))
                 timers))))))
    (doseq [r expired]
      (when on-expire (on-expire r))
      ;; Deadline BACKSTOP semantics (E-park-delivery-losses finding 6): expiry
      ;; WAKES the parked agent with its payload, marked :deadline-expired? so
      ;; the resume prompt says the deps did NOT complete. The original VERIFY
      ;; case 5 specified expire-without-resume ("force-terminate"), but a
      ;; backstop that terminates silently reproduces the exact silent-wait
      ;; failure the protocol exists to close — semantics changed 2026-07-13.
      (when resume! (resume! (assoc r :deadline-expired? true))))
    (doseq [r timers] (when resume! (resume! r)))
    {:expired (mapv :id expired) :timer-fired (mapv :id timers)}))))
