(ns futon3c.transport.note-bells-test
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is use-fixtures]]
            [futon3c.agency.inbox :as inbox]
            [futon3c.agency.parked-on :as parked-on]
            [futon3c.agency.registry :as reg]
            [futon3c.agency.turn-queue :as queue]
            [futon3c.social.mesh-test-fixtures :as mesh-fixtures]
            [futon3c.transport.http :as http]))

(def ^:dynamic *queued* nil)
(def ^:dynamic *prompts* nil)
(def ^:dynamic *bellbacks* nil)

(defn- capture-invoke [id]
  (fn [prompt _session]
    (swap! *prompts* conj [id prompt])
    {:result "ok"}))

(defn- register! [id]
  (reg/register-agent!
   {:agent-id {:id/value id :id/type :continuity}
    :type :claude
    :capabilities [:invoke]
    :invoke-fn (capture-invoke id)}))

(defn- with-seat [test]
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "note-bells" (make-array java.nio.file.attribute.FileAttribute 0)))
        hold (System/getProperty "FUTON3C_NOTE_HOLD_MS")]
    (binding [*queued* (atom []) *prompts* (atom []) *bellbacks* (atom [])]
      (try
        (System/setProperty "FUTON3C_NOTE_HOLD_MS" "7200000")
        (with-redefs-fn
          {#'http/invoke-jobs-store-path #(str (io/file root "ledger.edn"))
           #'inbox/inbox-root (constantly root)
           #'parked-on/store-path #(str (io/file root "parks.edn"))
           #'queue/drainer-v2-enabled? (constantly true)
           #'queue/accept-async! (fn [entry] (swap! *queued* conj entry) {:status :accepted})
           #'http/auto-bellback-enabled? (constantly true)
           #'http/*enqueue-auto-bellback!* #(swap! *bellbacks* conj %)}
          (fn []
            (reg/reset-registry!)
            (http/reset-invoke-jobs!)
            (parked-on/clear!)
            (register! "sender")
            (register! "recipient")
            (try (test)
                 (finally
                   (http/reset-invoke-jobs!)
                   (parked-on/clear!)
                   (reg/reset-registry!)))))
        (finally
          (if hold
            (System/setProperty "FUTON3C_NOTE_HOLD_MS" hold)
            (System/clearProperty "FUTON3C_NOTE_HOLD_MS"))
          (doseq [f (reverse (file-seq root))]
            (io/delete-file f true)))))))

(use-fixtures :each mesh-fixtures/with-store with-seat)

(defn- post! [body]
  (#'http/handle-bell {:body (json/generate-string body)} {}))

(defn- send! [id text note?]
  (let [response (post! {:agent-id "recipient" :caller "sender"
                         :prompt text :job-id id :note note?})
        body (json/parse-string (:body response) true)]
    (when note?
      (is (= "held" (:state body)) (str "After post " body)))
    (is (= 202 (:status response)))
    (is (= id (:job-id body)))
    (is (= (str "/api/alpha/invoke/jobs/" id) (:status-url body)))
    body))

(defn- job [id]
  (:job (json/parse-string (:body (#'http/handle-invoke-job id)) true)))

(defn- run-next! []
  (let [entry (first @*queued*)]
    (swap! *queued* subvec 1)
    (let [result ((:process-fn entry) entry)]
      (when-let [finalize! (:finalize-fn entry)]
        (finalize! result))
      result)))

(defn- block [& ids]
  (str "--- notes received since your last turn (no reply expected) ---\n"
       (str/join "\n" (for [id ids]
                        (str "• sender at " (:created-at (job id)) ": " id)))
       "\n--- end notes ---\n\n"))

(deftest idle-note-stays-held
  (send! "one" "one" true)
  (is (= "held" (:state (job "one"))))
  (is (empty? @*queued*))
  (is (empty? @*prompts*))
  (is (= 404 (:status (post! {:agent-id "absent" :prompt "one" :note true})))))

(deftest alias-and-bare-address-share-one-recipient
  (binding [reg/*resolve-site-prefix* (constantly (constantly "testsite"))]
    (is (= 202 (:status (post! {:agent-id "testsite-recipient" :caller "sender"
                               :prompt "one" :job-id "one" :note true}))))
    (reg/invoke-agent! "recipient" "body" {:turn-id "ordinary"})
    (is (= [(str (block "one") "body")] (mapv second @*prompts*)))))

(deftest next-bell-gets-one-block
  (send! "one" "one" true)
  (send! "two" "ordinary body" false)
  (is (= "held" (:state (job "one"))))
  (is (= ["two"] (mapv :id @*queued*)))
  (run-next!)
  (let [prompt (second (first @*prompts*))
        receipt (:note-delivery (job "one"))]
    (is (str/starts-with? prompt (block "one")))
    (is (str/ends-with? prompt "ordinary body"))
    (is (= "done" (:state (job "one"))))
    (is (= "attached" (:as receipt)))
    (is (= "two" (:turn-job-id receipt)))
    (is (string? (:at receipt))))
  (send! "three" "third body" false)
  (run-next!)
  (is (not (str/includes? (second (last @*prompts*)) "--- notes received")))
  (is (= 2 (count @*prompts*))))

(deftest notes-arrive-in-ledger-order-on-an-operator-turn
  (send! "z" "z" true)
  (send! "a" "a" true)
  (register! "other")
  (reg/invoke-agent! "other" "other body" {:turn-id "other-turn"})
  (reg/invoke-agent! "recipient" "operator body" {:turn-id "operator-turn"})
  (is (= [["other" "other body"] ["recipient" (str (block "z" "a") "operator body")]]
         @*prompts*))
  (is (= ["operator-turn" "operator-turn"]
         (mapv #(get-in (job %) [:note-delivery :turn-job-id]) ["z" "a"]))))

(defn- sweep! []
  (#'http/delivery-sweep-tick))

(deftest sweep-wakes-all-due-notes-once
  (send! "one" "one" true)
  (send! "two" "two" true)
  (is (= "held" (:state (job "one"))))
  (sweep!)
  (is (empty? @*queued*))
  (System/setProperty "FUTON3C_NOTE_HOLD_MS" "0")
  (sweep!)
  (sweep!)
  (is (= 1 (count @*queued*)))
  (let [id (:id (first @*queued*))]
    (run-next!)
    (sweep!)
    (is (empty? @*queued*))
    (is (= 1 (count @*prompts*)))
    (is (empty? @*bellbacks*))
    (is (= "done" (:state (job id))))
    (is (str/starts-with? (second (first @*prompts*)) (block "one" "two")))
    (doseq [note ["one" "two"]]
      (is (= "done" (:state (job note))))
      (is (= "woken" (get-in (job note) [:note-delivery :as])))
      (is (= id (get-in (job note) [:note-delivery :turn-job-id]))))))

(deftest note-survives-reload-and-turn-retry
  (send! "one" "one" true)
  (http/reset-invoke-jobs!)
  (is (= "held" (:state (job "one"))))
  (reg/invoke-agent! "recipient" "body" {:turn-id "same-turn"})
  (let [receipt (:note-delivery (job "one"))]
    (http/reset-invoke-jobs!)
    (is (= "done" (:state (job "one"))))
    (reg/invoke-agent! "recipient" "body" {:turn-id "same-turn"})
    (is (= receipt (:note-delivery (job "one"))))
    (is (= [(str (block "one") "body") "body"] (mapv second @*prompts*)))))

(deftest no-bellback-for-a-note
  (send! "one" "one" true)
  (reg/invoke-agent! "recipient" "body" {:turn-id "operator-turn"})
  (is (= "done" (:state (job "one"))))
  (is (empty? @*bellbacks*))
  (is (false? (http/should-auto-bellback? (job "one") :claude true true)))
  (is (true? (http/should-auto-bellback? (dissoc (job "one") :note?) :claude true true))))

(deftest queued-wake-yields-to-an-earlier-turn
  (send! "one" "one" true)
  (send! "ordinary" "normal" false)
  (System/setProperty "FUTON3C_NOTE_HOLD_MS" "0")
  (sweep!)
  (run-next!)
  (run-next!)
  (is (= 1 (count @*prompts*)))
  (is (= "attached" (get-in (job "one") [:note-delivery :as]))))

(deftest auto-bellback-carries-notes-to-the-caller
  (send! "one" "one" true)
  (#'http/enqueue-auto-bellback! {:caller "recipient" :bell-job-id "auto-bellback-parent"
                                  :prompt "result" :reply-to "parent"})
  (run-next!)
  (is (str/starts-with? (second (first @*prompts*)) (block "one")))
  (is (= "auto-bellback-parent" (get-in (job "one") [:note-delivery :turn-job-id])))
  (is (empty? @*bellbacks*)))

(deftest a-released-park-retries-the-same-block
  (send! "one" "one" true)
  (parked-on/ready-push! "recipient" "session" "park" "resume")
  (with-redefs-fn {#'http/parked-on-enabled? (constantly true)}
    (fn []
      (let [poll #(get-in (#'http/parked-ready-response "recipient" "session") [:ready 0 :prompt])]
        (is (= (str (block "one") "resume") (poll)))
        (send! "two" "two" true)
        (parked-on/sweep-leased! {:now-ms Long/MAX_VALUE})
        (is (= (str (block "one") "resume") (poll)))
        (is (= "held" (:state (job "two"))))))))

(deftest rejected-handoff-keeps-notes-for-the-next-turn
  (send! "one" "one" true)
  (reg/update-agent! "recipient" :agent/invoke-fn (fn [_ _] {:error "transport closed"}))
  (is (false? (:ok (reg/invoke-agent! "recipient" "first" {:turn-id "failed"}))))
  (is (= "held" (:state (job "one"))))
  (http/reset-invoke-jobs!)
  (reg/update-agent! "recipient" :agent/invoke-fn (capture-invoke "recipient"))
  (reg/invoke-agent! "recipient" "second" {:turn-id "accepted"})
  (is (= [(str (block "one") "second")] (mapv second @*prompts*)))
  (is (= "accepted" (get-in (job "one") [:note-delivery :turn-job-id]))))

(deftest inbox-note-waits-for-the-next-delivered-file
  (reg/update-agent! "recipient" :agent/delivery-mode :inbox :agent/invoke-fn nil)
  (send! "one" "one" true)
  (is (empty? (seq (.listFiles (io/file (inbox/inbox-root) "recipient")))))
  (let [delivery (send! "two" "second" false)
        payload (json/parse-string (slurp (:inbox-path delivery)) true)]
    (is (= (str (block "one") "second") (:prompt payload)))
    (is (= "two" (get-in (job "one") [:note-delivery :turn-job-id])))))

(deftest stale-background-snapshot-never-overwrites-a-sync-flush
  ;; Review of 8bfbbd452: the background flusher reads its snapshot before it
  ;; takes the writer lock. If a synchronous flush writes a newer ledger in
  ;; between, the older snapshot must not land after it.
  (let [writes (atom [])]
    (with-redefs-fn {#'http/write-ledger-delta! (fn [l] (swap! writes conj (:marker l)))}
      (fn []
        (let [epoch-at-bg-read @@#'http/!note-commit-epoch]
          (reset! @#'http/!invoke-jobs-ledger {:jobs {} :job-order [] :marker :fresh})
          (http/flush-invoke-jobs-ledger!)
          ;; the background write that read its snapshot before the flush
          (with-bindings {#'http/*flush-note-epoch* epoch-at-bg-read}
            (#'http/invoke-ledger-write! {:jobs {} :job-order [] :marker :stale}))
          (is (= [:fresh] @writes) "the stale snapshot is fenced off"))))))

(deftest update-during-a-sync-flush-stays-owed-a-write
  ;; The synchronous flush cleared :dirty? unconditionally; an event landing
  ;; while it wrote was then never persisted.
  (with-redefs-fn {#'http/write-ledger-delta!
                   (fn [_] (#'http/update-invoke-jobs-ledger! #(assoc % :marker :during)))}
    (fn []
      (reset! @#'http/!invoke-jobs-ledger {:jobs {} :job-order [] :marker :before})
      (http/flush-invoke-jobs-ledger!)
      (is (:dirty? @@#'http/!invoke-ledger-flush-state)))))
