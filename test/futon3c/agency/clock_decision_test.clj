(ns futon3c.agency.clock-decision-test
  (:require [futon3c.evidence.spool-fixture :as spool-fixture]
            [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [futon3c.agency.clock-decision :as decision]
            [futon3c.agency.clock-store :as clock]
            [futon3c.agency.hazel-room-binding :as hazel-room-binding]
            [futon3c.agency.registry :as reg]
            [futon3c.agents.codex-cli :as codex-cli]
            [futon3c.arxana.digest :as digest]
            [futon3c.arxana.item-inventory :as inventory]
            [futon3c.circus.operator-focus :as operator-focus]
            [futon3c.blackboard :as bb]
            [futon3c.evidence.boundary :as boundary]
            [futon3c.evidence.futon1b-backend :as f1b]
            [futon3c.evidence.store :as store]
            [futon3c.transport.http :as http])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(use-fixtures :each spool-fixture/isolated
  (fn [f]
    (clock/reset-store!)
    (decision/reset-supersession-cache!)
    (reg/reset-registry!)
    (with-redefs [bb/project-agents! (constantly nil)
                  reg/ring-bell-file! (constantly nil)]
      (try (binding [decision/*store-busy-waits-ms* []] (f))
           (finally (clock/reset-store!)
                    (decision/reset-supersession-cache!)
                    (reg/reset-registry!))))))

(defn- context [id]
  {:agent-id "clock-worker" :session-id "clock-session" :turn-id id
   :surface "bell" :phase :accepted :text "Please continue the work."})

(defn- operator [id text]
  (assoc (context id) :surface "emacs-repl" :text text))

(defn- kept-because [d]
  (get-in d [:evidence :kept-despite :reason]))

(defn- failure [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (:error/code (ex-data e)))))

(deftest volatile-production-store-is-refused
  (binding [decision/*test-store* nil]
    (is (= :clock/non-durable-backend
           (failure #(decision/record! (assoc (context "bad") :evidence-store (atom {}))))))))

(deftest no-source-and-idempotent-retry
  (let [backend (atom {:entries {} :order []})]
    (binding [decision/*test-store* backend decision/*repo-roots* {}]
      (let [first (decision/record! (context "one"))]
        (is (= [:unclocked :no-source 4] ((juxt :status :reason :source) first)))
        (is (= first (decision/record! (context "one"))))
        (is (= 1 (count (store/query* backend {:query/tags [:clock-decision]}))))))))

(defn- thrown [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e e)))

(deftest busy-store-is-not-a-clock-decision-failure
  ;; A busy futon1b used to surface as "Clock decision persistence failed".
  (binding [decision/*test-store* (atom {:entries {} :order []})
            decision/*repo-roots* {}]
    (testing "a write the busy store did not serve"
      (with-redefs [boundary/append! (fn [& _]
                                       {:ok false :error/code :store-unavailable
                                        :error/message "futon1b busy (HTTP 504): the write was not served and nothing was written"})]
        (let [e (thrown #(decision/record! (context "busy-write")))]
          (is (= :clock/store-busy (:error/code (ex-data e))))
          (is (re-find #"^Turn not started: futon1b was busy while recording" (ex-message e)))
          (is (re-find #"HTTP 504" (ex-message e))))))
    (testing "a read the busy store did not serve"
      (with-redefs [store/get-entry* (fn [& _]
                                       (throw (ex-info "futon1b busy (HTTP 504): the read was not served"
                                                       {:error/code :futon1b-read-unavailable})))]
        (let [e (thrown #(decision/record! (context "busy-read")))]
          (is (= :clock/store-busy (:error/code (ex-data e))))
          (is (re-find #"^Turn not started: futon1b was busy while reading" (ex-message e))))))
    (testing "a busy read inside the append, wrapped by the real boundary"
      ;; Seen live 2026-10-28: the boundary reported :error/code :exception
      ;; and the turn failed instead of waiting.
      (with-redefs [store/append* (fn [& _]
                                    (throw (ex-info "futon1b busy (HTTP 504): the read was not served"
                                                    {:error/code :futon1b-read-unavailable})))]
        (let [e (thrown #(decision/record! (context "busy-append-read")))]
          (is (= :clock/store-busy (:error/code (ex-data e))))
          (is (re-find #"^Turn not started: futon1b was busy while recording" (ex-message e))))))
    (testing "a write the store refused is still a clock-decision failure, with its reason"
      (with-redefs [boundary/append! (fn [& _]
                                       {:ok false :error/code :invalid-entry
                                        :error/message "missing :evidence/at"})]
        (let [e (thrown #(decision/record! (context "refused")))]
          (is (= :clock/persistence-failed (:error/code (ex-data e))))
          (is (re-find #"^Clock decision not recorded: the evidence store refused it \(invalid-entry: missing :evidence/at\)"
                       (ex-message e))))))))

(defn- register! [invoke]
  (reg/register-agent! {:agent-id {:id/value "clock-worker" :id/type :continuity}
                        :type :claude :session-id "clock-session"
                        :capabilities [:edit] :invoke-fn invoke}))

(deftest turn-admission-waits-out-a-busy-store
  ;; 2026-10-03: one 504 refused a codex-18 turn outright. Admission now waits.
  (binding [decision/*test-store* (atom {:entries {} :order []})
            decision/*repo-roots* {}]
    (let [real-append boundary/append!
          busy {:ok false :error/code :store-unavailable
                :error/message "futon1b busy (HTTP 504): the write was not served and nothing was written"}]
      (testing "a busy burst shorter than the schedule admits the turn"
        (let [calls (atom 0)]
          (with-redefs [boundary/append! (fn [& args]
                                           (if (< (swap! calls inc) 3) busy (apply real-append args)))]
            (binding [decision/*store-busy-waits-ms* [0 0 0]]
              (let [context (decision/start! "clock-worker" nil "continue" {:turn-id "busy-then-ok"})]
                (is (= "busy-then-ok" (:turn-id context)))
                (is (= 3 @calls))
                (decision/end! context))))))
      (testing "a store busy past the whole schedule still refuses, saying so"
        (with-redefs [boundary/append! (fn [& _] busy)]
          (binding [decision/*store-busy-waits-ms* [0 0]]
            (let [e (thrown #(decision/start! "clock-worker" nil "continue" {:turn-id "busy-forever"}))]
              (is (= :clock/store-busy (:error/code (ex-data e)))))))))))

(deftest slow-admission-says-what-it-waits-on
  ;; 2026-11-14: a claude-1 bell blocked 7+ minutes in a slow futon1b read
  ;; before its process started. No busy error, so no on-wait note: follow mode
  ;; showed "turn started" and "…". The activity must name the wait while the
  ;; first store read is still in progress.
  (binding [decision/*test-store* (atom {:entries {} :order []})
            decision/*repo-roots* {}]
    (let [activity (atom nil)
          during-first-write (promise)
          real-append boundary/append!]
      (with-redefs [reg/update-invoke-activity! (fn [_ s] (reset! activity s))
                    boundary/append! (fn [& args]
                                       (deliver during-first-write @activity)
                                       (apply real-append args))]
        (let [context (decision/start! "clock-worker" nil "continue" {:turn-id "slow-store"})]
          (is (= "before the turn starts: recording its clock in futon1b"
                 (deref during-first-write 0 ::no-write)))
          (decision/end! context))))))

(deftest agent-clock-without-session-reads-the-registered-session
  (register! (fn [& _] {:result "unused"}))
  (clock/set-dispatch-mission! "clock-worker" "clock-session" "M-clock-fixture")
  (let [handler (http/make-handler {})
        read-clock (fn [qs] (json/parse-string
                             (:body (handler {:request-method :get
                                              :uri "/api/alpha/agent-clock"
                                              :query-string qs}))
                             true))
        bare (read-clock "agent-id=clock-worker")]
    (is (= "M-clock-fixture" (:mission-id bare)))
    (is (= "clock-session" (:session-id bare)))
    (is (nil? (:mission-id (read-clock "agent-id=clock-worker&session-id=other-session"))))))

(deftest agent-clock-projects-the-substrate-hazel-room
  (register! (fn [& _] {:result "unused"}))
  (clock/set-dispatch-mission! "clock-worker" "clock-session" "E-pattern-monkey")
  (with-redefs [hazel-room-binding/room-for-clock
                (fn [clock]
                  (when (= "E-pattern-monkey" (:excursion-id clock))
                    {:path "/rooms/pattern-monkey/room.hz"
                     :room-endpoint "hazel/room/pattern-monkey"
                     :futon-address "F 3.20"
                     :source :substrate-2}))]
    (let [handler (http/make-handler {})
          body (json/parse-string
                (:body (handler {:request-method :get
                                 :uri "/api/alpha/agent-clock"
                                 :query-string "agent-id=clock-worker"})) true)]
      (is (= "E-pattern-monkey" (:excursion-id body)))
      (is (= "/rooms/pattern-monkey/room.hz" (:hazel-room-id body)))
      (is (= "F 3.20" (:futon-room-address body)))
      (is (= "substrate-2" (get-in body [:hazel-room-binding :source]))))))

(deftest persistence-failure-prevents-agent-execution
  (let [called (atom false)]
    (register! (fn [& _] (reset! called true) {:result "wrong"}))
    (binding [decision/*test-store* nil]
      (let [result (reg/invoke-agent! "clock-worker" "continue"
                                     {:evidence-store (atom {})})]
        (is (false? (:ok result)))
        (is (= :clock/non-durable-backend (get-in result [:error :error/code])))
        (is (false? @called))))))

(defn- with-docs [f]
  ;; The canonical mission parser recognizes /home/joe/code paths. Put genuine
  ;; isolated fixture files under this checkout's writable target directory;
  ;; /home/joe/code itself is intentionally read-only.
  (let [parent (doto (io/file "target") .mkdirs)
        root (.getCanonicalFile
              (.toFile (Files/createTempDirectory
                        (.toPath parent)
                        "futon-clock-test-" (make-array FileAttribute 0))))
        source (io/file root "src" "work.clj")
        mission (io/file root "holes" "missions" "M-clock-fixture.md")]
    (try
      (.mkdirs (.getParentFile source))
      (.mkdirs (.getParentFile mission))
      (spit source "; fixture\n")
      (spit mission (str "# Mission: clock fixture\n\nCode: `" source "`\n"))
      (binding [decision/*repo-roots* {:fixture (str root)}]
        (f root source mission))
      (finally (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest exact-mention-overrides-stale-clock-and-refusals-keep-it
  (with-docs
    (fn [root _ _]
      (let [backend (atom {:entries {} :order []})
            fixture {:mission-id "M-clock-fixture" :campaign-id nil :excursion-id nil}]
        (binding [decision/*test-store* backend]
          (clock/set-dispatch-mission! "clock-worker" "clock-session" "E-stale")
          (let [d (decision/record! (operator "mention" "Do M-clock-fixture."))]
            (is (= 1 (:source d)))
            (is (= fixture (clock/current-clock "clock-worker" "clock-session"))))
          ;; Joe (2026-09-24): an ambiguous or unresolvable name records its
          ;; refusal but leaves a current clock where it was.
          (spit (io/file root "holes" "missions" "M-other.md") "# other")
          (let [d (decision/record! (operator "ambiguous" "M-clock-fixture and M-other"))]
            (is (= [:clocked :ambiguous] [(:status d) (kept-because d)])))
          (let [d (decision/record! (assoc (context "unknown") :mission-id "M-missing"))]
            (is (= [:clocked :unresolvable-target] [(:status d) (kept-because d)])))
          (is (= fixture (clock/current-clock "clock-worker" "clock-session")))
          (is (= 3 (count (store/query* backend {:query/tags [:clock-decision]}))))
          ;; With no clock (a fresh session), a refusal still leaves it unclocked.
          (is (= [:unclocked :unresolvable-target]
                 ((juxt :status :reason)
                  (decision/record! (assoc (operator "fresh" "M-missing")
                                           :session-id "fresh-session"))))))))))

(deftest operator-envelope-uses-only-operator-words-and-forwarded-clock-fills-only-empty
  (with-docs
    (fn [root _ _]
      (spit (io/file root "holes" "missions" "M-header.md") "# header fixture\n")
      (spit (io/file root "holes" "missions" "M-forwarded.md") "# forwarded fixture\n")
      (let [current {:campaign-id nil :mission-id "M-clock-fixture" :excursion-id nil}
            envelope (fn [message]
                       (str "--- CURRENT TURN ---\n"
                            "Surface: emacs-repl\n"
                            "Prompt: memory ~invented/header (M-header is contextual)\n"
                            "User message:\n" message))]
        (clock/set-dispatch-mission! "clock-worker" "clock-session" "M-clock-fixture")
        (testing "a header mention is not an operator mention"
          ;; Plant check: scanning the whole envelope again selects M-header
          ;; and makes this assertion fail.
          (let [d (decision/decide
                   (assoc (operator "header-only" (envelope "Please continue."))
                          :mission-id "M-forwarded"))]
            (is (= [:clocked 2 current]
                   [(:status d) (:source d) (:clock d)]))))
        (testing "the same mission in the operator-authored suffix switches"
          (let [d (decision/decide
                   (operator "operator-names" (envelope "Please work on M-header.")))]
            (is (= [1 "M-header"]
                   [(:source d) (get-in d [:clock :mission-id])]))))
        (testing "a forwarded buffer mission cannot override a current clock"
          (let [d (decision/decide
                   (assoc (operator "forwarded-current" "Please continue.")
                          :mission-id "M-forwarded"))]
            (is (= [2 current] [(:source d) (:clock d)]))))
        (testing "a forwarded buffer mission fills an empty session clock"
          (let [d (decision/decide
                   (assoc (operator "forwarded-empty" "Please continue.")
                          :session-id "empty-session"
                          :mission-id "M-forwarded"))]
            (is (= [1 "M-forwarded"]
                   [(:source d) (get-in d [:clock :mission-id])]))))))))

(deftest operator-envelope-mention-still-follows-supersession
  (with-docs
    (fn [root _ _]
      (doseq [id ["M-before" "M-after"]]
        (spit (io/file root "holes" "missions" (str id ".md")) (str "# " id "\n")))
      (clock/set-dispatch-mission! "clock-worker" "clock-session" "M-clock-fixture")
      (binding [decision/*successor-resolver*
                (fn [target _]
                  (if (= "M-before" (:id target))
                    {:item "M-after" :path ["M-before" "M-after"]}
                    {:item (:id target) :path [(:id target)]}))]
        (let [d (decision/decide
                 (operator "operator-supersession"
                           (str "--- CURRENT TURN ---\n"
                                "Surface: emacs-repl\n"
                                "Prompt: memory ~invented/header (M-after is contextual)\n"
                                "User message:\nPlease work on M-before.")))]
          (is (= "M-after" (get-in d [:clock :mission-id])))
          (is (= {:superseded-from "M-before"
                  :supersession-path ["M-before" "M-after"]}
                 (select-keys (:evidence d) [:superseded-from :supersession-path]))))))))

(deftest a-bells-clock-fills-an-empty-seat-and-never-replaces-a-live-one
  (with-docs
    (fn [root _ _]
      (doseq [id ["M-a" "M-b"]]
        (spit (io/file root "holes" "missions" (str id ".md")) (str "# " id "\n")))
      (let [inherited {:clock {:excursion-id "E-kimi-task-485"}
                       :evidence {:caller-id "claude-16"
                                  :caller-decision-id "fixture-decision"}}]
        (testing "a seat clocked on M-a keeps M-a; the offer stays in the evidence"
          (clock/reset-store!)
          (clock/set-dispatch-mission! "clock-worker" "clock-session" "M-a")
          (let [d (decision/decide (assoc (context "bell-onto-live")
                                          :inherited-clock inherited))]
            (is (= [:clocked 2 "M-a"]
                   ((juxt :status :source #(get-in % [:clock :mission-id])) d)))
            (is (= "E-kimi-task-485"
                   (get-in d [:evidence :inherited-not-taken :offered :excursion-id])))
            (is (= "claude-16"
                   (get-in d [:evidence :inherited-not-taken :caller-id])))
            (is (= :inherited
                   (get-in d [:evidence :inherited-not-taken :provenance])))))
        (testing "a seat with no clock inherits exactly as today"
          (clock/reset-store!)
          (let [d (decision/decide (assoc (context "bell-onto-empty")
                                          :inherited-clock inherited))]
            (is (= [:clocked :inherited "E-kimi-task-485"]
                   ((juxt :status :source #(get-in % [:clock :excursion-id])) d)))
            (is (nil? (get-in d [:evidence :inherited-not-taken])))))
        (testing "an explicit operator mention still wins over a live clock and an offer"
          (clock/reset-store!)
          (clock/set-dispatch-mission! "clock-worker" "clock-session" "M-a")
          (let [d (decision/decide (assoc (operator "mention-while-offered"
                                                    "Please work on M-b.")
                                          :inherited-clock inherited))]
            (is (= [1 "M-b"]
                   ((juxt :source #(get-in % [:clock :mission-id])) d)))
            (is (nil? (get-in d [:evidence :inherited-not-taken])))))))))

(deftest a-completed-requisition-is-not-clockable-by-any-route
  (with-docs
    (fn [root _ _]
      (spit (io/file root "holes" "missions" "M-a.md") "# M-a\n")
      (let [dir (doto (io/file root "holes" "excursions") .mkdirs)]
        (spit (io/file dir "E-done.md")
              "# E-done — fixture\n\n**Requisition:** completed — 2026-12-01T03:00:00Z, job fixture-job, state done\n")
        (spit (io/file dir "E-live.md")
              "# E-live — fixture\n\n**Requisition:** in-progress — dispatched 2026-12-02T03:00:00Z to kimi-1 as fixture-job\n"))
      (testing "an empty seat naming a completed requisition is unclocked with the reason"
        (clock/reset-store!)
        (let [d (decision/decide (operator "name-completed" "Please work on E-done."))]
          (is (= [:unclocked :requisition-completed]
                 ((juxt :status :reason) d)))
          (is (= "E-done" (get-in d [:evidence :target])))))
      (testing "a seat on M-a keeps M-a; kept-despite names reason and target"
        (clock/reset-store!)
        (clock/set-dispatch-mission! "clock-worker" "clock-session" "M-a")
        (let [d (decision/decide (operator "name-completed-live" "Please work on E-done."))]
          (is (= [:clocked 2 "M-a"]
                 ((juxt :status :source #(get-in % [:clock :mission-id])) d)))
          (is (= :requisition-completed (kept-because d)))
          (is (= "E-done" (get-in d [:evidence :kept-despite :target])))))
      (testing "an empty seat does not inherit a completed requisition"
        (clock/reset-store!)
        (let [d (decision/decide (assoc (context "bell-completed")
                                        :inherited-clock {:clock {:excursion-id "E-done"}
                                                          :evidence {:caller-id "claude-16"}}))]
          (is (= :unclocked (:status d)))
          (is (not= :inherited (:source d)))))
      (testing "an in-progress requisition clocks exactly as today"
        (clock/reset-store!)
        (let [d (decision/decide (assoc (context "bell-in-progress")
                                        :inherited-clock {:clock {:excursion-id "E-live"}
                                                          :evidence {:caller-id "claude-27"}}))]
          (is (= [:clocked :inherited "E-live"]
                 ((juxt :status :source #(get-in % [:clock :excursion-id])) d))))))))

(deftest a-standing-completed-requisition-counts-as-no-clock
  (with-docs
    (fn [root _ _]
      (doseq [id ["M-a" "M-b"]]
        (spit (io/file root "holes" "missions" (str id ".md")) (str "# " id "\n")))
      (let [dir (doto (io/file root "holes" "excursions") .mkdirs)]
        (spit (io/file dir "E-done.md")
              "# E-done — fixture\n\n**Requisition:** completed — 2026-12-01T03:00:00Z, job fixture-job, state done\n"))
      (let [standing-on (fn [id]
                          (clock/reset-store!)
                          (clock/set-dispatch-mission! "clock-worker" "clock-session" id))]
      (testing "plain turn: unclocked, reason :standing-requisition-completed, dropped named"
        (standing-on "E-done")
        (let [d (decision/decide (context "plain"))]
          (is (= [:unclocked :standing-requisition-completed]
                 ((juxt :status :reason) d)))
          (is (= "E-done"
                 (get-in d [:evidence :dropped-completed :clock :excursion-id])))
          (is (= "E-done" (get-in d [:evidence :dropped-from])))))
      (testing "bell offers a live mission: inherited as for an empty seat"
        (standing-on "E-done")
        (let [d (decision/decide (assoc (context "bell-live")
                                        :inherited-clock {:clock {:mission-id "M-a"}
                                                          :evidence {:caller-id "claude-27"}}))]
          (is (= [:clocked :inherited "M-a"]
                 ((juxt :status :source #(get-in % [:clock :mission-id])) d)))
          (is (= "E-done"
                 (get-in d [:evidence :dropped-completed :clock :excursion-id])))
          (is (nil? (get-in d [:evidence :inherited-not-taken])))))
      (testing "turn names a live mission: clocked as for an empty seat"
        (standing-on "E-done")
        (let [d (decision/decide (operator "name-live" "Please work on M-b."))]
          (is (= [1 "M-b"]
                 ((juxt :source #(get-in % [:clock :mission-id])) d)))
          (is (= "E-done"
                 (get-in d [:evidence :dropped-completed :clock :excursion-id])))))
      (testing "a seat on a LIVE target is unchanged in every respect"
        (standing-on "M-a")
        (let [d (decision/decide (context "plain-live"))]
          (is (= [:clocked 2 "M-a"]
                 ((juxt :status :source #(get-in % [:clock :mission-id])) d)))
          (is (nil? (get-in d [:evidence :dropped-completed])))))))))

(deftest requisition-target-is-authoritative-only-when-unambiguous
  (with-docs
    (fn [root _ _]
      (spit (io/file root "holes" "missions" "M-override.md") "# override")
      (let [inherited {:clock {:mission-id "M-clock-fixture"}
                       :evidence {:caller-id "caller"}}
            valid (decision/decide
                   (assoc (context "valid-requisition")
                          :text "Requisition: M-override — do it"
                          :inherited-clock inherited))
            ambiguous (decision/decide
                       (assoc (context "ambiguous-requisition")
                              :text (str "Requisition: M-override — first\n"
                                         "Requisition: M-clock-fixture — second")
                              :inherited-clock inherited))]
        (is (= [1 "M-override"]
               [(:source valid) (get-in valid [:clock :mission-id])]))
        (is (= [:unclocked :ambiguous]
               ((juxt :status :reason) ambiguous)))))))

(deftest session-clock-follows-typed-gcc-supersession-with-safe-refusals
  (with-docs
    (fn [root _ _]
      (doseq [id ["M-a" "M-b"]]
        (spit (io/file root "holes" "missions" (str id ".md")) (str "# " id "\n")))
      (let [run (fn [resolver]
                  (clock/reset-store!)
                  (clock/set-dispatch-mission! "clock-worker" "clock-session" "M-a")
                  (binding [decision/*successor-resolver* resolver]
                    (decision/decide (context "successor"))))]
        (testing "current session clock is repointed with typed evidence"
          (let [d (run (fn [_ _] {:item "M-b" :path ["M-a" "M-b"]}))]
            (is (= "M-b" (get-in d [:clock :mission-id])))
            (is (= {:superseded-from "M-a" :supersession-path ["M-a" "M-b"]}
                   (select-keys (:evidence d) [:superseded-from :supersession-path])))))
        (testing "ambiguous successor keeps the original clock"
          (let [d (run (fn [_ _] {:item "M-a"
                                  :notice {:reason :supersession-ambiguous}}))]
            (is (= "M-a" (get-in d [:clock :mission-id])))
            (is (= :supersession-ambiguous
                   (get-in d [:evidence :supersession-reason])))))
        (testing "stale attestation is ignored without evidence noise"
          (let [d (run (fn [_ _] {:item "M-a" :path ["M-a"]}))]
            (is (= "M-a" (get-in d [:clock :mission-id])))
            (is (not (contains? (:evidence d) :supersession-reason)))
            (is (not (contains? (:evidence d) :superseded-from)))))
        (testing "graph read failure keeps the turn clocked"
          (let [d (run (fn [& _] (throw (ex-info "graph down" {}))))]
            (is (= [:clocked "M-a" :supersession-unread]
                   [(:status d) (get-in d [:clock :mission-id])
                    (get-in d [:evidence :supersession-reason])]))))
        (testing "non-superseded target is unchanged"
          (let [d (run (fn [_ _] {:item "M-a" :path ["M-a"]}))]
            (is (= {:session-id "clock-session" :provenance :current}
                   (:evidence d)))))))))

(deftest supersession-cache-is-per-file-and-never-holds-a-failed-read
  ;; The production path (no *successor-resolver*): inventory items, the GCC
  ;; reader, and the per-mission cache keyed by file digest.
  (with-docs
    (fn [root _ _]
      (let [file (fn [id] (io/file root "holes" "missions" (str id ".md")))
            sha (fn [id] (digest/sha256-hex (Files/readAllBytes (.toPath (file id)))))
            reads (atom 0)
            fail? (atom true)
            run (fn []
                  (clock/reset-store!)
                  (clock/set-dispatch-mission! "clock-worker" "clock-session" "M-a")
                  (decision/decide (context "cache")))]
        (doseq [id ["M-a" "M-b"]] (spit (file id) (str "# " id "\n")))
        (with-redefs [inventory/current-items
                      (fn [& _] (mapv (fn [id] {:id id :path (str (file id))
                                                :source {:sha256 (sha id)}})
                                      ["M-a" "M-b"]))
                      operator-focus/with-gcc-successors
                      (fn [_ items _]
                        (swap! reads inc)
                        (when @fail? (throw (ex-info "graph behind" {:reason :supersession-unread})))
                        (mapv #(assoc % :successors (if (= "M-a" (:id %)) ["M-b"] [])) items))]
          (is (= ["M-a" :supersession-unread]
                 [(get-in (run) [:clock :mission-id])
                  (get-in (run) [:evidence :supersession-reason])]))
          (reset! fail? false)
          (is (= "M-b" (get-in (run) [:clock :mission-id]))
              "a failed read was not cached as no successor")
          (let [n @reads]
            (is (= "M-b" (get-in (run) [:clock :mission-id])))
            (is (= n @reads) "unchanged files are answered from the cache")
            (spit (file "M-a") "# M-a\nedited\n")
            (run)
            (is (= (inc n) @reads) "an edited mission file is read again")))))))

(deftest bell-mentions-fill-an-empty-clock-but-do-not-switch
  ;; claude-8 (2026-09-24): bellbacks naming M-futon-seams in passing kept
  ;; moving its E-cascade-real clock.
  (with-docs
    (fn [root _ _]
      (spit (io/file root "holes" "missions" "M-other.md") "# other")
      (binding [decision/*test-store* (atom {:entries {} :order []})]
        (doseq [surface ["bell" "auto-bellback"]
                :let [sid (str surface "-session")
                      turn (fn [id text] (assoc (context id) :session-id sid
                                                :surface surface :text text))]]
          (let [d (decision/record! (turn (str surface "-fill") "M-clock-fixture"))]
            (is (= [:clocked 1] ((juxt :status :source) d))))
          (let [d (decision/record! (turn (str surface "-pass") "see M-other"))]
            (is (= [:clocked 2] ((juxt :status :source) d)))
            (is (= "M-clock-fixture"
                   (:mission-id (clock/current-clock "clock-worker" sid))))))
        (decision/record! (assoc (context "seed") :surface "bell" :text "M-clock-fixture"))
        (let [d (decision/record! (operator "switch" "move to M-other"))]
          (is (= [:clocked 1 "M-other"] [(:status d) (:source d) (get-in d [:clock :mission-id])])))))))

(deftest ^:slow complete-session-decisions-roundtrip-real-backend
  (with-docs
    (fn [root source _]
      (let [start! (requiring-resolve 'futon1b-server/start-server!)
            stop! (requiring-resolve 'futon1b-server/stop-server!)
            server (start! {:store-dir (str (io/file root "substrate"))
                            :bind-host "127.0.0.1" :port 0})
            node @(var-get (requiring-resolve 'futon1b-server/!node))
            base (str "http://127.0.0.1:" (.getPort (.getAddress server)))
            backend (f1b/make-futon1b-backend base)]
        (try
          (binding [decision/*test-store* nil]
            ;; A real registered session, actual file write, and the exact
            ;; tool-detail consumer used by the Claude invoke feed. No manual
            ;; clock and no named target in the dispatched prompt.
            (register! (fn [_ sid]
                         (spit source "; edited by the fixture agent\n")
                         ;; Exercise a pre-reload warm callback: the demux
                         ;; thread lacks the invocation's dynamic bindings.
                         (binding [decision/*turn* nil]
                           (decision/record-tool-use!
                            "clock-worker" sid
                            {:id "edit-1" :name "Edit" :input {:file_path (str source)}}))
                         {:result "edited" :session-id sid}))
            (is (:ok (reg/invoke-agent! "clock-worker" "Please implement the change."
                                       {:turn-id "activity-turn" :surface "bell"
                                        :evidence-store backend})))
            (is (= "M-clock-fixture"
                   (:mission-id (clock/current-clock "clock-worker" "clock-session"))))
            (is (= "M-clock-fixture"
                   (get-in (reg/registry-status) [:agents "clock-worker" :mission-id])))
            (let [reconstructed (f1b/make-futon1b-backend base)
                  rows (store/query* reconstructed {:query/tags [:clock-decision]})
                  activity (first (filter #(= :activity (get-in % [:evidence/body :phase])) rows))]
              (is (= 2 (count rows)))
              (is (= 3 (get-in activity [:evidence/body :source])))
              (is (= (str source) (get-in activity [:evidence/body :evidence :path])))
              (is (= "activity-turn" (get-in activity [:evidence/body :turn-id])))
              (is (= "clock-session" (get-in activity [:evidence/body :session-id]))))
            ;; Independent empty session: every accepted surface has a durable
            ;; negative decision. Registry state must not leak the prior mission.
            (clock/reset-store!)
            (reg/update-agent! "clock-worker" :agent/session-id "empty-session")
            (reg/update-agent! "clock-worker" :agent/invoke-fn
                               (fn [_ sid] {:result "done" :session-id sid}))
            (doseq [surface ["bell" "whistle" "emacs-repl" "marimo"]]
              (is (:ok (reg/invoke-agent! "clock-worker" "Hello"
                                         {:turn-id surface :surface surface
                                          :evidence-store backend}))))
            (let [rows (store/query* (f1b/make-futon1b-backend base)
                                     {:query/tags [:clock-decision]})
                  absent (filter #(contains? #{"bell" "whistle" "emacs-repl" "marimo"}
                                              (get-in % [:evidence/body :turn-id])) rows)]
              (is (= 4 (count absent)))
              (is (every? #(= [:unclocked :no-source]
                              ((juxt :status :reason) (:evidence/body %))) absent)))
            ;; A stale carried REPL clock must lose to the newly named target.
            (reg/update-agent! "clock-worker" :agent/session-id "clock-session")
            (clock/set-dispatch-mission! "clock-worker" "clock-session" "E-stale")
            ;; Operator evidence uses the same real authority and resolver.
            (let [handler (http/make-handler {:evidence-store backend})
                  response (handler {:request-method :post :uri "/api/alpha/evidence"
                                     :body (json/generate-string
                                            {:evidence-id "operator-evidence"
                                             :subject {:ref/type "session" :ref/id "clock-session"}
                                             :type "coordination" :claim-type "question" :author "joe"
                                             :session-id "clock-session"
                                             :body {:event "chat-turn" :role "user"
                                                    :turn-id "clock-worker-turn-9"
                                                    :transport "emacs-claude-repl" :mission-id "E-stale"
                                                    :text "Now do M-clock-fixture"}})})]
              (is (= 201 (:status response)))
              (is (= "M-clock-fixture" (:mission-id (clock/current-clock "clock-worker" "clock-session")))))
            (let [rows (store/query* (f1b/make-futon1b-backend base) {:query/tags [:clock-decision]})
                  d (:evidence/body (first (filter #(= :operator (get-in % [:evidence/body :phase])) rows)))]
              (is (= 1 (:source d)))
              (is (= {:mission-id "M-clock-fixture" :campaign-id nil :excursion-id nil} (merge (clock/empty-clock) (:clock d))))))
          (finally (stop! server) (.close ^java.lang.AutoCloseable node)))))))

(deftest activity-ambiguity-and-current-clock-precedence
  (with-docs
    (fn [root source _]
      (binding [decision/*test-store* (atom {:entries {} :order []})]
        (spit (io/file root "holes" "missions" "M-shared.md")
              (str "# shared\n`" source "`\n"))
        (let [ctx (assoc (context "shared") :phase :activity :edited-path (str source))]
          (is (= :ambiguous (:reason (decision/record! ctx))))
          (is (= (clock/empty-clock) (clock/current-clock "clock-worker" "clock-session")))
          (clock/set-dispatch-mission! "clock-worker" "clock-session" "M-current")
          (let [d (decision/record! (assoc ctx :turn-id "current"))]
            (is (= 2 (:source d)))
            (is (= "M-current" (get-in d [:clock :mission-id])))))))))

(deftest replay-does-not-roll-clock-back
  (with-docs
    (fn [_ _ _]
      (binding [decision/*test-store* (atom {:entries {} :order []})]
        (let [old (context "old")]
          (decision/record! old)
          (decision/record! (assoc (context "new") :text "M-clock-fixture"))
          (is (= :unclocked (:status (decision/record! old))))
          (is (= "M-clock-fixture"
                 (:mission-id (clock/current-clock "clock-worker" "clock-session")))))))))

(deftest swallowed-callback-accounting-failure-fails-the-session
  (let [backend (atom {:entries {} :order []})]
    (binding [decision/*test-store* backend decision/*repo-roots* {}]
      (register! (fn [_ sid]
                   ;; Reproduce the pouch consumer's catch-and-continue behavior
                   ;; after clock storage becomes invalid during an admitted turn.
                   (binding [decision/*test-store* nil]
                     (try (decision/record-tool-use!
                           "clock-worker" sid
                           {:name "Edit" :id "lost" :input {:file_path "/tmp/lost.clj"}})
                          (catch Exception _ nil)))
                   {:result "apparently succeeded" :session-id sid}))
      (let [result (reg/invoke-agent! "clock-worker" "continue"
                                     {:turn-id "lost-activity" :evidence-store backend})]
        (is (false? (:ok result)))
        (is (= :clock/activity-decision-failed (get-in result [:error :error/code])))
        (testing "the failed turn keeps the agent's reply and session"
          (is (= "apparently succeeded" (:result result)))
          (is (= "clock-session" (:session-id result)))
          (is (re-find #"^Clock activity decision failed: " (get-in result [:error :error/message]))))
        (is (= :unclocked
               (get-in (first (store/query* backend {:query/tags [:clock-decision]}))
                       [:evidence/body :status])))))))

(deftest busy-store-during-activity-is-waited-out-at-finish
  ;; 2026-10-04: seven Codex jobs (codex-28 among them) ended
  ;; "Clock activity decision failed" because one 504 hit an edit's decision;
  ;; each reply was dropped. A busy store has not lost the decision.
  (let [backend (atom {:entries {} :order []})
        real-append boundary/append!
        busy {:ok false :error/code :store-unavailable
              :error/message "futon1b busy (HTTP 504): the write was not served and nothing was written"}
        busy? (atom false)]
    (binding [decision/*test-store* backend decision/*repo-roots* {}
              decision/*store-busy-waits-ms* [0 0 0]]
      (with-redefs [boundary/append! (fn [& args]
                                       (if @busy? busy (apply real-append args)))]
        (register! (fn [_ sid]
                     (reset! busy? true)
                     (decision/record-tool-use!
                      "clock-worker" sid
                      {:name "Edit" :id "during-504" :input {:file_path "/tmp/busy.clj"}})
                     (reset! busy? false)
                     {:result "edited through a 504" :session-id sid}))
        (let [result (reg/invoke-agent! "clock-worker" "continue"
                                       {:turn-id "busy-activity" :evidence-store backend})]
          (is (true? (:ok result)))
          (is (= "edited through a 504" (:result result)))
          (is (= [:accepted :activity]
                 (sort (map #(get-in % [:evidence/body :phase])
                            (store/query* backend {:query/tags [:clock-decision]}))))))))))

(deftest recovery-orders-ties-and-keeps-sessions-separate
  (let [backend (atom {:entries {} :order []})
        at "2026-09-21T18:33:00Z"
        positive {:agent-id "clock-worker" :session-id "clock-session"
                  :decision-id "a" :decided-at at :status :clocked
                  :clock {:mission-id "M-before"}}
        negative (assoc positive :decision-id "z" :status :unclocked :reason :no-source
                                 :clock (clock/empty-clock))]
    (binding [decision/*test-store* backend]
      (doseq [d [negative positive (assoc positive :decision-id "other" :session-id "other")]]
        (store/append* backend {:evidence/id (:decision-id d)
                                :evidence/subject {:ref/type :agent :ref/id "clock-worker"}
                                :evidence/type :coordination :evidence/claim-type :step
                                :evidence/author "clock-worker" :evidence/at at
                                :evidence/session-id (:session-id d)
                                :evidence/tags [:clock-decision] :evidence/body d}))
      (is (= {:restored 2} (decision/restore! backend "clock-worker")))
      (is (= "z" (get-in (clock/current-state "clock-worker" "clock-session")
                          [:decision :decision-id])))
      (is (= "M-before" (:mission-id (clock/current-clock "clock-worker" "other"))))
      (clock/set-decision! "clock-worker" "clock-session" positive)
      (is (= (clock/empty-clock) (clock/current-clock "clock-worker" "clock-session"))))))

(deftest ^:slow decisions-restore-after-restart-through-http-and-roster
  (with-docs
    (fn [root _ _]
      (let [start! (requiring-resolve 'futon1b-server/start-server!)
            stop! (requiring-resolve 'futon1b-server/stop-server!)
            server (start! {:store-dir (str (io/file root "restore-substrate"))
                            :bind-host "127.0.0.1" :port 0})
            node @(var-get (requiring-resolve 'futon1b-server/!node))
            base (str "http://127.0.0.1:" (.getPort (.getAddress server)))
            backend (f1b/make-futon1b-backend base)
            request {:request-method :get :uri "/api/alpha/agent-clock"
                     :query-string "agent-id=clock-worker&session-id=clock-session"}
            read-clock (fn [handler] (json/parse-string (:body (handler request)) true))]
        (try
          (binding [decision/*test-store* nil]
            (register! (fn [_ sid] {:result "done" :session-id sid}))
            (let [positive (decision/record! (assoc (context "positive")
                                                   :text "M-clock-fixture"
                                                   :evidence-store backend))]
              (clock/reset-store!)
              (is (= (clock/empty-clock) (clock/current-clock "clock-worker" "clock-session")))
              ;; Rebuilding the configured HTTP client restores registered agents,
              ;; exactly the helper called after roster restore during bootstrap.
              (let [client (f1b/make-futon1b-backend base)
                    handler (http/make-handler {:evidence-store client})]
                (is (= "M-clock-fixture" (:mission-id (read-clock handler))))
                (is (= "M-clock-fixture"
                       (get-in (reg/registry-status) [:agents "clock-worker" :mission-id])))
                (is (= (:decision-id positive)
                       (get-in (clock/current-state "clock-worker" "clock-session")
                               [:decision :decision-id]))))
              ;; Warm the ordinary evidence cache; the next durable write is made
              ;; outside this backend so its cache invalidation cannot help restore.
              (store/query* backend {:query/author "clock-worker" :query/tags [:clock-decision]})
              (let [negative (assoc positive :decision-id "external-unclocked"
                                    :decided-at (str (java.time.Instant/now))
                                    :status :unclocked :reason :no-source :source 4
                                    :clock (clock/empty-clock))
                    write! (requiring-resolve 'futon1b-evidence/write-evidence!)
                    [status _] (write! node {:evidence/id (:decision-id negative)
                                            :evidence/subject {:ref/type :agent :ref/id "clock-worker"}
                                            :evidence/type :coordination :evidence/claim-type :step
                                            :evidence/author "clock-worker"
                                            :evidence/at (:decided-at negative)
                                            :evidence/session-id "clock-session"
                                            :evidence/tags [:clock-decision]
                                            :evidence/body negative})]
                (is (= 201 status))
                (clock/reset-store!)
                ;; Also prove stale roster metadata cannot resurrect the old clock.
                (reg/update-agent! "clock-worker" :agent/metadata {:mission-id "M-stale"})
                (let [client (f1b/make-futon1b-backend base)
                      handler (http/make-handler {:evidence-store client})]
                  (is (nil? (:mission-id (read-clock handler))))
                  (is (nil? (get-in (reg/registry-status) [:agents "clock-worker" :mission-id])))
                  (is (= [:unclocked :no-source "external-unclocked"]
                         ((juxt :status :reason :decision-id)
                          (:decision (clock/current-state "clock-worker" "clock-session")))))
                  (is (= :unclocked
                         (get-in (store/get-entry* client "external-unclocked")
                                 [:evidence/body :status])))))
              ;; A later reconnect need not have existed in the startup roster.
              ;; Admission itself restores before calculating source 2.
              (decision/record! (assoc (context "positive-again") :text "M-clock-fixture"
                                       :evidence-store backend))
              (clock/reset-store!)
              (let [next (decision/record! (assoc (context "after-restart") :evidence-store backend))]
                (is (= 2 (:source next)))
                (is (= "M-clock-fixture" (get-in next [:clock :mission-id]))))))
          (finally (stop! server) (.close ^java.lang.AutoCloseable node)))))))

(deftest recovery-subdivides-before-reading-and-refuses-partial-pages
  (let [backend (atom {:entries {} :order []})
        reads (atom [])
        expected {:query/author "clock-worker" :query/session-id "clock-session"
                  :query/tags [:clock-decision]}]
    (binding [decision/*test-store* backend]
      (with-redefs [store/count* (fn [_ q]
                                  (is (nil? (:query/tags q)))
                                  (is (true? (:query/include-ephemeral? q)))
                                  (if (or (:query/since q) (:query/before q)) 2 102401))
                    store/query* (fn [_ q]
                                   (swap! reads conj q)
                                   (is (false? f1b/*query-cache-enabled*))
                                   [])]
        (is (= {:restored 0} (decision/restore! backend "clock-worker" "clock-session")))
        (is (= 2 (count @reads)))
        (is (every? #(= expected (select-keys % (keys expected))) @reads))
        (is (= (:query/before (first @reads)) (:query/since (second @reads)))))
      (with-redefs [store/query* (fn [& _] (with-meta [] {:partial? true}))]
        (is (= :clock/recovery-incomplete
               (failure #(decision/restore! backend "clock-worker" "clock-session"))))))))

(deftest ^:slow dispatch-inheritance-through-real-job-path
  (with-docs
    (fn [root _ _]
      (spit (io/file root "holes" "missions" "M-override.md") "# override")
      (let [start! (requiring-resolve 'futon1b-server/start-server!)
            stop! (requiring-resolve 'futon1b-server/stop-server!)
            server (start! {:store-dir (str (io/file root "inherit-substrate"))
                            :bind-host "127.0.0.1" :port 0})
            node @(var-get (requiring-resolve 'futon1b-server/!node))
            backend (f1b/make-futon1b-backend
                     (str "http://127.0.0.1:" (.getPort (.getAddress server))))]
        (try
          (binding [decision/*test-store* nil]
            (with-redefs [http/invoke-jobs-store-path (constantly (str (io/file root "jobs.edn")))]
              (http/reset-invoke-jobs!)
              (register! (fn [_ sid] {:result "done" :session-id sid}))
              (reg/register-agent! {:agent-id "caller" :type :claude :session-id "caller-session"
                                    :capabilities [] :invoke-fn (fn [_ sid] {:result "done" :session-id sid})})
              (let [caller-context (assoc (context "caller-positive") :agent-id "caller"
                                          :session-id "caller-session" :text "M-clock-fixture"
                                          :evidence-store backend)
                    parent (decision/record! caller-context)
                    dispatch (fn dispatch
                               ([surface mission] (dispatch surface mission "Continue"))
                               ([surface mission prompt]
                                (let [request {:evidence-store backend :agent-id "clock-worker"
                                               :caller "caller" :surface surface :prompt prompt
                                               :mission-id mission}
                                      id (#'http/create-invoke-job! request)]
                                  [id request])))
                    run (fn [[id request]]
                          (is (:ok (:result (#'http/run-invoke-job! (assoc request :job-id id)))))
                          (:decision (clock/current-state "clock-worker"
                                                          (:agent/session-id (reg/get-agent "clock-worker")))))
                    queued (dispatch "bell" nil)]
                ;; Dispatch captures the clock before a later caller switch.
                (decision/record! (assoc caller-context :turn-id "caller-negative" :text "M-missing"))
                (let [d (run queued)]
                  (is (= :inherited (:source d)))
                  (is (= "M-clock-fixture" (get-in d [:clock :mission-id])))
                  (is (= {:caller-id "caller" :caller-decision-id (:decision-id parent)} (:evidence d))))
                (decision/record! (assoc caller-context :turn-id "caller-clocked-again"))
                (is (= "M-override" (get-in (run (dispatch "bell" "M-override")) [:clock :mission-id])))
                (is (= 1 (get-in (clock/current-state "clock-worker" "clock-session") [:decision :source])))
                ;; A requisition is the dispatched seat turn's explicit target.
                ;; It must supersede the captured caller clock so the target the
                ;; seat is told equals the target recorded for that same turn.
                (reg/update-agent! "clock-worker" :agent/session-id "requisition-child")
                (let [d (run (dispatch "bell" nil
                                       "Requisition: M-override — prove target agreement\n\nContinue"))]
                  (is (= "M-override" (get-in d [:clock :mission-id])))
                  (is (= 1 (:source d))))
                (decision/record! (assoc caller-context :turn-id "caller-unresolvable" :text "M-missing"))
                (reg/update-agent! "clock-worker" :agent/session-id "empty-child")
                ;; A refusal retains the caller's real clock, and that retained
                ;; decision remains inheritable.
                (let [d (run (dispatch "bell" nil))]
                  (is (= [:clocked :inherited]
                         ((juxt :status :source) d)))
                  (is (= "M-clock-fixture" (get-in d [:clock :mission-id]))))
                ;; A clocked returning worker must not clock its original caller.
                (decision/record! (assoc (context "returning-worker") :session-id "empty-child"
                                         :text "M-clock-fixture" :evidence-store backend))
                (let [request {:evidence-store backend :agent-id "caller" :caller "clock-worker"
                               :surface "auto-bellback" :prompt "Done"}
                      id (#'http/create-invoke-job! request)]
                  (is (nil? (:inherited-clock (#'http/get-invoke-job id))))
                  (is (:ok (:result (#'http/run-invoke-job! (assoc request :job-id id)))))
                  (let [d (:decision (clock/current-state "caller" "caller-session"))]
                    (is (= [:clocked 2] ((juxt :status :source) d)))
                    (is (= "M-clock-fixture" (get-in d [:clock :mission-id])))))
                (is (seq (store/query* (f1b/make-futon1b-backend (:base-url backend))
                                       {:query/tags [:clock-decision] :query/author "clock-worker"}))))))
          (finally (http/reset-invoke-jobs!) (stop! server) (.close ^java.lang.AutoCloseable node)))))))


(deftest ^:slow codex-exec-rollout-files-clock-a-complete-session
  (with-docs
    (fn [root source _]
      (let [start! (requiring-resolve 'futon1b-server/start-server!)
            stop! (requiring-resolve 'futon1b-server/stop-server!)
            server (start! {:store-dir (str (io/file root "codex-substrate"))
                            :bind-host "127.0.0.1" :port 0})
            node @(var-get (requiring-resolve 'futon1b-server/!node))
            backend (f1b/make-futon1b-backend
                     (str "http://127.0.0.1:" (.getPort (.getAddress server))))
            fixture (.getCanonicalPath (io/file "test/fixtures/codex/exec-apply-patch.jsonl"))]
        (try
          (binding [decision/*test-store* nil]
            (register!
             (fn [_ sid]
               ;; A real subprocess writes in the declared mission tree and emits
               ;; the captured Codex rollout. Tool-call JavaScript is never evaled.
               (let [result (codex-cli/run-codex-stream!
                             ["python3" "-c"
                              (str "import sys,pathlib; sys.stdin.readline(); "
                                   "pathlib.Path('src/work.clj').write_text('; codex edited\\n'); "
                                   "lines=pathlib.Path(sys.argv[1]).read_text().splitlines(); "
                                   "print('\\n'.join(lines+[lines[-1]]))")
                              fixture]
                             "Implement the work" {:cwd (str root)})]
                 (is (= 0 (:exit result)))
                 (is (nil? (:error-text result)))
                 {:result "done" :session-id sid})))
            (is (:ok (reg/invoke-agent! "clock-worker" "Implement the work"
                                       {:turn-id "codex-rollout-turn" :surface "bell"
                                        :evidence-store backend})))
            (is (= "; codex edited\n" (slurp source)))
            (let [reconstructed (f1b/make-futon1b-backend (:base-url backend))
                  rows (store/query* reconstructed {:query/author "clock-worker"
                                                     :query/tags [:clock-decision]})
                  activities (filter #(= :activity (get-in % [:evidence/body :phase])) rows)
                  activity (:evidence/body (first activities))]
              (is (= 2 (count rows)))
              (is (= 1 (count activities)) "duplicate receipt is idempotent")
              (is (= 3 (:source activity)))
              (is (= "M-clock-fixture" (get-in activity [:clock :mission-id])))
              (is (= (str source) (get-in activity [:evidence :path])))
              (is (= "M-clock-fixture"
                     (get-in (reg/registry-status) [:agents "clock-worker" :mission-id])))))
          (finally (stop! server) (.close ^java.lang.AutoCloseable node)))))))


(deftest top-level-targets-share-ingestion-rule-and-duplicates-refuse
  (with-docs
    (fn [root _ _]
      (let [top (io/file root "holes" "M-foo.md")
            nested (io/file root "holes" "missions" "M-bar.md")
            ignored (io/file root "holes" "archive" "M-hidden.md")]
        (spit top "# top-level mission")
        (spit nested "# nested mission")
        (.mkdirs (.getParentFile ignored))
        (spit ignored "# outside mission directories")
        (binding [decision/*test-store* (atom {:entries {} :order []})]
          (doseq [id ["M-foo" "M-bar"]]
            (let [d (decision/record! (operator id id))]
              (is (= 1 (:source d)))
              (is (= id (get-in d [:clock :mission-id])))))
          (is (= :unresolvable-target
                 (kept-because (decision/record! (operator "hidden" "M-hidden")))))
          ;; Adding a duplicate also exercises catalog cache invalidation.
          (spit (io/file root "holes" "missions" "M-foo.md") "# duplicate")
          (let [d (decision/record! (operator "duplicate" "M-foo"))]
            (is (= [:clocked :ambiguous 2] [(:status d) (kept-because d) (:source d)]))
            (is (= "M-bar" (:mission-id (clock/current-clock "clock-worker" "clock-session")))))
          (let [d (decision/record! (assoc (operator "duplicate-fresh" "M-foo")
                                           :session-id "fresh-session"))]
            (is (= [:unclocked :ambiguous 4] ((juxt :status :reason :source) d)))))))))

(deftest ^:slow real-futon2-root-resolves-operator-as-attached-agent
  ;; Explicit authority: unconfigured discovery also includes many worktrees.
  ;; The running JVM currently omits futon2 from FUTON3C_REPOS (reported).
  (binding [decision/*repo-roots* {:futon2 "/home/joe/code/futon2"}
            decision/*test-store* (atom {:entries {} :order []})]
    (is (.isFile (io/file "/home/joe/code/futon2/holes/E-operator-as-attached-agent.md")))
    (let [d (decision/record! (assoc (context "real-top-level-excursion")
                                   :mission-id "E-operator-as-attached-agent"))]
      (is (= [:clocked 1] ((juxt :status :source) d)))
      (is (= "E-operator-as-attached-agent" (get-in d [:clock :excursion-id]))))))

(deftest tickets-are-clock-targets
  ;; Joe (2026-09-24): a kimi requisition may name a ticket and its reminder
  ;; asks the caller to clock onto it, so T- docs resolve like M-/E-/C-.
  (with-docs
    (fn [root _ _]
      (let [nested (io/file root "holes" "tickets" "T-fix-thing.md")
            top (io/file root "holes" "T-top-ticket.md")]
        (.mkdirs (.getParentFile nested))
        (spit nested "# ticket")
        (spit top "# top-level ticket")
        (binding [decision/*test-store* (atom {:entries {} :order []})]
          (doseq [id ["T-fix-thing" "T-top-ticket"]]
            (let [d (decision/record! (operator id (str "You requisitioned kimi-1 for " id ".")))]
              (is (= [:clocked 1] ((juxt :status :source) d)))
              (is (= {:campaign-id nil :mission-id nil :excursion-id nil :ticket-id id}
                     (clock/current-clock "clock-worker" "clock-session")))))
          (is (= :unresolvable-target
                 (kept-because (decision/record! (operator "missing" "T-missing")))))
          (is (= "T-fix-thing"
                 (get (do (decision/record! (operator "again" "T-fix-thing"))
                          (clock/evidence-clock-fields "clock-worker" "clock-session"))
                      "clocked-ticket"))))))))

(deftest busy-store-at-session-resolved-is-waited-out
  ;; 2026-10-28 repair iteration 1: META diagnosis refused because one 504
  ;; hit the final :session-resolved decision, which called bare record!.
  (let [backend (atom {:entries {} :order []})
        real-append boundary/append!
        busy {:ok false :error/code :store-unavailable
              :error/message "futon1b busy (HTTP 504): the write was not served and nothing was written"}
        busy-once (atom true)]
    (binding [decision/*test-store* backend decision/*repo-roots* {}
              decision/*store-busy-waits-ms* [0 0 0]]
      (with-redefs [boundary/append! (fn [store entry & more]
                                       (if (and (= :session-resolved
                                                   (get-in entry [:evidence/body :phase]))
                                                (compare-and-set! busy-once true false))
                                         busy
                                         (apply real-append store entry more)))]
        (register! (fn [_ _] {:result "resolved through a 504" :session-id "new-session"}))
        (let [result (reg/invoke-agent! "clock-worker" "continue"
                                       {:turn-id "busy-resolve" :evidence-store backend})]
          (is (true? (:ok result)))
          (is (false? @busy-once) "the busy reply was actually served once")
          (is (some #(= :session-resolved (get-in % [:evidence/body :phase]))
                    (store/query* backend {:query/tags [:clock-decision]}))))))))

(deftest manual-clock-in-turn-may-override-the-current-clock
  ;; C-c C-m only changes the buffer; its next user turn carries :clock-manual.
  (with-docs
    (fn [root _ _]
      (spit (io/file root "holes" "missions" "M-forwarded.md") "# forwarded fixture\n")
      (clock/set-dispatch-mission! "clock-worker" "clock-session" "M-clock-fixture")
      (let [d (decision/decide
               (assoc (operator "manual-clock-in" "Please continue.")
                      :mission-id "M-forwarded" :clock-manual true))]
        (is (= [1 "M-forwarded"] [(:source d) (get-in d [:clock :mission-id])]))))))

(deftest every-clock-source-has-distinct-provenance
  (with-docs
    (fn [root source _]
      (spit (io/file root "holes" "missions" "M-other.md") "# other fixture\n")
      (let [provenance (fn [ctx]
                         (clock/reset-store!)
                         (get-in (decision/decide ctx) [:evidence :provenance]))
            with-current (fn [ctx]
                           (clock/reset-store!)
                           (clock/set-dispatch-mission! "clock-worker" "clock-session"
                                                        "M-clock-fixture")
                           (get-in (decision/decide ctx) [:evidence :provenance]))
            cases
            {:operator-words
             (provenance (operator "prov-operator" "Please work on M-clock-fixture."))
             :requisition
             (provenance (assoc (context "prov-requisition")
                                :text "Requisition: M-clock-fixture -- fixture"))
             :forwarded-fill
             (provenance (assoc (operator "prov-fill" "Please continue.")
                                :mission-id "M-clock-fixture"))
             :manual-clock-in
             (with-current (assoc (operator "prov-manual" "Please continue.")
                                  :mission-id "M-other" :clock-manual true))
             :dispatch-mission
             (with-current (assoc (context "prov-dispatch") :mission-id "M-other"))
             :current
             (with-current (context "prov-current"))
             :inherited
             (provenance (assoc (context "prov-inherited")
                                :inherited-clock {:clock {:mission-id "M-clock-fixture"}
                                                  :evidence {:caller-id "fixture"}}))
             :edited-path
             (provenance (assoc (context "prov-edited") :edited-path (str source)))
             :message-mention
             (provenance (assoc (context "prov-message") :text "Context: M-clock-fixture."))}]
        ;; Each expected key is also its value: making any two decision
        ;; branches report the same provenance breaks this single assertion.
        (is (= (zipmap (keys cases) (keys cases)) cases))))))

(deftest requisition-line-is-read-from-the-head-of-the-file-only
  ;; Review addition (claude-27): a task file embeds its packet, and a packet
  ;; can quote another task's "completed" line. Only the file's own line,
  ;; just under its title, decides.
  (let [completed? @#'futon3c.agency.clock-decision/requisition-completed?
        tmp (fn [text] (doto (java.io.File/createTempFile "E-req" ".md")
                         (.deleteOnExit) (spit text)))]
    (is (true? (completed? (tmp "# E-a\n\n**Requisition:** completed — 2026-12-01, state done\n\nbody\n"))))
    (is (false? (completed? (tmp "# E-b\n\n**Requisition:** in-progress — 2026-12-02\n\n## Packet\n\nprose\n\nmore\n**Requisition:** completed — quoted from another task\n"))))
    (is (false? (completed? (tmp "# M-c\n\nno requisition line\n"))))))

