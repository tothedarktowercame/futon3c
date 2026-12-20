(ns futon3c.agency.pattern-use-catchup-test
  (:require [clojure.test :refer [deftest is]]
            [futon3c.agency.pattern-maintenance :as maintenance]
            [futon3c.agency.pattern-use-catchup :as sut]
            [futon3c.xiang.turn-store :as turn-store]))

(def now (java.time.Instant/parse "2026-12-20T12:00:00Z"))

(defn- temp-store []
  (turn-store/store
   (str (java.nio.file.Files/createTempDirectory
         "pattern-use-catchup-"
         (make-array java.nio.file.attribute.FileAttribute 0)))))

(defn- turn [reply]
  {:origin "operator" :agent_id "claude-67" :session_id "session-a"
   :created_at "2026-12-20T10:00:00Z" :reply_at "2026-12-20T10:01:00Z"
   :analysis_status "analyzed" :source_text "operator text" :reply_text reply
   :evidence_id "e-turn"
   :lu_ranked {:candidate_ids ["p/a"]}
   :proposed_patterns
   [{:patterns ["~p/a"] :shown_source "驴/previous-round"
     :shown_text {:pattern "p/a" :path "p/a.flexiarg" :sha256 "shown"}
     :shown_candidates [{:pattern "p/a" :path "p/a.flexiarg" :sha256 "shown"}]}]})

(defn- execute [store & {:as more}]
  (sut/reprocess! (merge {:turn-store store :graph-store :unused
                          :focus-turn-ids #{"turn-a"} :now now
                          :feedback-plan-fn (fn [& _] {:rows [:would-write]})}
                         more)))

(deftest labelled-named-use-is-reparsed-and-an-existing-line-is-untouched
  (let [store (temp-store)]
    (turn-store/write-record-id!
     store "turn-a"
     (assoc (turn "candidate: Pattern p/a: adapted — narrower")
            :pattern_use {:source "named" :pattern "p/a"}))
    (turn-store/write-record-id!
     store "turn-b"
     (assoc (turn "Pattern p/a: applied — used")
            :pattern_use {:source "line" :pattern "p/a" :outcome "applied"}))
    (let [rows (:rows (execute store))
          a (first (filter #(= "turn-a" (:turn-id %)) rows))
          b (first (filter #(= "turn-b" (:turn-id %)) rows))]
      (is (= :would-write (:status a)))
      (is (= "adapted" (:outcome a)))
      (is (true? (get-in a [:proposed-use :catch-up?])))
      (is (= sut/parser-commit (get-in a [:proposed-use :parser-commit])))
      (is (= :withheld (get-in a [:maintenance :status])))
      (is (= :unchanged (:status b)))
      (is (= {:source "line" :pattern "p/a" :outcome "applied"}
             (:pattern_use (turn-store/read-record store "turn-b")))))))

(deftest absent-focus-is-listed-and-does-not-write-a-record
  (let [store (temp-store)
        before (turn "candidate: Pattern p/a: rejected — wrong scope")]
    (turn-store/write-record-id! store "turn-a" before)
    (let [result (execute store :focus-turn-ids #{} :write? true
                       :feedback-write-fn (fn [& _]
                                            (throw (AssertionError. "write called"))))]
      (is (= :focus-header-absent (get-in result [:rows 0 :status])))
      (is (= before (turn-store/read-record store "turn-a"))))))

(deftest enabled-text-consumer-refuses-the-whole-run
  (let [store (temp-store)]
    (binding [maintenance/*text-consumer-enabled?* true]
      (is (= :text-consumer-gate-on
             (:reason (ex-data (try (execute store)
                                    (catch clojure.lang.ExceptionInfo e e)))))))))

(deftest write-mode-is-idempotent-by-turn-and-pattern
  (let [store (temp-store) writes (atom 0)]
    (turn-store/write-record-id!
     store "turn-a" (turn "candidate: Pattern p/a: adapted — used it narrowly"))
    (let [opts {:write? true
                :feedback-config {}
                :feedback-write-fn (fn [_ turn]
                                     (swap! writes inc)
                                     {:written (str "feedback/" (:id turn) "/"
                                                    (get-in turn [:pattern_use :pattern]))})}
          first-run (execute store opts)
          second-run (execute store opts)
          saved (turn-store/read-record store "turn-a")]
      (is (= {:written 1} (:write-results first-run)))
      (is (empty? (:write-results second-run)))
      (is (= 1 @writes))
      (is (= "line" (get-in saved [:pattern_use :source])))
      (is (= "turn-a|p/a" (get-in saved [:pattern_use :catch-up/key])))
      (is (= "withheld" (get-in saved [:pattern_maintenance :status]))))))
