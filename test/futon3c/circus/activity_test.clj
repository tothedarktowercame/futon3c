(ns futon3c.circus.activity-test
  "Core behaviour of futon3c.circus.activity plus one test per wired site
   (E-circus-in-practice packet 2): the animal's counter rises while its
   work runs and lands :ok afterwards."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [futon3c.agency.dog-provider :as dog]
            [futon3c.agency.pattern-use :as pattern-use]
            [futon3c.arxana.pattern-proposals :as proposals]
            [futon3c.circus.activity :as activity]
            [futon3c.xiang.lu-rerank :as lu]
            [futon3c.xiang.ma-occurrence :as mo]
            [futon3c.xiang.turn-service :as turn-service]
            [futon3c.xiang.turn-store :as ts]))

(use-fixtures :each
  (fn [f]
    (activity/reset-activity!)
    (try (f) (finally (activity/reset-activity!)))))

(defn- temp-store [prefix]
  (ts/store (str (java.nio.file.Files/createTempDirectory
                  prefix (make-array java.nio.file.attribute.FileAttribute 0)))))

(defn- operator-record!
  [store id over]
  (ts/write-record-id!
   store id
   (merge {:origin "operator" :agent_id "claude-3" :session_id "sess-1"
           :turn_id id :created_at "2027-01-01T00:00:00Z"
           :source_text (str "operator words of " id " that a verbatim quote can be taken from")
           :reply_text "reply words"}
          over))
  store)

;; ------------------------------------------------------------------- core

(deftest in-flight-is-one-while-the-body-blocks
  (let [entered (promise)
        release (promise)
        f (future
            (activity/with-activity :dog
              (deliver entered :in)
              @release))]
    @entered
    (is (= 1 (get-in (activity/snapshot) [:dog :in-flight])))
    (is (some? (get-in (activity/snapshot) [:dog :last-start-ms])))
    (deliver release :done)
    @f
    (let [dog (get (activity/snapshot) :dog)]
      (is (= 0 (:in-flight dog)))
      (is (= :ok (get-in dog [:last-outcome :status])))
      (is (= [[(:last-end-ms dog) true]] (:recent dog))))))

(deftest a-throwing-body-decrements-records-failed-and-rethrows
  (is (thrown? clojure.lang.ExceptionInfo
               (activity/with-activity :ma (throw (ex-info "boom" {})))))
  (let [ma (get (activity/snapshot) :ma)]
    (is (= 0 (:in-flight ma)))
    (is (= :failed (get-in ma [:last-outcome :status])))
    (is (= "boom" (get-in ma [:last-outcome :error])))
    (is (= [[(:last-end-ms ma) false]] (:recent ma)))))

(deftest record-failure-shows-in-snapshot
  (activity/record-failure! :hou "mentions/source_text")
  (let [hou (get (activity/snapshot) :hou)]
    (is (= 0 (:in-flight hou)) "no span was opened")
    (is (= :failed (get-in hou [:last-outcome :status])))
    (is (= "mentions/source_text" (get-in hou [:last-outcome :error])))
    (is (= [[(:last-end-ms hou) false]] (:recent hou)))))

(deftest pairs-older-than-fifteen-minutes-are-pruned
  (let [state-var #'futon3c.circus.activity/!state
        old-ms (- (System/currentTimeMillis) (* 16 60 1000))]
    (swap! @state-var assoc-in [:lu :recent] [[old-ms true]])
    (activity/record-failure! :lu "lu/listener-error rerank")
    (let [recent (get-in (activity/snapshot) [:lu :recent])]
      (is (= 1 (count recent)))
      (is (= false (second (first recent))))
      (is (nil? (some #(when (= old-ms (first %)) %) recent))
          "the 16-minute-old pair is pruned on write"))))

(deftest a-typed-receipt-inside-a-span-flips-the-spans-outcome
  ;; 狗's failure-receipt! does not throw; the span must still end :failed.
  (activity/with-activity :dog
    (activity/record-failure! :dog "dog/bury-error"))
  (let [dog (get (activity/snapshot) :dog)]
    (is (= :failed (get-in dog [:last-outcome :status])))
    (is (= "dog/bury-error" (get-in dog [:last-outcome :error])))
    (is (= 1 (count (:recent dog))) "one pair, written when the span ends")
    (is (= false (second (first (:recent dog)))))))

(deftest a-receipt-failure-marks-only-its-own-concurrent-span
  ;; Span A records a receipt failure while span B (same animal, another
  ;; thread) is running; B then ends first.  B must end :ok, A :failed.
  (let [a-failed (promise) b-done (promise) a-go (promise)
        fa (future (activity/with-activity :dog
                     @a-go
                     (activity/record-failure! :dog "dog/bury-error")
                     (deliver a-failed true)
                     @b-done))
        fb (future (activity/with-activity :dog
                     (deliver a-go true)
                     @a-failed
                     :b-ok))]
    (is (= :b-ok (deref fb 5000 :timeout)))
    (is (= :ok (get-in (activity/snapshot) [:dog :last-outcome :status]))
        "B's outcome is not taken over by A's receipt failure")
    (deliver b-done true)
    (deref fa 5000 :timeout)
    (let [dog (get (activity/snapshot) :dog)]
      (is (= 0 (:in-flight dog)))
      (is (= [true false] (mapv second (:recent dog))))
      (is (= :failed (get-in dog [:last-outcome :status]))))))

;; ---------------------------------------------------------------- wiring

(deftest lu-counter-rises-while-rank-one-runs
  (let [store (temp-store "lu-activity-")
        seen (atom nil)]
    (operator-record! store "turn-lu-act" {})
    (with-redefs [lu/embedding-top (fn [& _] ["f/one" "f/two" "f/three"])
                  lu/load-graph (constantly nil)
                  proposals/write! (fn [& _] {:written 0})]
      (lu/handle-event {:store store :off-switch "/does/not/exist"
                        :ask (fn [_]
                               (reset! seen (get-in (activity/snapshot) [:lu :in-flight]))
                               {:failure_kind "model/quota" :http_status 429})}
                       {:event :recorded :id "turn-lu-act"}))
    (is (= 1 @seen) "in-flight is 1 inside the rerank")
    (let [lu-state (get (activity/snapshot) :lu)]
      (is (= 0 (:in-flight lu-state)))
      (is (= :ok (get-in lu-state [:last-outcome :status]))
          "a typed model failure is still a completed 驴 run"))))

(deftest dog-counter-rises-while-prepare-async-runs
  (let [store (temp-store "dog-activity-")
        seen (atom nil)
        record-id "turn-dog-act1"]
    (operator-record! store record-id {})
    (dog/prepare-async!
     {:store store :off-switch "/does/not/exist"
      :request-fn (fn [_url]
                    (reset! seen (get-in (activity/snapshot) [:dog :in-flight]))
                    {:items []})}
     record-id)
    (loop [n 0]
      (when (and (nil? (dog/cached-recall record-id)) (< n 200))
        (Thread/sleep 10) (recur (inc n))))
    (is (some? (dog/cached-recall record-id)) "the recall was published")
    (is (= 1 @seen) "in-flight is 1 inside the recall")
    (let [dog-state (get (activity/snapshot) :dog)]
      (is (= 0 (:in-flight dog-state)))
      (is (= :ok (get-in dog-state [:last-outcome :status]))))))

(deftest ma-counter-rises-while-verdict-runs
  (let [store (temp-store "ma-activity-")
        seen (atom nil)]
    (operator-record! store "turn-ma-act" {:lu_ranked {:ranked [{:id "f/pat" :rank 1}]}})
    (with-redefs-fn {#'futon3c.xiang.ma-occurrence/verdict-map
                     (fn [& _]
                       (reset! seen (get-in (activity/snapshot) [:ma :in-flight]))
                       {:version 1 :at "fixture-at" :reader "fixture"
                        :window [] :model_outcome {:failure_kind nil :batches []}
                        :patterns [{:pattern "f/pat" :status "void"}]})}
      (fn []
        (mo/verdict! {:store store
                      :proposal-reader
                      (fn [_ record]
                        {:ids (mapv (fn [r] (str (:id r)))
                                    (get-in record [:lu_ranked :ranked]))})}
                     "turn-ma-act")))
    (is (= 1 @seen) "in-flight is 1 inside the verdict")
    (let [ma-state (get (activity/snapshot) :ma)]
      (is (= 0 (:in-flight ma-state)))
      (is (= :ok (get-in ma-state [:last-outcome :status]))))))

(deftest hou-counter-rises-while-focus-write-runs
  (let [store (temp-store "hou-activity-")
        seen (atom nil)
        write-hou @#'turn-service/write-hou-with-retry!]
    (operator-record! store "turn-hou-act" {:analysis_status "analyzed"})
    (write-hou {:config {:store store
                         :hou-enabled? true
                         :hou-writer! (fn [_cfg _turn]
                                        (reset! seen (get-in (activity/snapshot) [:hou :in-flight]))
                                        {:written {:id "hou/focus/fake"}})
                         :hou-config {}
                         :schedule! (fn [_delay thunk] (thunk))}}
               {:id "turn-hou-act"} nil)
    (is (= 1 @seen) "in-flight is 1 inside the focus write")
    (let [hou-state (get (activity/snapshot) :hou)]
      (is (= 0 (:in-flight hou-state)))
      (is (= :ok (get-in hou-state [:last-outcome :status]))))))

(deftest hou-counter-rises-while-feedback-write-runs
  (let [store (temp-store "hou-fb-activity-")
        seen (atom nil)]
    (operator-record! store "turn-hou-fb"
                      {:analysis_status "analyzed"
                       :pattern_use {:source "line" :pattern "x/y"
                                     :outcome "applied" :text "yes"}})
    (let [write-feedback @#'pattern-use/write-feedback!]
      (write-feedback {:store store
                       :feedback-config {}
                       :feedback-writer (fn [_cfg _turn]
                                          (reset! seen (get-in (activity/snapshot) [:hou :in-flight]))
                                          {:written "feedback/turn-hou-fb"})}
                      store "turn-hou-fb" [0]))
    (is (= 1 @seen) "in-flight is 1 inside the feedback write")
    (let [hou-state (get (activity/snapshot) :hou)]
      (is (= 0 (:in-flight hou-state)))
      (is (= :ok (get-in hou-state [:last-outcome :status]))))))
