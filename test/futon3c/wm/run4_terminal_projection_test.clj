(ns futon3c.wm.run4-terminal-projection-test
  (:require [clojure.edn :as edn]
            [futon3c.wm.run4-terminal-evidence :as evidence]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [futon2.aif.c-fold-config :as digest]
            [futon3c.wm.run4-terminal-projection :as sut]
            [futon3c.wm.run4-historical-projection :as historical]
            [futon3c.wm.runner-service :as service]))

(def pin {:sha256 (apply str (repeat 64 "a")) :series-id "RUN4"
          :trial-id :outer-loop :mission-id "M-run4" :action {:type :mission}})
(def checkpoints
  {:selection {:judgment {:outcome :ok}
               :ground {:kind :policy-selection :run4/task-pin pin}}
   :construction {:judgment {:run4/task-pin pin} :ground {:kind :construction}}
   :dispatch {:judgment {:agent "zai-2" :availability :invoke-ready
                         :job-id "author-1"}
              :ground {:kind :agency-dispatch}}
   :build {:judgment {:commits ["abc"]
                      :validation {:approved? true :review-job "reviewer-1"
                                   :review-gate {:required? true :executed? true
                                                 :tool-events 2 :passed? true}}}
           :ground {:kind :build}}
   :adjudication {:judgment {:build-match {:review-approved? true}
                             :dial {:moved? true}}
                  :ground {:kind :authoritative-substrate-discharge}}})

(defn delete-tree! [root]
  (doseq [f (reverse (file-seq root))] (io/delete-file f true)))

(defn fixture [f]
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "run4-terminal" (make-array java.nio.file.attribute.FileAttribute 0)))
        projections (io/file root "projections")
        bindings (io/file root "bindings")
        run-record (io/file root "run.edn")]
    (.mkdirs projections) (.mkdirs bindings)
    (spit run-record (str (pr-str {:run/id "run-1" :click/id "click-1"
                                   :run4/task-pin pin}) "\n"))
    (try
      (f {:root root :projections (.getPath projections) :bindings (.getPath bindings)
          :run-record (.getPath run-record)
          :result {:run/id "run-1" :attempt-id "internal-1"
                   :outcome :grounded-change :checkpoints checkpoints
                   :data {:commit "abc" :author-job {:job-id "author-1"}
                          :review-job {:job-id "reviewer-1"}
                          :witness {:resolved? true :dial-moved? true}}
                   :run-record (.getPath run-record)}})
      (finally (delete-tree! root)))))

(deftest persists-versioned-source-bound-projection-and-digest
  (fixture
   (fn [{:keys [projections result]}]
     (let [{:keys [path sha256]} (sut/persist! projections "click-1" result)
           value (read-string (slurp path))]
       (is (= :wm-run4-terminal-projection-v1 (:schema value)))
       (is (= ["click-1" "run-1" "internal-1"]
              ((juxt :click/id :run/id :attempt/id) value)))
       (is (= pin (:run4/task-pin value)))
       (is (= :grounded-change (:outcome value)))
       (is (= #{:selection :construction :dispatch :build :adjudication}
              (set (keys (:checkpoints value)))))
       (is (= sha256 (digest/sha256 (pr-str value))))
       (is (= {:kind nil :stage nil} (:failure value)))
       (is (= true (get-in value [:checkpoints :build :judgment
                                  :validation :approved?])))
       (is (= {:resolved? true :dial-moved? true}
              (select-keys (get-in value [:evidence :grounding-witness])
                           [:resolved? :dial-moved?])))))))

(deftest legacy-opt-out-is-byte-and-write-free
  (fixture
   (fn [{:keys [projections result]}]
     (let [legacy (assoc result :checkpoints {})]
       (is (nil? (sut/persist! projections "click-1" legacy)))
       (is (empty? (seq (.listFiles (io/file projections)))))))))

(deftest present-malformed-run4-pin-is-not-a-legacy-opt-out
  (fixture
   (fn [{:keys [projections result]}]
     (doseq [bad [nil false {:sha256 "bad"}]]
       (let [bad-result (assoc-in result
                                  [:checkpoints :selection :ground :run4/task-pin]
                                  bad)]
         (is (= :malformed-returned-evidence
                (:reason (try (sut/persist! projections "click-1" bad-result) nil
                              (catch clojure.lang.ExceptionInfo e (ex-data e)))))))))))

(deftest malformed-returned-evidence-names-the-fields-that-failed
  (fixture
   (fn [{:keys [projections result]}]
     (let [refusal (fn [click-id r]
                     (try (sut/persist! projections click-id r) nil
                          (catch clojure.lang.ExceptionInfo e
                            (select-keys (ex-data e) [:reason :failed]))))]
       (is (= {:reason :malformed-returned-evidence :failed [:attempt-id]}
              (refusal "click-1" (dissoc result :attempt-id))))
       (is (= {:reason :malformed-returned-evidence :failed [:outcome :data]}
              (refusal "click-1" (-> result (assoc :outcome "grounded-change")
                                     (dissoc :data)))))
       (is (= {:reason :malformed-returned-evidence :failed [:selection-task-pin]}
              (refusal "click-1" (assoc-in result
                                           [:checkpoints :selection :ground :run4/task-pin]
                                           {:sha256 "bad"}))))
       (is (= {:reason :malformed-returned-evidence :failed [:click-id]}
              (refusal "" result)))))))

(deftest validated-and-hashed-run-record-is-one-byte-snapshot
  (fixture
   (fn [{:keys [result run-record]}]
     (let [actual (slurp run-record)
           value (with-redefs [clojure.core/slurp
                               (fn [& _] "{:run/id \"different-second-read\"}")]
                   (sut/projection "click-1" result))]
       (is (= "run-1" (:run/id value)))
       (is (= (digest/sha256 actual)
              (get-in value [:source :run-record-sha256])))))))

(deftest malformed-mismatched-truncated-and-conflicting-evidence-refuses
  (fixture
   (fn [{:keys [projections result run-record]}]
     (testing "missing returned identity"
       (is (= :malformed-returned-evidence
              (:reason (try (sut/persist! projections "click-1"
                                           (dissoc result :attempt-id)) nil
                            (catch clojure.lang.ExceptionInfo e (ex-data e)))))))
     (testing "run binding mismatch"
       (is (= :run-record-binding-mismatch
              (:reason (try (sut/persist! projections "wrong" result) nil
                            (catch clojure.lang.ExceptionInfo e (ex-data e)))))))
     (testing "truncated source"
       (spit run-record "{")
       (is (= :unreadable-source
              (:reason (try (sut/persist! projections "click-1" result) nil
                            (catch clojure.lang.ExceptionInfo e (ex-data e))))))))))

(deftest failed-write-and-replay-conflict-never-return-a-projection-reference
  (fixture
   (fn [{:keys [projections result]}]
     (is (thrown? clojure.lang.ExceptionInfo
                  (binding [sut/*atomic-write!* (fn [& _]
                                                  (throw (ex-info "write failed" {})))]
                    (sut/persist! projections "click-1" result))))
     (let [{:keys [path]} (sut/persist! projections "click-1" result)]
       (spit path (pr-str (assoc (read-string (slurp path)) :outcome :other)))
       (is (= :projection-replay-conflict
              (:reason (try (sut/persist! projections "click-1" result) nil
                            (catch clojure.lang.ExceptionInfo e (ex-data e))))))))))

(deftest ordinary-binding-does-not-publish-run4-projections
  (fixture
   (fn [{:keys [root bindings]}]
     (let [record (io/file root "verified-run.edn")
           ordinary {:attempt-id "attempt-verified" :outcome :grounded-change
                     :run/id "run-verified" :run-record (.getPath record)}
           refusal {:status :refused :stage :ordinary-ingress :refusal-case :refused
                    :reason :no-entry-field-choice
                    :details {:detail :no-layer-1-chooser :futon0-sha "fixture-head"
                              :counts {:ids 1 :admitted 1 :selectable 1 :selectable-with-p1 0}}}
           pinned (assoc-in (assoc refusal :run4/task-pin nil)
                            [:checkpoints :selection :ground :run4/task-pin] nil)
           historical-action (assoc-in refusal [:checkpoints :selection :ground :run4/enacted-action]
                                       {:type :revalidate-historical-repair})
           calls (atom [])]
       (spit record (pr-str {:run/id "run-verified" :click/id "ordinary"}))
       (binding [service/*click-run-binding-dir* bindings]
         (with-redefs [sut/persist! (fn [& _] (swap! calls conj :terminal) nil)
                       historical/persist! (fn [& _] (swap! calls conj :historical) nil)
                       service/admit-ordinary-click-trigger!
                       (fn [_] (throw (ex-info "Unexpected admission" {})))]
           (let [request (assoc pinned :ordinary-click/issue! (constantly nil))
                 refused (try (service/click! request)
                              (catch clojure.lang.ExceptionInfo e (ex-data e)))]
             (is (= {:status 400 :error :wm-click-run4-pin-refused :fields [:run4/task-pin]}
                    refused)))
           (doseq [[click-id result status record-status]
                   [["ordinary" ordinary :verified :present]
                    ["refusal" refusal :absent :absent]
                    ["pin" pinned :absent :absent]
                    ["historical" historical-action :absent :absent]]]
             (let [binding (#'service/persist-click-run-binding! click-id result)
                   stored (edn/read-string (slurp (:path binding)))]
               (is (= click-id (:click/id stored)))
               (is (= status (:binding-status stored)))
               (is (= record-status (:run-record-status stored)))
               (is (= (select-keys result [:status :reason])
                      (or (:runtime-disposition stored) {})))
               (is (not-any? #(contains? stored %)
                             [:run4/terminal-projection :run4/historical-projection]))))
           (is (empty? @calls) (pr-str @calls))))))))

(deftest captured-f11-unreached-checkpoints-roundtrip
  ;; Captured verbatim from both real cohort files; pins are not regenerated.
  (doseq [{:keys [version phase cell pin]}
          (edn/read-string (slurp "test/fixtures/run4/f11-not-reached.edn"))]
    (testing version
      (fixture
       (fn [{:keys [result run-record projections]}]
         (spit run-record (pr-str {:run/id "run-1" :click/id "click-1" :run4/task-pin pin}))
         (let [result (-> result
                          (assoc :outcome (get-in cell [:sorry :outcome]))
                          (assoc-in [:checkpoints :selection :ground :run4/task-pin] pin)
                          (assoc-in [:checkpoints :construction :judgment :run4/task-pin] pin)
                          (assoc-in [:checkpoints phase] cell))
               ref (sut/persist! projections "click-1" result)
               projected (edn/read-string (slurp (:path ref)))]
           (is (= (assoc (:sorry cell) :status :not-reached)
                  (get-in projected [:checkpoints phase])))
           (is (= pin (:run4/task-pin projected)))
           (is (= :wm-run4-terminal-projection-v2 (:schema projected)))
           (is (#'evidence/projection-schema? projected))
           (is (not (#'evidence/complete-grounded-change? projected)))
           (is (not= :succeeded (:task-result (#'evidence/classify projected ref))))
           (is (not (#'evidence/projection-schema?
                     (assoc projected :schema :wm-run4-terminal-projection-v1))))))))))

(deftest absent-and-completed-checkpoints-remain-distinct
  (fixture
   (fn [{:keys [result]}]
     (let [completed (sut/projection "click-1" result)
           absent (sut/projection "click-1" (update result :checkpoints dissoc :build))]
       (is (= :present (get-in completed [:checkpoints :build :status])))
       (is (= {:status :absent :reason :checkpoint-not-returned}
              (get-in absent [:checkpoints :build])))
       (is (#'evidence/projection-schema? completed))
       (is (#'evidence/projection-schema? absent))))))

(deftest malformed-unreached-and-conflicting-pins-still-refuse
  (fixture
   (fn [{:keys [result]}]
     (doseq [cell [{:sorry nil} {:sorry :no}
                  {:sorry {:kind :not-reached-build}}
                  {:sorry {:outcome :build-failed}}
                  {:sorry {:outcome "build-failed" :kind :not-reached-build}}
                  {:sorry {:outcome :build-failed :kind :not-reached-build :extra true}}
                  {:sorry {:outcome :build-failed :kind :not-reached-build} :judgment {}}
                  {:sorry {:outcome :build-failed :kind :not-reached-build} :ground {}}]]
       (is (= :malformed-checkpoint
              (:reason (try (sut/projection "click-1" (assoc-in result [:checkpoints :build] cell))
                            (catch clojure.lang.ExceptionInfo e (ex-data e)))))))
     (is (= :run-record-binding-mismatch
            (:reason (try (sut/projection "wrong-click" result)
                          (catch clojure.lang.ExceptionInfo e (ex-data e))))))
     (is (= :conflicting-task-pin-checkpoints
            (:reason (try (sut/projection "click-1"
                                         (assoc-in result [:checkpoints :construction :judgment
                                                           :run4/task-pin :trial-id] :different))
                          (catch clojure.lang.ExceptionInfo e (ex-data e))))))))
)
