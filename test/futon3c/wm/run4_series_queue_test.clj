(ns futon3c.wm.run4-series-queue-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [futon2.aif.c-fold-config :as digest]
            [futon3c.wm.run4-series-queue :as queue]))

(defn- temp-root []
  (.toFile (java.nio.file.Files/createTempDirectory
            "run4-queue" (make-array java.nio.file.attribute.FileAttribute 0))))
(defn- delete-tree! [root]
  (doseq [f (reverse (file-seq root))] (io/delete-file f true)))

(defn- fixture [root id]
  (let [authority (doto (io/file root "authority") .mkdir)
        state (doto (io/file root "state") .mkdir)
        visible (doto (io/file root "visibility") .mkdir)
        manifest-text (pr-str {:schema :wm/run4-series-pin-v1 :series-id "series-1"
                               :status :frozen :order :ordinal
                               :stop-rule :attempt-each-once-even-after-fail-or-block
                               :casting {:author "codex-10" :reviewer "codex-12"
                                         :repair-reviewer "codex-12"}
                               :source-pins [{:path "source" :sha256 (apply str (repeat 64 "a"))}]
                               :trials [{:ordinal 1 :trial-id "task-1" :attempt-id "attempt-1"
                                         :pin-sha256 (apply str (repeat 64 "b"))
                                         :packet {:path "task" :sha256 (apply str (repeat 64 "b"))}}]})
        manifest (io/file authority "series.edn")
        _ (spit manifest manifest-text)
        manifest-sha (digest/sha256 manifest-text)
        cohort-sha (apply str (repeat 64 "c"))
        server {:run4 {:enabled? true
                       :casting {:author "codex-10" :reviewer "codex-12"
                                 :repair-reviewer "codex-12"}
                       :execution-cohort {:cohort-id :cohort-1 :sha256 cohort-sha}
                       :series {:enabled? true :manifest-root (.getPath authority)
                                :manifest-ref "series.edn"
                                :manifest-sha256 manifest-sha
                                :manifest-allowlist #{"series.edn"}}}}
        config {:queue-id id :state-root (.getPath state)
                :visibility-file (.getPath (io/file visible "queue.json"))
                :interval-ms 600000 :await-timeout-ms 1000
                :entries [{:entry-id "entry-1" :series-id "series-1"
                           :server-config server :headers {"authorization" "Bearer fixture"}
                           :request {:run4-series-ref "series.edn"}
                           :manifest-sha256 manifest-sha :cohort-id :cohort-1
                           :cohort-sha256 cohort-sha}]}]
    config))

(deftest queue-exposes-only-passive-status
  (let [publics (ns-publics 'futon3c.wm.run4-series-queue)]
    (is (empty? (select-keys publics '[start! recover! resume! tick! stop!]))))
  (let [root (temp-root)
        config (fixture root "status-queue")
        state-file (io/file (:state-root config) "queue-state.edn")
        flight {:entry-id "entry-1" :click-id "click-1"}
        state (assoc (queue/read-state! config)
                     :status :held :reason :terminal-evidence-incomplete
                     :in-flight flight)]
    (try
      (spit state-file (pr-str state))
      (is (= {:schema "wm/run4-series-queue-visibility-v1"
              :queue_id "status-queue"
              :controller_state "held"
              :updated_at (:updated-at state)
              :hold_reason "terminal-evidence-incomplete"
              :target {:entry_id "entry-1" :series_id "series-1"
                       :manifest_sha256 (get-in config [:entries 0 :manifest-sha256])}
              :assigned_roles {:author "codex-10" :reviewer "codex-12"
                               :repair_reviewer "codex-12"}
              :active_actors []
              :in_flight flight}
             (queue/status config)))
      (is (= state (queue/read-state! config)))
      (is (not (.exists (io/file (:visibility-file config)))))
      (finally (delete-tree! root)))))

(deftest corrupt-state-authority-and-source-drift-controls
  (let [root (temp-root) config (fixture root "corrupt-queue")
        state-file (io/file (:state-root config) "queue-state.edn")]
    (try
      (spit state-file (pr-str (queue/read-state! config)))
      (testing "changed server authority cannot inherit the old cursor"
        (is (= :state-invalid
               (try (queue/read-state!
                     (assoc-in config [:entries 0 :server-config :run4 :binding-root]
                               "/different-authority"))
                    nil (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))))
      (testing "cursor movement requires exact completed-entry provenance"
        (let [state (read-string (slurp state-file))]
          (spit state-file (pr-str (assoc state :in-flight
                                          {:entry-id "entry-1" :click-id 7})))
          (is (= :state-invalid
                 (try (queue/read-state! config) nil
                      (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))))
          (spit state-file (pr-str (assoc state :cursor 1)))
          (is (= :state-invalid
                 (try (queue/read-state! config) nil
                      (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))))))
      (testing "a state path that is not a regular file refuses"
        (io/delete-file state-file)
        (.mkdir state-file)
        (is (= :state-not-regular-file
               (try (queue/read-state! config) nil
                    (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))))
      (finally (delete-tree! root)))))

(deftest strict-manifest-authority
  (let [root (temp-root) config (fixture root "authority-queue")]
    (try
      (testing "manifest authority cannot be replaced by a caller path or digest"
        (is (thrown? clojure.lang.ExceptionInfo
                     (queue/validate-config!
                      (assoc-in config [:entries 0 :manifest-sha256]
                                (apply str (repeat 64 "d")))))))
      (finally (delete-tree! root)))))

(def ^:private retired-namespaces
  (map #(str "futon3c.wm.run4-" %)
       ["execution-cohort" "codex-fold" "historical-verification"]))

(defn- retired-references [source]
  (let [queue-ns "futon3c.wm.run4-series-queue"
        aliases (map second (re-seq #"futon3c\.wm\.run4-series-queue\s+:as\s+([^\s\]]+)" source))
        stops (set (map #(str % "/stop!") (conj aliases queue-ns)))
        tokens (re-seq #"[\w.!+?*/-]+" source)]
    (concat
     (for [token tokens
           ns-name retired-namespaces
           :when (or (= token ns-name) (str/starts-with? token (str ns-name "/")))]
       token)
     (filter stops tokens)
     (for [[_ name] (re-seq
                     #"futon3c\.wm\.run4-series-queue\s+(?::as\s+[^\s\]]+\s+)?:refer\s+\[([^\]]*)\]"
                     source)
           :when (some #{"stop!"} (re-seq #"[\w!-]+" name))]
       "stop!"))))

(deftest no-retired-run4-ports-or-queue-stop
  (let [roots ["src" "dev" "test"]
        files (for [root roots
                    file (file-seq (io/file root))
                    :when (and (.isFile file)
                               (re-find #"\.(clj|cljc|cljs|bb)$" (.getName file)))]
                file)
        hits (for [file files
                   reference (retired-references (slurp file))]
               [(.getPath file) reference])]
    (is (every? #(.isDirectory (io/file %)) roots))
    (is (empty? hits) (pr-str hits))
    (is (empty? (retired-references
                 "[futon3c.wm.run4-series-queue :as q] (q/status config)")))
    (is (seq (retired-references
              (str "[futon3c.wm.run4-series-queue :as q] (q/" "stop! config)"))))
    (is (seq (retired-references
              (str "(requiring-resolve '" (first retired-namespaces) "/validate-and-preflight!)"))))))
