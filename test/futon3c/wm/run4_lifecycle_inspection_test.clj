(ns futon3c.wm.run4-lifecycle-inspection-test
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [futon2.aif.c-fold-config :as digest]
            [futon3c.transport.http :as http]
            [futon3c.wm.run4-historical-projection :as historical]
            [futon3c.wm.run4-report-service :as report]
            [futon3c.wm.run4-run-visibility :as visibility]
            [futon3c.wm.run4-series-controller :as controller]
            [futon3c.wm.run4-series-queue :as queue]
            [futon3c.wm.run4-series-service :as service]
            [futon3c.wm.run4-terminal-evidence :as terminal]
            [futon3c.wm.run4-trusted-entry :as trusted])
  (:import (java.nio.file Files)
           (java.security MessageDigest)))

(def ^:private packet "holes/labs/wm-contract/runs/RUN4-U88-codex20-v2-2026-09-11")
(def ^:private records "/home/joe/run4/U88-codex20-v2-20260911")

(defn- copy-tree! [source target]
  (doseq [file (file-seq (io/file source))]
    (let [path (.relativize (.toPath (io/file source)) (.toPath file))
          dest (io/file target (str path))]
      (if (.isDirectory file)
        (.mkdirs dest)
        (do (io/make-parents dest)
            (io/copy file dest))))))

(defn- tree-hash [root]
  (let [entries (for [file (file-seq root) :when (.isFile file)]
                  [(str (.relativize (.toPath root) (.toPath file)))
                   (format "%064x"
                           (BigInteger. 1 (.digest (MessageDigest/getInstance "SHA-256")
                                                   (Files/readAllBytes (.toPath file)))))])]
    (digest/sha256 (pr-str (into (sorted-map) entries)))))

(defn- fixture-config [root token]
  (let [template (edn/read-string (slurp (io/file packet "server-config.disabled.edn")))
        stores (into {} (for [[k path] (:stores template)]
                          [k (.getPath (io/file root (.getName (io/file path))))]))
        local (-> template
                  (assoc :authority-root (.getPath (io/file root "authority")) :stores stores)
                  (assoc-in [:reserved-unwired :control-map-root] (.getPath root)))]
    {:run4 {:enabled? true :operator "Joe" :casting (:casting local)
            :bearer-token token
            :pin-root (:authority-root local) :pin-allowlist (:pin-allowlist local)
            :source-root (:authority-root local) :source-allowlist (:source-allowlist local)
            :admission-root (:controller-and-admission stores)
            :acceptance (:reserved-unwired local)
            :resolve-mission (fn [_] (throw (ex-info "Unexpected live mission lookup" {})))
            :action-admissible? (fn [& _] (throw (ex-info "Unexpected dispatch check" {})))
            :series {:enabled? true :manifest-root (:authority-root local)
                     :manifest-ref (get-in local [:manifest :ref])
                     :manifest-allowlist #{(get-in local [:manifest :ref])}
                     :manifest-sha256 (get-in local [:manifest :sha256])
                     :controller-root (:controller-and-admission stores)
                     :binding-root (:bindings stores) :projection-root (:projections stores)
                     :run-record-root (:run-records stores)
                     :visibility-root (:visibility stores) :visibility-enabled? true
                     :recording-root (:recordings stores) :recording-enabled? true}}}))

(defn- relocated-queue [root config headers]
  (let [installation (edn/read-string (slurp (io/file packet "queue.disabled.edn")))
        state (edn/read-string (slurp (io/file root "queue/queue-state.edn")))
        dir (doto (io/file root "relocated-queue") .mkdir)
        entry (-> (:entry installation)
                  (dissoc :manifest-ref)
                  (assoc :server-config (assoc-in config [:run4 :execution-cohort]
                                                 {:cohort-id (get-in installation [:entry :cohort-id])
                                                  :sha256 (get-in installation [:entry :cohort-sha256])})
                         :headers headers
                         :request {:run4-series-ref (get-in config [:run4 :series :manifest-ref])}))
        cfg (assoc (select-keys installation [:queue-id :interval-ms :await-timeout-ms])
                   :state-root (.getPath dir)
                   :visibility-file (.getPath (io/file dir "visibility.json"))
                   :entries [entry])]
    ;; The digest binds absolute store paths. Keep the original record intact
    ;; and bind a separate view of its state to the relocated test authority.
    (spit (io/file dir "queue-state.edn")
          (pr-str (assoc state :config-sha256 (:config-sha256 (queue/read-state! cfg)))))
    cfg))

(defn- reason [f]
  (try (f) nil
       (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(deftest historical-inspection-preserves-every-byte
  (let [root (.toFile (Files/createTempDirectory
                       "run4-archive" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (try
      (doseq [dir ["controller" "bindings" "projections" "run-records"
                   "recordings" "visibility" "queue"]]
        (copy-tree! (io/file records dir) (io/file root dir)))
      (copy-tree! (io/file packet "authority") (io/file root "authority"))
      (let [token (apply str (repeat 64 "c"))
            headers {"authorization" (str "Bearer " token)}
            config (fixture-config root token)
            series (get-in config [:run4 :series])
            payload {:run4-series-ref (:manifest-ref series)}
            manifest-text (slurp (io/file (:manifest-root series) (:manifest-ref series)))
            manifest (edn/read-string manifest-text)
            trial (first (:trials manifest))
            request {:attempt-id (:attempt-id trial)
                     :identity (merge (select-keys manifest [:series-id :casting])
                                      (select-keys trial [:trial-id :pin-sha256]))}
            prepared {1 {:admission-request request}}
            controller-root (:controller-root series)
            started (edn/read-string (slurp (io/file controller-root "001-started.edn")))
            click-id (:click-id started)
            roots {:admission controller-root :bindings (:binding-root series)
                   :projections (:projection-root series) :run-records (:run-record-root series)}
            queue-config (relocated-queue root config headers)
            incomplete (doto (io/file root "incomplete") .mkdir)
            before (tree-hash root)]
        (is (= :series-open-conflict
               (reason #(controller/read-lifecycle! (.getPath incomplete) manifest-text prepared))))
        (is (:ok (trusted/authenticate config headers)))
        (is (= 1 (controller/started-ordinal-for-click! controller-root manifest-text click-id)))
        (let [view (controller/read-lifecycle! controller-root manifest-text prepared)]
          (is (= started (get-in view [:trials 0 :started])))
          (is (nil? (historical/read-bundle! roots request started)))
          (is (nil? (terminal/read-terminal-evidence-bundle roots request started)))
          (is (= "working"
                 (:stage (visibility/observe controller-root manifest-text
                                             (terminal/terminal-evidence-port roots prepared)
                                             (:started-at started) view)))))
        (is (= {:run4/series true :status :awaiting-terminal-evidence
                :ordinal 1 :click-id click-id}
               (service/inspect-started! config headers payload click-id)))
        (is (= :existing-start-required
               (reason #(service/inspect-started! config headers payload "foreign-click"))))
        (is (= :run4-authentication-failed
               (reason #(service/inspect-started! config {} payload click-id))))
        (is (= :incomplete-durable-evidence (:decision (report/report! config headers))))
        (is (= "held" (:controller_state (queue/status queue-config))))
        (let [after (tree-hash root)]
          (println "RUN4 archive hashes" before after)
          (is (= before after))))
      (finally
        (doseq [file (reverse (file-seq root))] (io/delete-file file true))))))

(deftest series-post-is-an-unknown-endpoint
  (let [handler (http/make-handler {})
        response (handler {:request-method :post :uri "/api/alpha/wm/run4/series/step"
                           :headers {} :body "{}"})]
    (is (= 404 (:status response)))
    (is (= {"error" true "code" "not-found"
            "message" "Unknown endpoint: POST /api/alpha/wm/run4/series/step"}
           (json/parse-string (:body response))))))
