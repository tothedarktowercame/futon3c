(ns futon3c.wm.run4-series-controller-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [futon2.aif.c-fold-config :as digest]
            [futon3c.wm.run4-attempt-admission :as admission]
            [futon3c.wm.run4-series-controller :as sut]))

(def casting {:author "zai-2" :reviewer "codex-17" :repair-reviewer "codex-1"})
(def trial-ids [:memory-assisted-mathematics :caption-review-and-admission
                :feedback-obligation-prototype :outer-loop-aif-replacement])
(def files (into {} (map-indexed (fn [i id] [(str (name id) ".md") (str "packet-" i "\n")]) trial-ids)))

(def manifest
  {:schema :wm/run4-series-pin-v1 :series-id "RUN4-2026-09-10"
   :status :frozen :order :ordinal
   :stop-rule :attempt-each-once-even-after-fail-or-block
   :casting casting
   :source-pins [{:path "series-source.edn" :sha256 (digest/sha256 "series\n")}]
   :trials (mapv (fn [ordinal id]
                   (let [path (str (name id) ".md")]
                     {:ordinal ordinal :trial-id id
                      :attempt-id (str "attempt-" ordinal)
                      :pin-sha256 (digest/sha256 (str "pin-" ordinal))
                      :packet {:path path :sha256 (digest/sha256 (files path))}}))
                 (range 1 5) trial-ids)})

(def manifest-text (pr-str manifest))

(defn delete-tree! [root]
  (doseq [f (reverse (file-seq root))] (io/delete-file f true)))

(defn- prepared [trial]
  {:ok true
   :admission-request
   {:attempt-id (:attempt-id trial)
    :identity {:series-id (:series-id manifest) :trial-id (:trial-id trial)
               :pin-sha256 (:pin-sha256 trial) :casting casting}}})

(defn- with-controller [f]
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "run4-series" (make-array java.nio.file.attribute.FileAttribute 0)))
        prepared-map (into {} (map (juxt :ordinal prepared) (:trials manifest)))]
    (try
      (spit (io/file root "series.edn")
            (pr-str {:schema :wm/run4-series-open-v1
                     :series-id (:series-id manifest)
                     :manifest-sha256 (digest/sha256 manifest-text)
                     :trial-count (count (:trials manifest))}))
      (f (.getPath root) prepared-map)
      (finally (delete-tree! root)))))

(defn- event [ordinal schema]
  (merge (select-keys (nth (:trials manifest) (dec ordinal))
                      [:ordinal :trial-id :attempt-id :pin-sha256])
         {:schema schema :series-id (:series-id manifest)
          :manifest-sha256 (digest/sha256 manifest-text)}))

(defn- refusal [f]
  (try (f) nil
       (catch clojure.lang.ExceptionInfo e (:reason (ex-data e)))))

(deftest source-drift-and-prepared-identity-mismatch-refuse
  (let [ports {:read-text (fn [path] (get (assoc files "series-source.edn" "series\n") path))
               :prepare-trial prepared}]
    (is (= :source-drift
           (refusal #(sut/preflight manifest-text
                                    (assoc ports :read-text (constantly "drift"))))))
    (is (= :prepared-trial-identity-mismatch
           (refusal #(sut/preflight manifest-text
                                    (assoc ports :prepare-trial
                                           (fn [trial]
                                             (assoc-in (prepared trial)
                                                       [:admission-request :attempt-id]
                                                       "foreign")))))))))

(deftest full-looking-terminal-records-require-permitted-state-and-lifecycle
  (with-controller
    (fn [root prepared-map]
      (let [base (event 1 :wm/run4-series-terminal-v1)
            terminal-file (io/file root "001-terminal.edn")
            read-view #(sut/read-lifecycle! root manifest-text prepared-map)]
        (spit terminal-file (pr-str (merge base {:task-result :not-attempted
                                                :infrastructure :safe :reason :invented})))
        (is (= :invalid-persisted-terminal (refusal read-view)))
        (spit terminal-file (pr-str (merge base {:task-result :succeeded
                                                :infrastructure :safe :evidence-id "unbound"})))
        (is (= :terminal-without-start (refusal read-view)))))))

(defn- write-admission-fixture! [root request click]
  (let [dir (doto (io/file root (:attempt-id request)) .mkdir)]
    (spit (io/file dir "reservation.edn")
          (pr-str (#'admission/reservation-for request)))
    (spit (io/file dir "click-result.edn")
          (pr-str {:schema :wm/run4-attempt-click-result-v1
                   :attempt-id (:attempt-id request) :click click}))))

(deftest persisted-start-must-join-the-exact-durable-admission-click
  (with-controller
    (fn [root prepared-map]
      (let [request (get-in prepared-map [1 :admission-request])
            click {:click-id "click-1" :started-at "2026-09-10T00:00:00Z"}
            started (merge (event 1 :wm/run4-series-started-v1)
                           click {:admission-state :click-recorded})
            read-view #(sut/read-lifecycle! root manifest-text prepared-map)]
        (spit (io/file root "001-started.edn") (pr-str started))
        (is (= :missing-persisted-admission (refusal read-view)))
        (is (not (.exists (io/file root ".admission.lock"))))
        (write-admission-fixture! root request click)
        (is (= started (get-in (read-view) [:trials 0 :started])))
        (is (not (.exists (io/file root ".admission.lock"))))
        (spit (io/file root "001-started.edn") (pr-str (assoc started :click-id "forged-click")))
        (is (= :started-admission-mismatch (refusal read-view)))))))

(deftest lifecycle-view-joins-busy-admission-and-refuses-orphan-stop
  (with-controller
    (fn [root prepared-map]
      (let [request (get-in prepared-map [1 :admission-request])
            read-view #(sut/read-lifecycle! root manifest-text prepared-map)]
        (write-admission-fixture! root request
                                  {:rejected :already-running :click-id "other"})
        (doseq [[ordinal reason] [[1 :busy-admission-rejected] [2 :prior-infrastructure-stop]]]
          (spit (io/file root (format "%03d-terminal.edn" ordinal))
                (pr-str (merge (event ordinal :wm/run4-series-terminal-v1)
                               {:task-result :not-attempted :infrastructure :unsafe
                                :reason reason}))))
        (let [view (read-view)]
          (is (= :busy-admission-rejected (get-in view [:trials 0 :terminal :reason])))
          (is (= :prior-infrastructure-stop (get-in view [:trials 1 :terminal :reason]))))
        (io/delete-file (io/file root "001-terminal.edn"))
        (is (= :orphan-prior-stop-marker (refusal read-view)))))))
