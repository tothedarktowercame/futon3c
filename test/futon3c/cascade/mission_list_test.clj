(ns futon3c.cascade.mission-list-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [futon3c.cascade.mission-list :as sut]
            [futon3c.watcher.file-ingest :as file-ingest]))

(defn- temp-dir []
  (-> (java.nio.file.Files/createTempDirectory
       "mission-list-test" (make-array java.nio.file.attribute.FileAttribute 0))
      .toFile .getPath))

(defn- reset-state! []
  (reset! @#'sut/refresh-state {:scheduled? false :running? false :again? false}))

(deftest mission-ids-follow-the-generator-globs
  (let [dir (temp-dir)]
    (doseq [path ["futonx/holes/missions/M-one.md" "futonx/holes/M-two.md"
                  "futonx/holes/nested/M-no.md"]]
      (io/make-parents (io/file dir path)) (spit (io/file dir path) "x"))
    (binding [sut/*code-root* dir]
      (is (= ["M-one" "M-two"] (sut/mission-ids))))))

(deftest dump-shape-and-per-item-error
  (let [rows (sut/r1-dump (fn [id]
                            (if (= id "bad") (throw (ex-info "broken" {}))
                                {:status :linked :benefits ["B1"]
                                 :via [{:via :link}] :below 1/2 :why nil}))
                          ["ok" "bad"])]
    (is (= {:item "ok" :status "linked" :benefits ["B1"]
            :via "[{:via :link}]" :below 0.5 :why "nil"}
           (first rows)))
    (is (= {:item "bad" :status "error" :why "broken"} (second rows)))))

(deftest quick-requests-coalesce
  (reset-state!)
  (let [tasks (atom [])]
    (binding [sut/*schedule!* (fn [_ f] (swap! tasks conj f))]
      (dotimes [_ 5] (sut/request-refresh! "M-one" {:debounce-seconds 0}))
      (is (= 1 (count @tasks))))))

(deftest request-during-run-causes-one-follow-up
  (reset-state!)
  (let [tasks (atom []) runs (atom 0)]
    (binding [sut/*schedule!* (fn [_ f] (swap! tasks conj f))]
      (with-redefs [sut/refresh! (fn [_]
                                  (when (= 1 (swap! runs inc))
                                    (sut/request-refresh! "M-two" {:debounce-seconds 0})))]
        (sut/request-refresh! "M-one" {:debounce-seconds 0})
        ((first @tasks))
        (is (= 2 (count @tasks)))
        ((second @tasks))
        (is (= 2 @runs))))))

(deftest refresh-failure-is-recorded-and-returned
  (let [dir (temp-dir)]
    (binding [sut/*code-root* dir sut/*output-dir* dir
              sut/*output-html* (str dir "/page.html")
              sut/*run-script* (fn [& _] (throw (ex-info "python failed" {})))]
      (let [result (sut/refresh! "test")
            logged (edn/read-string (slurp (io/file dir "refresh-log.edn")))]
        (is (= "python failed" (:error result)))
        (is (= "python failed" (:error logged)))
        (is (= "test" (:cause logged)))))))

(deftest hook-is-firewalled-from-refresh-failure
  (with-redefs [clojure.core/requiring-resolve
                (fn [_] (fn [_] (throw (ex-info "boom" {}))))]
    (is (nil? (deref (#'file-ingest/request-mission-list-refresh!
                      "/tmp/M-demo.md") 2000 :timed-out)))))
