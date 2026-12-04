(ns futon3c.watcher.scope-reingest-test
  (:require [clojure.test :refer [deftest is testing]]
            [futon3c.watcher.scope-reingest :as sr]))

;; 2026-12-04: a doc saved every few minutes was re-ingested on every save.
;; The bad case: saves keep arriving after a run; the next run must wait for
;; the cooldown, and the last save must still be ingested.

(deftest saves-inside-the-cooldown-wait-and-the-last-one-lands
  (let [runs (atom [])
        path "/tmp/scope-reingest-test-doc.md"]
    (reset! @#'sr/last-start {})
    (with-redefs [sr/reingest-now! (fn [p] (swap! runs conj [p (System/currentTimeMillis)]))
                  sr/lane-owns? (constantly false)]
      (with-redefs-fn {#'sr/debounce-ms 50
                       #'sr/min-interval-ms 1500}
        (fn []
          (let [t0 (System/currentTimeMillis)]
            (sr/schedule! path)
            (Thread/sleep 300)
            (is (= 1 (count @runs)) "first save runs after the debounce")
            (testing "saves right after a run do not run inside the cooldown"
              (sr/schedule! path)
              (Thread/sleep 200)
              (sr/schedule! path)
              (Thread/sleep 600)
              (is (= 1 (count @runs))))
            (testing "the last save lands once the cooldown is over, anchored to the previous start"
              (Thread/sleep 1200)
              (is (= 2 (count @runs)))
              (let [[[_ a] [_ b]] @runs]
                (is (>= (- b a) 1500))
                (is (< (- b t0) 2600) "further saves did not push the run out")))))))))

(deftest defers-to-the-multi-watcher-lane-when-it-is-on
  (let [runs (atom 0)]
    (with-redefs [sr/reingest-now! (fn [_] (swap! runs inc))
                  sr/lane-owns? (constantly true)]
      (with-redefs-fn {#'sr/debounce-ms 10}
        (fn []
          (is (= :lane-owns (sr/schedule! "/tmp/scope-reingest-test-lane.md")))
          (Thread/sleep 200)
          (is (zero? @runs) "nothing scheduled here: the lane does this work"))))))
