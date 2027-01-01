(ns futon3c.xiang.ma-observer-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [futon3c.agency.turn-events :as te]
            [futon3c.circus.activity :as activity]
            [futon3c.xiang.ma-observer :as ma]))

(defn- with-runs [f]
  (let [runs (atom []) run0 @ma/!run]
    (reset! ma/!run (fn [s a] (swap! runs conj [s a]) {:exit 0}))
    (try (f runs) (finally (reset! ma/!run run0)))))

(defn- settle [runs n]
  (loop [i 0] (when (and (< (count @runs) n) (< i 100)) (Thread/sleep 20) (recur (inc i)))))

(deftest every-agent-turn-is-observed-except-circus-seats
  ;; The real listener, for agents that were never on the old allow-list.
  (with-runs
    (fn [runs]
      (ma/on-turn-final {:session-id "s-claude" :author "claude-67"})
      (ma/on-turn-final {:session-id "s-codex" :author "codex-9"})
      (ma/on-turn-final {:session-id "s-ma" :author "馬-1"})
      (ma/on-turn-final {:session-id "s-xiang" :author "象-sonnet"})
      (ma/on-turn-final {:session-id "s-none" :author nil})
      (settle runs 2)
      (Thread/sleep 100)
      (is (= #{["s-claude" "claude-67"] ["s-codex" "codex-9"]} (set @runs))))))

(deftest an-observer-run-counts-as-ma-activity
  (activity/reset-activity!)
  (let [run0 @ma/!run gate (promise) done (promise)]
    (reset! ma/!run (fn [_ _] @gate {:exit 1}))
    (try
      (ma/on-turn-final {:session-id "s-act" :author "codex-7"})
      (loop [i 0] (when (and (zero? (get-in (activity/snapshot) [:ma :in-flight])) (< i 100))
                    (Thread/sleep 10) (recur (inc i))))
      (is (= 1 (get-in (activity/snapshot) [:ma :in-flight])) "in flight while it runs")
      (deliver gate true)
      (loop [i 0] (when (and (pos? (get-in (activity/snapshot) [:ma :in-flight])) (< i 100))
                    (Thread/sleep 10) (recur (inc i))))
      (is (= :failed (get-in (activity/snapshot) [:ma :last-outcome :status])) "exit 1 is a failure")
      (deliver done true)
      (finally (reset! ma/!run run0)))))

(deftest registered-on-the-post-phase
  (let [ls @@#'te/!listeners]
    (is (= :post (get-in ls [:futon3c.xiang.ma-observer/ma :phase])))))

(deftest no-source-reads-the-retired-allow-list
  ;; Joe 2027-01-01: the ma-enabled.txt allow-list was a facade.  Fail if
  ;; any source or script names it again.
  (let [hits (for [dir ["src" "scripts" "dev" "emacs"]
                   :let [root (io/file dir)]
                   :when (.isDirectory root)
                   f (file-seq root)
                   :when (and (.isFile f)
                              (re-find #"\.(clj|cljc|py|el|sh|bb)$" (.getName f)))
                   :when (str/includes? (slurp f) (str "ma-" "enabled.txt"))]
               (str f))]
    (is (empty? hits) (str "still names the allow-list: " (vec hits)))))
