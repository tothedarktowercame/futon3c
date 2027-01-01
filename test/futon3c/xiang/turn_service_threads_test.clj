(ns futon3c.xiang.turn-service-threads-test
  "Evidence writes must not hold the listeners' scheduler thread
  (2027-01-01: 猴's ~30 s focus snapshots left 驴's :recorded events
  queued and operator turns unranked)."
  (:require [clojure.test :refer [deftest is]]
            [futon3c.xiang.turn-service :as svc]
            [futon3c.xiang.turn-store :as ts]))

(defn- temp-store []
  (ts/store (str (java.nio.file.Files/createTempDirectory
                  "turn-threads" (make-array java.nio.file.attribute.FileAttribute 0)))))

(deftest a-slow-evidence-write-does-not-hold-the-listeners-thread
  (let [s (svc/service {:store (temp-store)})
        release (promise)
        evidence-thread (promise)
        listener-ran (promise)]
    (try
      ;; an evidence write that blocks, like 猴's focus snapshot
      (#'svc/evidence-async! s (fn []
                                 (deliver evidence-thread (.getName (Thread/currentThread)))
                                 @release))
      (is (= "xiang-turn-evidence" (deref evidence-thread 2000 :timeout)))
      ;; a listener scheduled meanwhile still runs at once
      ((get-in s [:config :schedule!]) 0
       (fn [] (deliver listener-ran (.getName (Thread/currentThread)))))
      (is (= "xiang-turn-service" (deref listener-ran 2000 :timeout)))
      (finally
        (deliver release true)
        (svc/stop! s)))))

(deftest a-service-given-schedule-keeps-using-it
  (let [ran (atom [])
        s (svc/service {:store (temp-store)
                        :schedule! (fn [delay-s thunk] (swap! ran conj delay-s) (thunk))})]
    (#'svc/evidence-async! s (fn [] (swap! ran conj :thunk)))
    (#'svc/evidence-later! s 30 (fn [] (swap! ran conj :later)))
    (is (= [0 :thunk 30 :later] @ran))))

(deftest hou-scheduled-on-the-listener-thread-moves-to-the-evidence-thread
  ;; Tasks queued on the listener thread before the split (and any future
  ;; caller that schedules 猴 there) must not run the snapshot there.
  (let [wrote-on (promise)
        s (svc/service {:store (temp-store)
                        :hou-config {}
                        :hou-writer! (fn [_ _]
                                       (deliver wrote-on (.getName (Thread/currentThread)))
                                       {:ok true})})]
    (try
      ((get-in s [:config :schedule!]) 0
       #(#'svc/write-hou-with-retry! s {:id "turn-x"} []))
      (is (= "xiang-turn-evidence" (deref wrote-on 2000 :timeout)))
      (finally (svc/stop! s)))))
