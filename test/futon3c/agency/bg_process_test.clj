(ns futon3c.agency.bg-process-test
  (:require [clojure.test :refer [deftest is]]
            [futon3c.agency.bg-process :as bg]
            [futon3c.agency.job-tree :as job-tree]))

(defn- wait-until [pred ms]
  (let [deadline (+ (System/currentTimeMillis) (long ms))]
    (loop []
      (cond (pred) true
            (> (System/currentTimeMillis) deadline) false
            :else (do (Thread/sleep 25) (recur))))))

(deftest launch-captures-output-and-exits
  (let [t (bg/launch! {:cmd "echo hello-bg && echo line2"
                       :agent-id "test-agent" :label "echo"})
        id (:id t)]
    (is (string? id))
    (is (pos? (:pid t)))
    (is (= "test-agent" (:agent-id t)))
    (is (= :running (:status t)))
    (is (wait-until #(= :exited (:status (bg/status id))) 8000) "process exits")
    (is (= 0 (:exit (bg/status id))) "exit 0")
    (is (re-find #"hello-bg" (bg/tail id)) "stdout captured to the log")
    (is (re-find #"line2" (bg/tail id)))
    (bg/forget! id)))

(deftest list-filters-by-agent
  (let [a (bg/launch! {:cmd "true" :agent-id "agent-A"})
        b (bg/launch! {:cmd "true" :agent-id "agent-B"})]
    (wait-until #(and (= :exited (:status (bg/status (:id a))))
                      (= :exited (:status (bg/status (:id b))))) 8000)
    (is (some #(= (:id a) (:id %)) (bg/list-tasks "agent-A")))
    (is (not (some #(= (:id b) (:id %)) (bg/list-tasks "agent-A"))))
    (bg/forget! (:id a))
    (bg/forget! (:id b))))

(deftest kill-terminates-running
  (let [t (bg/launch! {:cmd "sleep 30" :agent-id "test-agent" :label "sleeper"})
        id (:id t)]
    (is (= :running (:status (bg/status id))))
    (bg/kill! id)
    (is (wait-until #(not (:alive? (bg/status id))) 3000) "killed process is not alive")
    (is (contains? #{:killed :exited} (:status (bg/status id))))
    (bg/forget! id)))

(deftest blank-cmd-rejected
  (is (thrown? clojure.lang.ExceptionInfo (bg/launch! {:cmd "  "}))))

(deftest child-of-jvm-not-caller
  ;; The durability property: the spawned process's parent is THIS JVM, so it is
  ;; not tied to any ephemeral pouch — it survives pouch teardown.
  (let [t (bg/launch! {:cmd "sleep 5" :agent-id "test-agent"})
        id (:id t)
        our-pid (.pid (java.lang.ProcessHandle/current))
        ph (.orElse (java.lang.ProcessHandle/of (long (:pid t))) nil)
        parent (when ph (.orElse (.parent ph) nil))
        ppid (when parent (.pid parent))]
    (is (= our-pid ppid) "spawned process is a direct child of the JVM")
    (bg/kill! id)
    (bg/forget! id)))

(deftest launch-projects-owned-process-into-job-tree
  (job-tree/clear!)
  (let [t (bg/launch! {:cmd "sleep 3" :agent-id "t-agent" :label "t"})
        id (:id t)
        projected #(some (fn [job]
                           (when (= id (:job/id job)) job))
                         (job-tree/tree-snapshot))]
    (try
      (let [job (projected)]
        (is (= "t-agent" (:job/agent-id job)))
        (is (= "t" (:job/label job)))
        (is (= :running (:job/status job))))
      (is (wait-until #(= :completed (:job/status (projected))) 7000)
          "the projected job becomes terminal after its process exits")
      (finally
        (when (= :running (:status (bg/status id)))
          (bg/kill! id))
        (bg/forget! id)
        (job-tree/forget-job! id)))))

(deftest exit-wakes-a-park-on-the-bg-id
  ;; E-usage-hacking-handoffs §4: an agent parks on the bg id and is woken at
  ;; exit, instead of re-parking on a deadline to poll the process.
  (let [woken (atom nil)]
    (with-redefs [bg/notify-park! (fn [id result] (reset! woken [id result]))]
      (let [t (bg/launch! {:cmd "echo park-wake-out; exit 3"
                           :agent-id "test-agent" :label "wake"})
            id (:id t)]
        (is (wait-until #(some? @woken) 8000) "exit notifies the park layer")
        (let [[wid result] @woken]
          (is (= id wid) "dep-id is the bg id")
          (is (= 3 (:exit result)))
          (is (= "exited" (:status result)))
          (is (= "wake" (:label result)))
          (is (re-find #"park-wake-out" (str (:tail result))) "resume carries the output tail"))
        (bg/forget! id)))))

(deftest park-wake-failure-does-not-break-exit-tracking
  (with-redefs [resolve (fn [_] (throw (RuntimeException. "boom")))]
    (let [t (bg/launch! {:cmd "true" :agent-id "test-agent"})
          id (:id t)]
      (is (wait-until #(= :exited (:status (bg/status id))) 8000))
      (bg/forget! id))))
