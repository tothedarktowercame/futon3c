(ns futon3c.wm.run4-deployment-config-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.edn :as edn]
            [futon3c.wm.run4-deployment-config :as sut]))

(def text (slurp "holes/labs/wm-contract/runs/RUN4-U88-deployment-2026-09-10/server-config.disabled.edn"))
(def deps {:credential (constantly nil) :resolve-mission (constantly nil)
           :action-admissible? (constantly false) :enable? false})

(deftest disabled-materialization-is-production-shaped-with-server-ports
  (let [c (sut/materialize text deps)]
    (is (false? (get-in c [:run4 :enabled?])))
    (is (false? (get-in c [:run4 :series :enabled?])))
    (is (fn? (get-in c [:run4 :resolve-mission])))
    (is (not (contains? (:run4 c) :bearer-token)))
    (is (= (get-in c [:run4 :admission-root])
           (get-in c [:run4 :series :controller-root])))))

(deftest malformed-template-and-unprovisioned-enable-refuse
  (is (= :invalid-deployment-contract
         (:reason (try (sut/materialize (str text "\n{:foreign true}") deps) nil
                       (catch Throwable e (ex-data e))))))
  (is (= :credential-unprovisioned
         (:reason (try (sut/materialize text (assoc deps :enable? true)) nil
                       (catch Throwable e (ex-data e)))))))

(deftest independently-reviewed-historical-casting-is-materializable
  (let [template (edn/read-string text)
        casting {:author "codex-10" :reviewer "codex-12"
                 :repair-reviewer "codex-12"}
        materialized (sut/materialize (pr-str (assoc template :casting casting)) deps)]
    (is (= casting (get-in materialized [:run4 :casting])))
    (is (= :invalid-deployment-contract
           (:reason (try
                      (sut/materialize
                       (pr-str (assoc template :casting
                                      (assoc casting :repair-reviewer "codex-10"))) deps)
                      nil
                      (catch clojure.lang.ExceptionInfo e (ex-data e))))))))

(deftest frozen-repair057-packet-materializes-disabled
  (let [path "holes/labs/wm-contract/runs/RUN4-repair057-admission-2026-09-11/server-config.disabled.edn"
        c (sut/materialize (slurp path) deps)]
    (is (false? (get-in c [:run4 :enabled?])))
    (is (= {:author "codex-10" :reviewer "codex-12" :repair-reviewer "codex-12"}
           (get-in c [:run4 :casting])))
    (is (= "holes/labs/wm-contract/runs/RUN4-repair057-admission-2026-09-11/series-pin.edn"
           (get-in c [:run4 :series :manifest-ref])))))

(deftest casting-structure-and-separation-refuse-before-materialization
  (let [template (edn/read-string text)
        good {:author "codex-10" :reviewer "codex-12" :repair-reviewer "codex-12"}]
    (doseq [bad [(dissoc good :repair-reviewer)
                 (assoc good :reviewer "codex-10")
                 (assoc good :repair-reviewer " ")
                 (assoc good :author 10)
                 (assoc good :extra "codex-17")]]
      (is (= :invalid-deployment-contract
             (:reason (try
                        (sut/materialize (pr-str (assoc template :casting bad)) deps)
                        nil
                        (catch clojure.lang.ExceptionInfo e (ex-data e)))))
          (pr-str bad)))))
