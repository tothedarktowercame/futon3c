(ns futon3c.diagramprover.causal.layered-health-test
  (:require [clojure.test :refer [deftest is testing]]
            [futon3c.diagramprover.causal.layered-health :as health]))

(def model
  {:variables [{:id "run-adoption-profile" :level "ROOT" :kind "fact"}
               {:id "parent" :level "A0" :kind "fact"}
               {:id "child" :level "A0" :kind "computed"}
               {:id "left" :level "A0" :kind "verdict"}
               {:id "right" :level "A0" :kind "verdict"}
               {:id "nested" :level "A2" :kind "fact"}]
   :arrows [{:from "parent" :to "child"}]})

(def locators
  {:locators [{:variable "run-adoption-profile" :source-availability :new-runtime}
              {:variable "parent" :source-availability :new-runtime}
              {:variable "child" :source-availability :new-runtime}
              {:variable "left" :source-availability :new-runtime}
              {:variable "right" :source-availability :new-runtime}
              {:variable "nested" :source-availability :new-runtime}]})

(defn known [v] {:status :known :value v})
(defn missing [reason] {:status :not-retained :reason reason})
(def unused {:status :not-used-by-this-run})

(defn unit
  ([id] (unit id {}))
  ([id overrides]
   {:id id :adoption-profile (known {:levels [:A0]})
    :values (merge {"parent" (known 1) "child" (known 2)
                    "left" (known true) "right" (known true) "nested" unused}
                   overrides)}))

(defn evaluate
  ([units] (evaluate units {}))
  ([units more] (health/evaluate (merge {:model model :locators locators :units units} more))))

(deftest statuses-and-level-totals-are-distinct
  (let [report (evaluate [(unit "u" {"child" (missing :not-produced)})])
        u (first (:units report)) a0 (get-in u [:levels-report :A0]) a2 (get-in u [:levels-report :A2])]
    (is (= 4 (:required a0)))
    (is (= 3 (:known a0)))
    (is (= 1 (:not-retained a0)))
    (is (= 0 (:not-used a0)))
    (is (= 0 (:required a2)) "not-used is excluded from the denominator")
    (is (= 1 (:not-used a2)))
    (is (= :bypassed (:state a2)) "a wholly bypassed level is not called healthy")))

(deftest absent-profile-turns-not-used-into-not-retained-and-keeps-known
  (let [u (assoc (unit "u" {"child" (missing :not-produced)})
                 :adoption-profile (missing :adoption-profile-absent))
        result (first (:units (evaluate [u])))]
    (testing "no level may be inferred unused without a profile"
      (is (every? #(zero? (:not-used %)) (vals (:levels-report result))))
      (is (= {:status :not-retained :reason :adoption-profile-absent}
             (get-in result [:cells "nested"]))))
    (testing "a fact the source proved stays known (DPS-1 s8)"
      (is (= (known 1) (get-in result [:cells "parent"])))
      (is (= 3 (get-in result [:levels-report :A0 :known]))))
    (testing "a given reason is kept, not replaced"
      (is (= :not-produced (get-in result [:cells "child" :reason]))))))

(deftest invalid-materialised-cells-are-refused
  (testing "unknown status"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unsupported materialised status: child"
                          (evaluate [(unit "u" {"child" {:status :maybe}})]))))
  (testing "known nil"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"known value is nil or absent: child"
                          (evaluate [(unit "u" {"child" {:status :known :value nil}})]))))
  (testing "not-retained requires a reason"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not-retained has no keyword reason: child"
                          (evaluate [(unit "u" {"child" {:status :not-retained}})])))))

(deftest blind-fires-only-on-the-bad-case
  (let [bad (evaluate [(unit "u")]
                      {:locators (update locators :locators
                                         #(vec (remove (fn [l] (= "child" (:variable l))) %)))})
        good (evaluate [(unit "u")])]
    (is (some #(and (= :blind (:kind %)) (= "child" (:variable %))) (:flags bad)))
    (is (not-any? #(= :blind (:kind %)) (:flags good)))))

(deftest silent-fires-only-when-parents-are-known
  (let [bad (evaluate [(unit "u" {"child" (missing :not-produced)})])
        good (evaluate [(unit "u" {"parent" (missing :not-produced)
                                   "child" (missing :not-produced)})])]
    (is (some #(and (= :silent (:kind %)) (= "child" (:variable %))) (:flags bad)))
    (is (not-any? #(and (= :silent (:kind %)) (= "child" (:variable %))) (:flags good)))))

(defn trend-units [last-known]
  (vec
   (for [bucket (range 4) i (range 20)
         :let [id (str "b" bucket "-" i)
               child (if (or (< bucket 3) (< i last-known)) (known 2) (missing :not-produced))]]
     (unit id {"child" child}))))

(defn trend-buckets []
  (vec (for [bucket (range 4)]
         {:id (str "b" bucket) :complete? true
          :unit-ids (mapv #(str "b" bucket "-" %) (range 20))})))

(deftest dropped-fires-on-rate-fall-not-small-fall
  (let [bad (evaluate (trend-units 10) {:buckets (trend-buckets)})
        good (evaluate (trend-units 19) {:buckets (trend-buckets)})]
    (is (some #(and (= :dropped (:kind %)) (= "child" (:variable %))
                    (= "b3" (:bucket %))) (:flags bad)))
    (is (not-any? #(and (= :dropped (:kind %)) (= "child" (:variable %))) (:flags good)))))

(deftest diverged-reports-the-first-disagreeing-unit
  (let [pair {:id :lean-v-clj :left "left" :right "right"}
        bad (evaluate [(unit "first" {"right" (known false)})
                       (unit "second" {"right" (known false)})] {:pairs [pair]})
        good (evaluate [(unit "same")] {:pairs [pair]})
        flag (first (filter #(= :diverged (:kind %)) (:flags bad)))]
    (is (= "first" (:unit flag)))
    (is (= true (:left-value flag)))
    (is (= false (:right-value flag)))
    (is (not-any? #(= :diverged (:kind %)) (:flags good)))))

(deftest retained-today-metadata-is-never-evidence
  (let [retained-locators (update locators :locators
                                  #(mapv (fn [l] (if (= "child" (:variable l))
                                                   (assoc l :source-availability :retained-today) l)) %))
        report (evaluate [(unit "u" {"child" (missing :not-produced)})]
                         {:locators retained-locators})]
    (is (= 3 (get-in report [:units 0 :levels-report :A0 :known]))
        "the locator annotation did not turn the missing child into evidence")
    (is (= :not-retained (get-in report [:units 0 :cells "child" :status])))))

(def explanation-variables
  [{:id "run-adoption-profile" :level "ROOT" :kind "fact"}
   {:id "a0-table" :level "A0" :kind "fact"}
   {:id "a0-observation" :level "A0" :kind "fact"}
   {:id "a2-branch" :level "A2" :kind "fact"}
   {:id "a5-belief" :level "A5" :kind "computed"}])

(def explanation-locators
  {:locators (mapv (fn [variable] {:variable (:id variable)}) explanation-variables)})

(defn explanation-unit [overrides]
  {:id "diagnosed-run"
   :adoption-profile (known {:levels [:A0 :A5]})
   :values (merge {"a0-table" (known :table)
                   "a0-observation" (known :said)
                   "a2-branch" unused
                   "a5-belief" (known :updated)}
                  overrides)})

(defn explain [arrows overrides missing-locators]
  (health/evaluate
   {:model {:variables explanation-variables :arrows arrows}
    :locators (update explanation-locators :locators
                      #(vec (remove (fn [locator]
                                      (contains? (set missing-locators) (:variable locator))) %)))
    :units [(explanation-unit overrides)]}))

(defn explanation-for [report variable]
  (first (filter #(= variable (:variable %)) (get-in report [:units 0 :explanations]))))

(deftest explanation-crosses-levels-and-skips-unused-branch
  (let [report (explain [{:from "a0-table" :to "a5-belief"}
                         {:from "a2-branch" :to "a5-belief"}]
                        {"a0-table" (missing :model-table-absent)}
                        ["a5-belief"])
        paths (:paths (explanation-for report "a5-belief"))]
    (is (= [["a5-belief" "a0-table"]] (mapv :variables paths)))
    (is (= [[:A5 :A0]] (mapv :levels paths)))
    (is (not-any? #(some #{"a2-branch"} (:variables %)) paths))))

(deftest explanation-keeps-every-independent-frontier
  (let [report (explain [{:from "a0-table" :to "a5-belief"}
                         {:from "a0-observation" :to "a5-belief"}]
                        {"a0-table" (missing :table-absent)
                         "a0-observation" (missing :observation-absent)}
                        ["a5-belief"])
        paths (:paths (explanation-for report "a5-belief"))]
    (is (= #{["a5-belief" "a0-table"] ["a5-belief" "a0-observation"]}
           (set (map :variables paths))))
    (is (= #{"a0-table" "a0-observation"}
           (set (map #(get-in % [:frontier :variable]) paths))))))

(deftest sound-parents-leave-locator-or-implementation-frontier
  (let [report (explain [{:from "a0-table" :to "a5-belief"}] {} ["a5-belief"])
        path (first (:paths (explanation-for report "a5-belief")))]
    (is (= ["a5-belief"] (:variables path)))
    (is (= [{:kind :locator-or-implementation}] (get-in path [:frontier :faults])))))

(deftest earliest-frontier-is-farthest-back-through-faulty-nodes
  (let [report (explain [{:from "a0-table" :to "a0-observation"}
                         {:from "a0-observation" :to "a5-belief"}]
                        {"a0-table" (missing :table-absent)
                         "a0-observation" (missing :observation-absent)}
                        ["a5-belief"])
        path (first (:paths (explanation-for report "a5-belief")))]
    (is (= ["a5-belief" "a0-observation" "a0-table"] (:variables path)))
    (is (= "a0-table" (get-in path [:frontier :variable])))))

(deftest cyclic-model-is-refused-with-the-cycle
  (is (thrown-with-msg?
       clojure.lang.ExceptionInfo
       #"cycle in causal model:.*a0-table.*a5-belief.*a0-table"
       (explain [{:from "a0-table" :to "a5-belief"}
                 {:from "a5-belief" :to "a0-table"}]
                {} []))))

(deftest unflagged-missing-belief-is-explained-from-its-missing-a0-tables
  ;; DPS-1 s4's own example (claude-72 review fix): a5-belief is not retained
  ;; because a0-table is not retained. No flag fires (SILENT needs known
  ;; parents), so the diagnosis must start at the faulty sink.
  (let [report (explain [{:from "a0-table" :to "a5-belief"}
                         {:from "a0-observation" :to "a5-belief"}
                         {:from "a2-branch" :to "a5-belief"}]
                        {"a0-table" (missing :model-table-absent)
                         "a5-belief" (missing :belief-absent)}
                        [])
        ex (explanation-for report "a5-belief")
        explained (set (map :variable (get-in report [:units 0 :explanations])))]
    (is (empty? (get-in report [:flags])))
    (is (= :unflagged-fault (:start ex)))
    (is (= [["a5-belief" "a0-table"]] (mapv :variables (:paths ex))))
    (is (= [:A5 :A0] (:levels (first (:paths ex)))))
    (is (not (contains? explained "a0-table"))
        "a faulty parent of a faulty child is reported on the child's path, not again")))

(deftest missing-variable-with-sound-parents-is-silent-and-its-own-frontier
  (let [report (explain [{:from "a0-table" :to "a5-belief"}]
                        {"a5-belief" (missing :belief-absent)} [])
        ex (explanation-for report "a5-belief")
        path (first (:paths ex))]
    (is (= [:silent] (:flag-kinds ex)) "flagged, so not started a second time as unflagged")
    (is (= 1 (count (filter #(= "a5-belief" (:variable %))
                            (get-in report [:units 0 :explanations])))))
    (is (= ["a5-belief"] (:variables path)))
    (is (= [{:kind :not-retained :reason :belief-absent} {:kind :silent}]
           (get-in path [:frontier :faults])))))
