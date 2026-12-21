(ns futon3c.diagramprover.causal.aligned-check-test
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]))

(load-file "holes/excursions/causal/aligned/check.clj")
(def check-spec (ns-resolve 'check 'check-spec))

(def root "holes/excursions/causal/aligned")
(def mathlib4 "/home/joe/code/mathlib4")
(def base-model (json/parse-string (slurp (str root "/wm-layered-v1.json")) true))
(def base-adoption (edn/read-string (slurp (str root "/adoption-order.edn"))))
(def base-cover (edn/read-string (slurp (str root "/lean-cover.edn"))))
(def base-roles (edn/read-string (slurp (str root "/source-roles.edn"))))

(defn write-case! [{:keys [model adoption cover roles]}]
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                      "aligned-check-" (make-array java.nio.file.attribute.FileAttribute 0)))
        path #(str (java.io.File. dir %))]
    (spit (path "model.json") (json/generate-string (or model base-model)))
    (spit (path "adoption.edn") (pr-str (or adoption base-adoption)))
    (spit (path "cover.edn") (pr-str (or cover base-cover)))
    (spit (path "roles.edn") (pr-str (or roles base-roles)))
    {:model-path (path "model.json") :adoption-path (path "adoption.edn")
     :cover-path (path "cover.edn") :source-roles-path (path "roles.edn")
     :mathlib-root mathlib4}))

(defn check! [changes]
  (check-spec (write-case! changes)))

(defn update-variable [model id f]
  (update model :variables (fn [vs] (mapv #(if (= id (:id %)) (f %) %) vs))))

(deftest good-spec-passes
  (let [r (check! {})]
    (is (= :ok (:status r)))
    (is (= 66 (:variables r)))
    (is (= 34 (:cover-entries r)))))

(deftest metadata-and-adoption-bad-cases-name-the-offender
  (testing "variable with no level"
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"variable has no level: a0-model-a"
         (check! {:model (update-variable base-model "a0-model-a" #(dissoc % :level))}))))
  (testing "forbidden A5 to A0 arrow"
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"cross-level arrow not allowed: a5-outcome .* -> a0-model-a"
         (check! {:model (update base-model :arrows conj
                                 {:from "a5-outcome" :to "a0-model-a"})}))))
  (testing "parameter without declaring authority"
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"parameter has no declaring-authority: a5-threshold"
         (check! {:model (update-variable base-model "a5-threshold"
                                          #(dissoc % :declaring_authority))}))))
  (testing "malformed source role"
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"malformed source-role: :selected-live-source"
         (check! {:roles (update base-roles :roles
                                 (fn [rs] (mapv #(if (= :selected-live-source (:id %))
                                                  (dissoc % :citation) %) rs)))})))))

(deftest lean-cover-bad-cases-name-the-offender
  (testing "required RuledClauses entry removed"
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"Lean clause missing from lean-cover: :ruled/c-no-attempt-on-operator-residual"
         (check! {:cover (update base-cover :required
                                 (fn [xs] (filterv #(not= :ruled/c-no-attempt-on-operator-residual
                                                           (:id %)) xs)))}))))
  (testing "cover points at a variable outside the model"
    (is (thrown-with-msg?
         clojure.lang.ExceptionInfo #"lean-cover names unknown variable: a9-imaginary"
         (check! {:cover (update-in base-cover [:required 0 :variables] conj "a9-imaginary")})))))

(deftest lean-declaration-must-exist-at-recorded-revision
  (is (thrown-with-msg?
       clojure.lang.ExceptionInfo #"Lean declaration not found: ModelAdapterConsistentTypo"
       (check! {:model (update-variable
                        base-model "a5-click-conforms"
                        #(assoc-in % [:lean :declaration] "ModelAdapterConsistentTypo"))}))))

(deftest lean-reference-is-specific-to-namespace-and-conjunct
  (testing "TrialRecord.Valid cannot be satisfied by another Valid in RunRecord.lean"
    (let [i (first (keep-indexed #(when (= :a0/trial-record-valid (:id %2)) %1)
                                 (:required base-cover)))]
      (is (thrown-with-msg?
           clojure.lang.ExceptionInfo #"Lean namespace not found: NotTrialRecord"
           (check! {:cover (assoc-in base-cover [:required i :namespace] "NotTrialRecord")})))))
  (testing "each RuledClauses fragment must occur inside that definition"
    (let [i (first (keep-indexed #(when (= :ruled/c-no-attempt-on-operator-residual (:id %2)) %1)
                                 (:required base-cover)))]
      (is (thrown-with-msg?
           clojure.lang.ExceptionInfo #"Lean conjunct fragment not found in RuledClauses"
           (check! {:cover (assoc-in base-cover [:required i :fragment]
                                    "r.resolver = .operator") }))))))

(deftest absent-mathlib-is-not-a-pass
  (let [case (assoc (write-case! {}) :mathlib-root "/path/that/does/not/exist")]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not checked: mathlib4 absent"
                          (check-spec case)))))
