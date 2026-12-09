(ns futon3c.bizmodel.analytics-test
  "The analytics are read off the same models and run as the market; each test
  sets one of them against the run or against a number worked by hand."
  (:require [clojure.test :refer [deftest is testing]]
            [futon3c.bizmodel.analytics :as a]
            [futon3c.bizmodel.core :as bm]
            [futon3c.bizmodel.federation :as fed]
            [futon3c.bizmodel.market :as market]))

(def history #{"transaction history"})
(def both #{"transaction history" "catalogue and price list"})

(defn- close? [x y] (< (Math/abs (- (double x) (double y))) 1e-6))

(defn- for-undertaking [rows m] (first (filter #(= (set (:migrates %)) m) rows)))

(deftest unlock-from-the-contract-terms
  (let [rows (a/unlock "fruit stall")
        none (for-undertaking rows #{}) h (for-undertaking rows history) b (for-undertaking rows both)]
    (testing "by hand: saving 0.2 x 24 = 4.8 months of fee; withheld records 4.0 + 1.5; term 3"
      (is (close? 4.8 (:saving-months none)))
      (is (close? 5.5 (:unrelieved none)))
      (is (close? (/ 5.5 4.8) (:credibility-first none)) "above 1: no team is credible enough")
      (is (close? (/ 1.5 4.8) (:credibility-first h)))
      (is (close? (/ 3.0 4.8) (:credibility-all b)))
      (is (close? 0.14 (:share-at-start h)))
      (is (close? 0.64 (:share-at-start b))))
    (testing "the share that would move at the start is what the run takes on in its first month"
      (doseq [[m row] [[#{} none] [history h] [both b]]
              :let [n 2000
                    r (market/simulate :migrates m :per-kind n :onboard n :months 1 :expand? false)]]
        (is (< (Math/abs (- (/ (:customers r) (double n)) (:share-at-start row))) 0.03)
            (str "undertaking " m))))
    (testing "the bad case: a different credibility must not agree"
      (let [n 2000 r (market/simulate :migrates both :per-kind n :onboard n :months 1 :expand? false :c0 0.5)]
        (is (> (Math/abs (- (/ (:customers r) (double n)) (:share-at-start b))) 0.1))))))

(def contracts
  {:incumbent {:term 6.0 :withholds {"transaction history" 2.0 "catalogue and price list" 0.5
                                     "supplier accounts" 1.0}}
   :client {:discount 0.25 :notice 2.0}
   :member {:wage 1.5}})

(deftest contracts-are-settings
  (testing "no contracts given: the terms in federation.clj, and the run as before"
    (is (= (dissoc (market/summary :migrates history) :work)
           (dissoc (market/summary :migrates history :contracts {}) :work)))
    (is (= 1658 (:customers (market/summary :migrates history)))))
  (testing "each term is read back off the models built from it"
    (let [k (market/derive-kind "fruit stall" history contracts)]
      (is (close? 6.0 (:term k)))
      (is (close? 1.5 (:unrelieved k)) "catalogue 0.5 + supplier accounts 1.0 left unmigrated")
      (is (close? (* 0.75 (:fee k)) (:price k)))
      (is (close? 1.5 (:wage k)))))
  (testing "a contract for one kind only"
    (let [c {:incumbents {"school" {:term 12.0}}}]
      (is (close? 12.0 (:term (market/derive-kind "school" #{} c))))
      (is (close? 3.0 (:term (market/derive-kind "kitchen" #{} c))))))
  (testing "the terms as sentences, and what leaving costs"
    (let [v (fed/incumbent "school" {:term 6.0 :withholds {"records" 2.0}})
          locked (bm/compose "locked" (fed/customer "school") v)
          served (bm/compose "served" (fed/customer "school") (fed/coop "school" {:notice 2.0})
                             (fed/platform ["school"]))]
      (is (close? 8.0 (:months (bm/exit-cost locked "a school" "the school suite vendor"))))
      (is (close? 2.0 (:months (bm/exit-cost served "a school" "the school co-op"))))
      (is (some #(re-find #"the 6 months remaining" %) (map bm/say (bm/all-statements v))))
      (is (empty? (filter #(= "terminate" (:I %)) (bm/all-statements (fed/incumbent "school" {:term 0.0}))))
          "no term, no termination clause")))
  (testing "unlock follows the contract: three records, eight undertakings; by hand 0.25 x 24 = 6 months"
    (let [rows (a/unlock "fruit stall" :contracts contracts)
          none (first rows)]
      (is (= 8 (count rows)))
      (is (= [] (:migrates none)))
      (is (close? 6.0 (:saving-months none)))
      (is (close? 3.5 (:unrelieved none)))
      (is (close? (/ 3.5 6.0) (:credibility-first none)))
      (is (close? 0.0 (:unrelieved (peek rows))))))
  (testing "the wage is paid in the run: a wage above the price per hour cannot be covered"
    (is (= "failed" (:outcome (market/summary :migrates both :contracts {:member {:wage 3.0}}))))
    (is (< (:fund-end (market/summary :migrates both :contracts {:member {:wage 1.5}}))
           (:fund-end (market/summary :migrates both)))))
  (testing "a term of zero: every business moves once the saving covers the withheld records"
    (let [rows (a/unlock "fruit stall" :contracts {:incumbent {:term 0.0}})]
      (is (close? 0.0 (:share-at-start (first rows))))
      (is (close? 1.0 (:share-at-start (peek rows)))))))

(deftest sweep-over-two-terms
  (let [rows (a/sweep [[:incumbent :term] [0.0 3.0 12.0]] [[:client :discount] [0.1 0.2 0.4]]
                      :migrates history)
        cell (fn [x y] (first (filter #(and (= x (:x %)) (= y (:y %))) rows)))]
    (is (= 9 (count rows)))
    (is (= 1658 (:customers (cell 3.0 0.2))) "the cell at the terms in federation.clj is the plain run")
    (is (= "failed" (:outcome (cell 3.0 0.1))) "saving 2.4 months at full credibility, 0.96 at 0.4, under the 1.5 withheld")
    (is (>= (:customers (cell 0.0 0.2)) (:customers (cell 12.0 0.2))))))

(deftest staircase-of-nine
  (let [rows (a/staircase "fruit stall") last-row (peek rows)]
    (is (= 9 (count rows)))
    (is (close? 372.0 (:hours-shared last-row)))
    (is (close? 2300.0 (:hours-separate last-row)))
    (is (close? 9.3 (:built-shared last-row)))
    (is (close? 57.5 (:built-separate last-row)))
    (is (apply > (map :hours-per-use-shared rows)) "each kind added lowers platform hours per unit of use")
    (is (every? #(close? 40.0 (:hours-per-use-separate %)) rows) "a platform per kind never gets cheaper per use")))

(deftest shapes-of-the-run
  (let [rows (a/shapes :migrates both)
        by (into {} (map (juxt :shape identity) rows))]
    (is (= 17 (:last-kind-month (by "federation"))))
    (is (= 42 (:last-kind-month (by "a platform per kind"))))
    (is (= 1 (:kinds (by "first kind only"))))
    (is (nil? (:last-kind-month (by "first kind only"))) "not every kind entered: no month, not month 0")
    (is (= 120 (count (:series (by "federation")))))
    (is (= [120 2700 9] ((juxt first second #(nth % 3)) (peek (:series (by "federation"))))))))

(deftest starts-and-sensitivity
  (let [starts (a/starts :migrates both)
        {:keys [base rows]} (a/sensitivity :migrates history)
        row (fn [k] (first (filter #(= k (:option %)) rows)))]
    (is (= 9 (count starts)))
    (is (every? #(= 9 (:kinds %)) starts))
    (is (= (count a/invented) (count rows)))
    (is (= 1658 (:customers base)))
    (testing "with only history migrated, credibility decides"
      (is (= "failed" (-> (row "c0") :half :outcome)))
      (is (= 0.2 (-> (row "c0") :half :value))))
    (testing "counts stay whole numbers"
      (is (= 4 (-> (row "onboard") :half :value)))
      (is (= 600 (-> (row "per-kind") :double :value))))))

(deftest least-cash-is-a-threshold
  (let [{:keys [start-cash outcome]} (a/least-cash :migrates both)]
    (is (not= "failed" outcome))
    (is (= "failed" (:outcome (market/summary :migrates both :start-cash (- start-cash 25.0))))
        "one step less and the run fails")))

(deftest credit-by-recorded-hours
  (let [full (a/credit :migrates both)
        half (a/credit :migrates both :capture 0.5)]
    (is (close? 46592.0 (-> full :platform :hours)))
    (is (close? (-> full :platform :share-of-hours) (-> full :platform :share)))
    (is (close? (second (peek (:by-capture full))) (-> full :platform :share)))
    (is (< (-> half :platform :share) (-> full :platform :share)))
    (is (close? 1.0 (reduce + (map :share (:rows half)))))
    (testing "by hand for the first kind: 5.8 units x 400 h to build, 232 h a month for 120 months"
      (let [one (a/credit :migrates both :expand? false)]
        (is (close? (+ (* 5.8 400) (* 232.0 120)) (-> one :platform :hours-separate)))
        (is (close? 0.0 (-> one :platform :hours-saved)) "one kind: sharing saves nothing")))))
