(ns futon3c.bizmodel.tc-test
  "Triangle Cubed's rules as models: the worked figures in the notes come out
  of the functions, the checks find what the notes themselves call open, and
  the rules act on the market run."
  (:require [clojure.test :refer [deftest is testing]]
            [futon3c.bizmodel.analytics :as a]
            [futon3c.bizmodel.core :as bm]
            [futon3c.bizmodel.market :as market]
            [futon3c.bizmodel.tc :as tc]))

(def history #{"transaction history"})

(defn- close? [x y] (< (Math/abs (- (double x) (double y))) 1e-6))

(deftest worked-figures-from-the-notes
  (testing "credit: 30 of 100 a period for ten periods, then nothing"
    (is (close? 0.30 (tc/credit-share 30 100 10 10)))
    (is (close? 0.15 (tc/credit-share 30 100 10 20)))
    (is (close? (/ 3.0 25) (tc/credit-share 30 100 10 25))))
  (testing "payout: 4M with a 1M floor; a leader scored at 1% gets 1% of the 3M"
    (let [p (tc/payout 4e6 1e6 {"leader" 1.0 "rest" 99.0})]
      (is (close? 30000.0 (get-in p ["leader" :share])))
      (is (close? 4e6 (reduce + (map :total (vals p)))))))
  (testing "price: 14 of 35 is running; the notes' example keeps 25 of 35"
    (is (close? (/ 25.0 35) (:notes-example (tc/price-room 0.0))))
    (is (close? 0.6 (:largest-discount (tc/price-room 0.0))))
    (is (close? 0.4 (:for-pay (tc/price-room 0.2)))))
  (testing "exit: worth 1M, leavers did 60%, they owe 400K"
    (is (close? 400000.0 (:debt (tc/exit-terms 1e6 0.6))))
    (let [m (tc/spin-out "a venture" 1e6 0.6)]
      (is (empty? (bm/duality m)) "the venture is given and the debt is given back")
      (is (close? 400000.0 (-> m :agreements first :stipulatesReciprocal first :resourceQuantity)))))
  (testing "blend: half each, and the halves are each made to sum to 1 first"
    (let [b (tc/blend {"a" 1 "b" 3} {"a" 30 "b" 10})]
      (is (close? 0.5 (b "a")))
      (is (close? 1.0 (reduce + (vals b)))))))

(deftest rules-compose-with-the-federation
  (let [f (tc/findings ["fruit stall" "registry"])
        of (fn [check] (map :statement (filter #(= check (:check %)) (:rows f))))]
    (is (empty? (:unmet f)) "every request is met, the lease of work records included")
    (is (zero? (-> f :counts :conflicts)))
    (testing "no duty in the notes carries a consequence"
      (is (= 21 (-> f :counts :duties-from-the-notes) (-> f :counts :no-or-else-from-the-notes))))
    (testing "the checks reach three of the questions the notes leave open"
      (is (some #{"a steward"} (of "nobody appoints or defines")))
      (is (not-any? #{tc/council "a fruit stall" "a customer"} (of "nobody appoints or defines"))
          "the council is appointed, a customer is defined, a fruit stall signs")
      (is (some #(re-find #"founder must hand over control" %) (of "no time, condition or consequence")))
      (is (some #(re-find #"must pay the floor" %) (of "no or-else"))))
    (testing "each question the notes name is either reached by a check that fired or marked as out of reach"
      (doseq [{:keys [check lacks]} tc/named-open]
        (is (if check (seq (of check)) (string? lacks)))))
    (testing "a levy for the platform removes the one-sided agreements"
      (is (= 22 (-> f :counts :one-sided)))
      (is (zero? (-> (tc/findings ["fruit stall" "registry"] :levy 0.5) :counts :one-sided))))
    (testing "the bad case for the appointment check: let someone appoint stewards and it stops firing"
      (let [m (bm/extend-model (tc/governance) "with appointed stewards"
                               :statements [(bm/regulative "all members" :may "appoint" :Bdir tc/steward)])]
        (is (some #{tc/steward} (tc/unappointed (tc/governance))))
        (is (not-any? #{tc/steward} (tc/unappointed m)))))
    (testing "an open choice changes the statements"
      (let [says (fn [& choice] (set (map bm/say (bm/all-statements (apply tc/rules choice)))))]
        (is (some #(re-find #"at least 67%" %) (says :exit-threshold 0.67)))
        (is (some #(re-find #"must not see a member's work" %) (says :visibility :private-by-default)))
        (is (not-any? #(re-find #"must not see a member's work" %) (says)))))))

(deftest consulting-is-the-first-stage
  (let [c (tc/consultancy 3)]
    (is (= 3 (count (:agreements c))))
    (is (empty? (bm/requests c)))
    (is (close? 48.0 (get-in (bm/requirements c {"consulting days" 6.0}) [:bought "operating hours"]))))
  (testing "no consulting: the run as before"
    (is (= 1658 (:customers (market/summary :migrates history))))
    (is (= (dissoc (market/summary :migrates history) :work)
           (dissoc (market/summary :migrates history :consulting nil) :work))))
  (testing "consulting income brings the second kind forward"
    (let [plain (market/summary :migrates history)
          cons (market/summary :migrates history :consulting {:clients 30})]
      (is (< (-> cons :kinds second :entered-month) (-> plain :kinds second :entered-month)))
      (is (some #(= "consulting" (:work %)) (:work cons)))))
  (testing "it keeps the firm alive when nobody can be won, and does not pay for a second kind"
    (let [r (market/summary :consulting {:clients 30})]
      (is (= "stalled" (:outcome r)))
      (is (= 1 (count (:kinds r))))))
  (testing "clients who trust the team move when strangers do not: catalogue migrated, 4.0 left, saving 4.8"
    (let [mig #{"catalogue and price list"}]
      (is (zero? (:customers (market/summary :migrates mig :months 12))))
      (is (pos? (:customers (market/summary :migrates mig :months 12 :consulting {:clients 30 :trust 1.0}))))
      (is (zero? (:customers (market/summary :migrates mig :months 12 :consulting {:clients 30 :trust 0.5})))
          "trust 0.5 is worth 2.4 months, under the 4.0 withheld"))))

(deftest scoring-and-leaving-over-the-run
  (let [hours (a/scoring :migrates history)
        diff (a/scoring :migrates history :basis "difference")
        platform (fn [s] (first (filter #(= market/platform-team (:agent %)) (:rows s))))]
    (is (close? 1.0 (reduce + (map :share (:rows hours)))))
    (is (close? (:by-hours (platform hours)) (:share (platform hours)))
        "all work traced and the council counting hours: the blend is the share of hours")
    (is (> (:share (platform diff)) (* 2 (:share (platform hours)))))
    (is (< (:share (platform (a/scoring :migrates history :capture 0.0))) (:share (platform hours))))
    (testing "the exit debt uses the same score, so it moves with it"
      (let [l-hours (a/leaving :migrates history) l-diff (a/leaving :migrates history :basis "difference")
            r (first (:rows l-hours)) d (first (:rows l-diff))]
        (is (= 9 (count (:rows l-hours))))
        (is (close? (:debt r) (* (:value r) (- 1 (:leavers-share r)))))
        (is (> (:debt d) (* 2 (:debt r))))
        (is (> (:stayers-hours-per-use r) (:platform-hours-per-use l-hours))
            "a co-op that stops using the platform leaves the others more hours per unit of use")))))
