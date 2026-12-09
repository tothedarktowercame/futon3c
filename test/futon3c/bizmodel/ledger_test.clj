(ns futon3c.bizmodel.ledger-test
  "The credit ledger: each rule on a ledger small enough to work by hand,
  then on a drawn population and on the FUTON commit history."
  (:require [clojure.test :refer [deftest is testing]]
            [futon3c.bizmodel.ledger :as l]
            [futon3c.bizmodel.tc :as tc]))

(def tiny
  "ann does 4 units in period 0 and stops; bob does 1 a period from period 1."
  (into [{:project "p" :period 0 :member "ann" :units 4.0}]
        (for [p (range 1 9)] {:project "p" :period p :member "bob" :units 1.0})))

(defn- close? [a b] (< (Math/abs (- (double a) (double b))) 1e-9))

(defn- paid [entries rule member period]
  (reduce + 0.0 (for [x (l/payouts entries rule) :when (and (= member (:member x)) (= period (:period x)))]
                  (:amount x))))

(deftest rules-by-hand
  (testing "dilution: ann's 4 units against bob's 4 by period 4 is a half, and it agrees with tc/credit-share"
    (is (close? 1.0 (paid tiny [:dilution {}] "ann" 0)))
    (is (close? 0.5 (paid tiny [:dilution {}] "ann" 4)))
    (is (close? (/ 4.0 12.0) (paid tiny [:dilution {}] "ann" 8)))
    (is (close? (tc/credit-share 1.0 1.0 3 6)
                (paid [{:project "q" :period 1 :member "a" :units 1.0}
                       {:project "q" :period 2 :member "a" :units 1.0}
                       {:project "q" :period 3 :member "a" :units 1.0}
                       {:project "q" :period 4 :member "b" :units 1.0}
                       {:project "q" :period 5 :member "b" :units 1.0}
                       {:project "q" :period 6 :member "b" :units 1.0}]
                      [:dilution {}] "a" 6))))
  (testing "decay with a half-life of 2: after 4 periods ann's 4 units weigh 1, against bob's 1 + .71 + .5 + .35"
    (let [bob (+ 1.0 (Math/pow 0.5 0.5) 0.5 (Math/pow 0.5 1.5))]
      (is (close? (/ 1.0 (+ 1.0 bob)) (paid tiny [:decay {:half-life 2.0}] "ann" 4)))))
  (testing "current: ann is paid only in the period she worked"
    (is (close? 1.0 (paid tiny [:current {}] "ann" 0)))
    (is (zero? (paid tiny [:current {}] "ann" 1))))
  (testing "cap at 0.6 with two members: ann is held to 0.6 while she would have more, then falls below it"
    (is (close? 0.6 (paid tiny [:cap {:cap 0.6}] "ann" 1)))
    (is (close? 0.4 (paid tiny [:cap {:cap 0.6}] "bob" 1)))
    (is (close? 0.5 (paid tiny [:cap {:cap 0.6}] "ann" 4))))
  (testing "a cap that cannot hold (one member, or cap times members below 1) leaves equal shares and still pays everything out"
    (is (close? 1.0 (paid tiny [:cap {:cap 0.6}] "ann" 0)))
    (is (close? 0.5 (paid tiny [:cap {:cap 0.3}] "ann" 3))))
  (testing "hybrid with nothing kept and no cap is decay; with everything kept it is dilution"
    (is (close? (paid tiny [:decay {:half-life 2.0}] "ann" 5)
                (paid tiny [:hybrid {:keep 0.0 :half-life 2.0 :cap 1.0}] "ann" 5)))
    (is (close? (paid tiny [:dilution {}] "ann" 5)
                (paid tiny [:hybrid {:keep 1.0 :half-life 2.0 :cap 1.0}] "ann" 5)))))

(deftest every-rule-pays-the-income-out
  (let [entries (l/population :seed 3)
        periods-live (fn [] (reduce + 0 (for [[_ es] (group-by :project entries)]
                                         (- (inc (apply max (map :period entries))) (apply min (map :period es))))))]
    (doseq [rule (butlast l/rules)]
      (is (close? (periods-live) (reduce + 0.0 (map :amount (l/payouts entries rule)))) (str rule)))
    (testing "except :current, which leaves a project's income unpaid in a period nobody worked on it"
      (is (< (reduce + 0.0 (map :amount (l/payouts entries [:current {}]))) (periods-live))))
    (testing "the cap is respected wherever enough members hold weight"
      (is (every? #(<= (:amount %) (+ 0.25 1e-9))
                  (let [pays (l/payouts entries [:cap {:cap 0.25}])
                        n (frequencies (map (juxt :project :period) pays))]
                    (filter #(>= (n [(:project %) (:period %)]) 4) pays)))))))

(deftest members-and-comparison
  (let [m (into {} (map (juxt :member identity)) (l/members tiny [:dilution {}]))]
    (testing "ann worked one period and is paid in nine; what she is paid after the first is while idle"
      (is (= 1 (:periods-worked (m "ann"))))
      (is (close? (- (:paid (m "ann")) 1.0) (:paid-while-idle (m "ann"))))
      (is (zero? (:paid-while-idle (m "bob")))))
    (testing "the two are paid the whole income between them"
      (is (close? 9.0 (+ (:paid (m "ann")) (:paid (m "bob")))))))
  (let [rows (into {} (map (juxt :rule identity)) (l/compare-rules tiny))]
    (testing "against dilution, decay pays the one who stopped less and the one who stayed more"
      (is (= [1 1] ((juxt :paid-more :paid-less) (rows "decay"))))
      (is (< (:paid-while-idle (rows "decay")) (:paid-while-idle (rows "dilution"))))
      (is (zero? (:paid-while-idle (rows "current")))))
    (testing "dilution pays the early member more per unit than the late one; decay narrows it"
      (is (> (:early-per-unit (rows "dilution")) (:late-per-unit (rows "dilution"))))
      (is (< (/ (:early-per-unit (rows "decay")) (:late-per-unit (rows "decay")))
             (/ (:early-per-unit (rows "dilution")) (:late-per-unit (rows "dilution"))))))))

(deftest one-more-unit
  (let [two (conj tiny {:project "new" :period 6 :member "cat" :units 1.0})
        gain (fn [rule] (into {} (map (juxt :project :gain)) (l/stay-or-move two rule "bob" 7 :horizon 1)))]
    (testing "under dilution a unit on the project bob has not touched is worth more than one on his own"
      (is (> ((gain [:dilution {}]) "new") ((gain [:dilution {}]) "p"))))
    (testing "the gain is the rise in pay: half of 'new' for two periods when bob matches cat's one unit"
      (is (close? 1.0 ((gain [:dilution {}]) "new"))))
    (testing "a member at the cap gains nothing from more work on that project"
      (is (close? 0.0 (:gain (first (filter #(= "p" (:project %))
                                            (l/stay-or-move two [:cap {:cap 0.5}] "bob" 8 :horizon 0)))))))))

(deftest sources
  (testing "the same seed draws the same ledger, and members differ in how much they do"
    (is (= (l/population :seed 5) (l/population :seed 5)))
    (let [u (map :units (l/members (l/population :seed 5) [:dilution {}]))]
      (is (> (apply max u) (* 10 (apply min u))))))
  (testing "the FUTON commit history reads as a ledger whose units are its commits"
    (let [{:keys [entries commits]} (l/futon-contributions :since "2026-11-01")]
      (is (pos? commits))
      (is (close? commits (reduce + 0.0 (map :units entries))))
      (is (every? (set l/futon-repos) (map :project entries)))
      (is (every? #(<= 0 (:period %)) entries))
      (is (some #(re-find #"^(claude|codex)-\d+$" (:member %)) entries) "signed commits carry agent ids")))
  (testing "the view has every rule for both sources"
    (doseq [src ["drawn" "futons"]]
      (let [v (l/view src)]
        (is (= (map (comp name first) l/rules) (map :rule (:rules v))))
        (is (= (:members v) (count (get-in v [:by-rule "decay"]))))))))

(deftest income-that-follows-use
  (let [two (into tiny [{:project "unused" :period 0 :member "cat" :units 1.0}])]
    (testing "an income map pays each project its own income, and a project not in it nothing"
      (let [m (into {} (map (juxt :member :paid)) (l/members two [:dilution {}] :income {"p" 2.0}))]
        (is (close? 18.0 (+ (m "ann") (m "bob"))))
        (is (zero? (m "cat"))))
      (is (= 1 (:paid-nothing (first (l/compare-rules two :income {"p" 2.0})))))
      (is (= 0 (:paid-nothing (first (l/compare-rules two)))))))
  (let [{:keys [edges by-project]} (l/futon-use)]
    (testing "use is counted between repositories only, and every repository has a row"
      (is (= (set l/futon-repos) (set (keys by-project))))
      (is (every? #(not= (:from %) (:to %)) edges))
      (is (every? #(<= 1 (:namespaces %) (:imports %)) edges)))
    (testing "futon3c imports futon2's namespaces: the largest edge"
      (is (= ["futon3c" "futon2"] ((juxt :from :to) (first edges))))
      (is (= (get-in by-project ["futon2" :imports])
             (reduce + (map :imports (filter #(= "futon2" (:to %)) edges))))))
    (testing "income by use sums to one per project, and a repository nobody imports earns nothing"
      (doseq [measure [:imports :namespaces :users]]
        (let [inc (l/income-by-use :measure measure)]
          (is (close? (count l/futon-repos) (reduce + (vals inc))))
          (is (every? #(zero? (inc %)) (for [[r u] by-project :when (zero? (:users u))] r)))))
      (is (every? #(>= % 0.5) (vals (l/income-by-use :base 0.5)))))
    (testing "the view carries the income it used"
      (is (nil? (:income (l/view "futons"))))
      (is (map? (:income (l/view "futons" :income "users"))))
      (is (nil? (:income (l/view "drawn" :income "users"))) "a drawn ledger has no repositories to measure"))))
