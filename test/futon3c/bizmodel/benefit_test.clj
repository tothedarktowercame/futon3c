(ns futon3c.bizmodel.benefit-test
  "Who a run benefits: capabilities read off contracts and runs, the board
  over every combination of assumptions, the holders in the glued model, and
  the Lean tables."
  (:require [clojure.test :refer [deftest is testing]]
            [futon3c.bizmodel.benefit :as b]
            [futon3c.bizmodel.causal :as c]
            [futon3c.bizmodel.federation :as fed]))

(def history "transaction history")
(def catalogue "catalogue and price list")
(def records [history catalogue])

(deftest capability-is-read-off-the-contract
  (testing "under the provider's contract a business is served and can neither leave nor take its records"
    (is (= #{b/served} (b/under-contract (fed/incumbent "fruit stall") records))))
  (testing "under the co-op's it can do all of them"
    (is (= #{b/served b/leave (b/take-record history) (b/take-record catalogue)}
           (b/under-contract (fed/coop "fruit stall") records))))
  (testing "each clause moves exactly its own outcome"
    (is (= #{b/served b/leave} (b/under-contract (fed/incumbent "fruit stall" :term 0) records)))
    (is (= #{b/served (b/take-record catalogue)}
           (b/under-contract (fed/incumbent "fruit stall" :withholds {history 4.0}) records)))
    (is (not (contains? (b/under-contract (fed/coop "fruit stall" :notice 3.0) records) b/leave)))))

(deftest verdicts-follow-benefit-shape
  (is (= "benefit" (b/verdict #{:a} #{:a :b})))
  (is (= "unchanged" (b/verdict #{:a} #{:a})))
  (is (= "harm" (b/verdict #{:a} #{})))
  (testing "something lost is a harm whatever else was gained (BenefitShape.Harms)"
    (is (= "harm" (b/verdict #{:a} #{:b :c})))))

(defn- by-holder [w] (into {} (map (juxt :holder identity)) (:holdings w)))

(deftest one-run
  (testing "a federation that lasts: movers gain four outcomes, stayers the fee cut, the provider loses both of its"
    (let [w (b/who-benefits :migrates #{history})
          h (by-holder w)
          [biz prov mem team] (:tally w)]
      (is (= "spread" (:outcome w)))
      (is (= 4 (count (:gained (h "a fruit stall that moved")))))
      (is (= [b/pay-less] (:gained (h "a fruit stall that stayed"))))
      (is (= "harm" (:verdict (h "the fruit stall provider"))))
      (is (= 2700 (:of biz)) "every business of every kind is counted, whichever provider it ends with")
      (is (= 2700 (+ (:benefited biz) (:harmed biz) (:unchanged biz))))
      (is (zero? (:harmed biz)))
      (is (= 9 (:of prov) (:harmed prov)))
      (is (= 9 (:benefited mem)))
      (is (= 1 (:benefited team)))))
  (testing "the bad case: businesses move, the fund runs out, and those that moved are harmed"
    (let [w (b/who-benefits :migrates #{history catalogue} :start-cash 3000.0
                            :contracts {:member {:wage 1.3}})
          h (by-holder w)
          moved (h "a fruit stall that moved")]
      (is (= "failed" (:outcome w)))
      (is (pos? (:count moved)))
      (is (= "harm" (:verdict moved)))
      (is (= [b/served] (:lost moved)))
      (is (= (:count moved) (:harmed (first (:tally w)))))
      (is (zero? (:benefited (nth (:tally w) 2))) "and the co-op's members end with nothing")))
  (testing "nobody moves: nobody's capability changes"
    (let [w (b/who-benefits)]
      (is (every? #(= "unchanged" (:verdict %)) (:holdings w))))))

(deftest the-board-read-for-who-benefits
  (let [wb (c/who-board)
        m (into {} (map (juxt (juxt :population :outcome) identity)) (:measures wb))
        effect (into {} (map (juxt (juxt :assumption :population :outcome) identity)) (:effects wb))
        ending (into {} (map (juxt :ending identity)) (:by-ending wb))
        pop (fn [e id] (first (filter #(= id (:population %)) (:populations e))))]
    (testing "every measure accounts for all 512 runs"
      (is (= 13 (count (:measures wb))))
      (is (every? #(= 512 (+ (:every %) (:some %) (:none %))) (:measures wb))))
    (testing "leaving at a month's notice reaches some businesses in 192 runs, and every business in 36 of them"
      (is (= 36 (:every (m ["businesses" b/leave]))))
      (is (= 156 (:some (m ["businesses" b/leave]))))
      (is (= 0 (:before (m ["businesses" b/leave]))))
      (is (= 2700 (:before (m ["businesses" b/served])))))
    (testing "in 96 of the 272 runs where the fund runs out, businesses that had moved are left with no provider"
      (let [e (ending "fund runs out")]
        (is (= 272 (:runs e)))
        (is (= 96 (:runs-with-harm (pop e "businesses"))))
        (is (= 1158 (:harmed (pop e "businesses"))))))
    (testing "no run that lasts harms a business, and every run in which a business gains harms a provider"
      (doseq [label ["alive, one kind" "alive, some kinds" "alive, every kind"]]
        (is (zero? (:harmed (pop (ending label) "businesses"))))))
    (testing "the wage: it raises members' pay above base in 64 pairs, costs members their paid work in 78, and never lets a business pay less"
      (is (= {:rises 64 :falls 0} (select-keys (effect ["wage" "members" b/above-base]) [:rises :falls])))
      (is (= {:rises 0 :falls 78} (select-keys (effect ["wage" "members" b/paid-work]) [:rises :falls])))
      (is (= {:rises 0 :falls 78} (select-keys (effect ["wage" "businesses" b/pay-less]) [:rises :falls])))
      (is (some #(= {:assumption "wage" :raises "members" :lowers "businesses"} (dissoc % :pairs))
                (:against wb))))))

(deftest holders-in-the-glued-model
  (testing "the holders are a part DiagramProver glues, open at what the fund and the offer supply"
    (let [g (c/glue-parts :omit [:federation])]
      (is (:glued? g))
      (is (contains? (set (:inputs g)) :survives)))
    (is (= :holders (get-in (c/glue-parts) [:owners :stranded]))))
  (let [f (c/reduced-who-fit)
        cell (into {} (map (juxt (juxt :holder :outcome) :agree)) (:cells f))
        v (into {} (map (juxt :holder identity)) (:verdicts f))]
    (testing "who exists and who lost a customer are exact; the rest are counted"
      (is (= 512 (cell ["provider" b/every-customer])))
      (is (= 512 (:agree (v "provider"))))
      (is (= 488 (cell ["mover" b/served])))
      (is (= 488 (:agree (v "mover")))))
    (testing "the reduced model finds fewer businesses stranded than the run does"
      (is (= 72 (get-in v ["mover" :reduced "harm"])))
      (is (= 96 (get-in v ["mover" :run "harm"])))))
  (testing "the bad case: a wrong table entry shows in the fit"
    (with-redefs [c/reduced-holders (assoc-in c/reduced-holders [2 :after b/every-customer] :survives)]
      (is (< (:agree (first (filter #(= ["provider" b/every-customer] [(:holder %) (:outcome %)])
                                    (:cells (c/reduced-who-fit)))))
             512)))))

(deftest lean-tables-and-the-run
  (testing "the Lean tables on the darktower branch are the ones generated from the holders"
    (let [f (java.io.File. ^String c/lean-who-path)]
      (is (.exists f) (str "missing: " c/lean-who-path))
      (when (.exists f)
        (is (= (c/lean-who-source) (slurp f))
            "regenerate with (spit c/lean-who-path (c/lean-who-source)) and rebuild FederationHolders"))))
  (testing "four theorems about the reduced model hold of every run; two are contradicted"
    (let [claims (into {} (map (juxt :theorem :contradicted)) (c/lean-who-claims))]
      (is (= 6 (count claims)))
      (is (= 24 (claims "stranded_needs_high_wage_and_low_cash")))
      (is (= 36 (claims "leave_never_held")))
      (is (= 60 (reduce + (vals claims)))))))
