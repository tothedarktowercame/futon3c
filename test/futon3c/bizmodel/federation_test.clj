(ns futon3c.bizmodel.federation-test
  "Each test reproduces one section of the reference run,
  `python3 -I bizmodel_federation.py` in
  futon4/holes/labs/M-implementation-reconsidered (2026-12-09)."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [futon3c.bizmodel.core :as bm]
            [futon3c.bizmodel.explore :as explore]
            [futon3c.bizmodel.federation :as fed]
            [futon3c.bizmodel.market :as market]))

(defn- close? [a b] (< (Math/abs (- (double a) (double b))) 1e-6))

(defn- total [m] (reduce + (vals m)))

(deftest locked-in-with-the-incumbent
  (let [locked (bm/compose "fruit stall, locked in" (fed/customer "fruit stall") (fed/incumbent "fruit stall"))
        {:keys [months why]} (bm/exit-cost locked "a fruit stall" "the fruit stall suite vendor")]
    (is (empty? (bm/requests locked)) "the incumbent meets every request")
    (is (= 11 (dec (count (:agreements locked)))) "one agreement per function, besides the contract")
    (is (close? 17.4 (reduce + (for [a (:agreements locked) c (:stipulatesReciprocal a)]
                                 (:resourceQuantity c))))
        "monthly fee")
    (is (close? 8.5 months))
    (is (= ["a fruit stall must not terminate the suite contract before the term ends, or else a fruit stall must pay the 3 months remaining to the fruit stall suite vendor"
            "the fruit stall suite vendor may withhold transaction history"
            "the fruit stall suite vendor may withhold catalogue and price list"]
           why))))

(deftest served-by-the-coop
  (let [served (bm/compose "fruit stall, served" (fed/customer "fruit stall") (fed/coop "fruit stall")
                           (fed/platform ["fruit stall"]))
        {:keys [months why]} (bm/exit-cost served "a fruit stall" "the fruit stall co-op")]
    (is (empty? (bm/requests served)))
    (is (close? 1.0 months))
    (is (= 1 (count why)))))

(deftest a-few-more-needs-each-time
  (let [path (fed/expansion-path "fruit stall")]
    (is (= ["fruit stall" "registry" "school" "kitchen" "makerspace" "care home" "clinic"
            "co-op shop" "credit union"]
           (map :kind path)))
    (testing "the shortfall of composing each co-op with the platform so far is the path's extra"
      (doseq [[i {:keys [kind extra]}] (map-indexed vector path)]
        (let [gap (bm/shortfall (fed/coop kind) (fed/platform (map :kind (take i path))))]
          (is (close? (reduce + extra) (total gap)) kind))))
    (is (every? true? (map close? [5.8 1.0 0.5 0.4 0.2 0.3 0.2 0.2 0.7]
                           (map #(reduce + (:extra %)) path))))
    (testing "the kitchen, after fruit stall, registry and school"
      (let [gap (bm/shortfall (fed/coop "kitchen") (fed/platform ["fruit stall" "registry" "school"]))]
        (is (= #{"capability: inventory" "capability: supplier intel" "capability: banking"}
               (set (keys gap))))
        (is (close? 0.2 (gap "capability: inventory")))))))

(deftest what-a-months-customers-call-for
  (let [demand {"fruit stall" 45 "kitchen" 70 "registry" 60}
        ks (keys demand)
        service (fn [d] (into {} (map (fn [[k n]] [(str k " service") n])) d))
        federation (apply bm/compose "federation" (fed/platform ks) (map fed/coop ks))
        {:keys [bought levels]} (bm/requirements federation (service demand))
        apart (apply merge-with +
                     (for [[k n] demand]
                       (:bought (bm/requirements (bm/compose k (fed/platform [k]) (fed/coop k))
                                                 (service {k n})))))
        caps (reduce + (for [[s l] levels :when (.startsWith ^String s "capability: ")] l))
        nine (apply bm/compose "federation of nine" (fed/platform (fed/kinds)) (map fed/coop (fed/kinds)))
        idle (:bought (bm/requirements nine (service (zipmap (fed/kinds) (repeat 0.0)))))]
    (is (close? 1344.0 (bought "operating hours")))
    (is (close? 1744.0 (apart "operating hours")))
    (is (close? 1.52 (bought "hosting")))
    (is (close? 3.52 (apart "hosting")))
    (is (close? 7.6 caps))
    (is (close? 372.0 (idle "operating hours")) "platform hours for nine kinds with nobody served")))

(deftest checks-on-the-federation-of-nine
  (let [ks (fed/kinds)
        nine (apply bm/compose "federation of nine" (fed/platform ks) (map fed/coop ks))
        levied (apply bm/compose "with a levy" (fed/platform ks :levy 0.5) (map fed/coop ks))
        reseller (bm/extend-model (fed/coop "kitchen") "a co-op reselling the incumbent's suite"
                                  :statements [(bm/regulative "the kitchen co-op" :may "withhold"
                                                              :Bdir "transaction history")])]
    (is (= 99 (count (bm/duality nine))) "the co-ops use the platform and promise nothing back")
    (is (= "the federation platform -> the fruit stall co-op: capability: stock" (first (bm/duality nine))))
    (is (empty? (bm/duality levied)))
    (is (close? 28.75 (reduce + (for [a (:agreements levied) c (:stipulatesReciprocal a)]
                                 (:resourceQuantity c)))))
    (is (empty? (bm/conflicts nine)))
    (is (empty? (bm/unenforced nine)))
    (is (= [["the kitchen co-op may withhold transaction history"
             "the kitchen co-op must not withhold transaction history, or else the federation arena may suspend the kitchen co-op"]]
           (bm/conflicts reseller))
        "a co-op that inherits the closed suite's term contradicts the federation's")))

(deftest rules-over-a-record
  (let [rules (fed/ownership "the kitchen co-op" ["member-a" "member-b"] {"member-a" 40.0 "member-b" 40.0})
        events [{:provider "member-a" :receiver "the kitchen co-op" :action :work
                 :resourceConformsTo "operating hours" :resourceQuantity 32.0}
                {:provider "member-b" :action :claim :resourceConformsTo "a share"}]
        facts #{"a work event of member-a is recorded" "no work event of member-b is recorded"}
        {:keys [commitments statements]} (bm/run-record rules events facts)
        work (filter #(= :work (-> % :commitment :action)) commitments)]
    (is (= [32.0 0.0] (map :happened work)))
    (is (= [8.0 40.0] (map :short work)))
    (is (= ["idle" "broken"] (map :status statements)))
    (is (= "the kitchen co-op may refer the claim to the federation arena"
           (:or-else (second statements))))))

(deftest models-are-edn
  (let [ks (fed/kinds)
        nine (apply bm/compose "federation of nine" (fed/platform ks) (map fed/coop ks))]
    (is (= nine (edn/read-string (pr-str nine))))))

(deftest explorer-view
  (let [v (explore/view ["fruit stall" "registry" "school"])
        kitchen (first (filter #(= "kitchen" (:kind %)) (:candidates v)))]
    (is (= ["fruit stall" "registry" "school"] (map :kind (:served v))))
    (is (close? 7.3 (-> v :platform :units)))
    (is (= "kitchen" (:kind (first (:candidates v)))) "least extra first")
    (is (close? 0.4 (:extra kitchen)))
    (is (= #{"inventory" "supplier intel" "banking"} (set (map first (:adds kitchen)))))
    (is (= [8.5 1.0] ((juxt :exit-incumbent :exit-coop) (first (:served v)))))
    (is (= 33 (-> v :checks :one-sided)))
    (is (zero? (-> (explore/view ["fruit stall"] :levy 0.5) :checks :one-sided)))
    (is (= 6 (count (:candidates v))))
    (is (string? (explore/b64 v)))))

(deftest market-numbers-come-from-the-models
  (let [none (market/derive-kind "fruit stall" #{})
        hist (market/derive-kind "fruit stall" #{"transaction history"})
        both (market/derive-kind "fruit stall" #{"transaction history" "catalogue and price list"})
        path (market/derive-path "fruit stall" #{})]
    (is (close? 17.4 (:fee none)) "what the stall pays the incumbent")
    (is (close? 13.92 (:price none)) "what it would pay the co-op")
    (is (close? 5.8 (:run-h none)))
    (is (close? 232.0 (:own-platform-h none)))
    (is (close? 3.0 (:term none)))
    (is (= [5.5 1.5 0.0] (map :unrelieved [none hist both])) "migration takes rebuilding off the customer")
    (is (= [0.0 6.0 8.0] (map :migrate-h [none hist both])) "and puts hours on the co-op")
    (is (every? true? (map close? [232.0 272.0 292.0] (map :platform-h path)))
        "the shared platform grows by the extra only")))

(deftest market-run
  (let [all #{"transaction history" "catalogue and price list"}
        none (market/summary)
        both (market/summary :migrates all)
        apart (market/summary :migrates all :shared-platform? false)
        second-month (fn [r] (:entered-month (second (:kinds r))))]
    (testing "with nothing migrated, leaving costs more than any saving is worth, so nobody moves"
      (is (zero? (:customers none)))
      (is (= "failed" (:outcome none))))
    (testing "with the withheld records migrated, the federation spreads"
      (is (= "spread" (:outcome both)))
      (is (pos? (:customers both)))
      (is (every? some? (map :entered-month (:kinds both)))))
    (is (< (second-month both) (second-month apart)) "a platform per kind reaches the second kind later")
    (is (< (:fund-end apart) (:fund-end both)))
    (is (= both (market/summary :migrates all)) "the same seed gives the same run")))

(def ^:private python-run
  "A run of futon4's federation_gtm.py, with the lock-in it drew (gtm_reference.py)."
  (delay (edn/read-string (slurp (io/resource "futon3c/bizmodel/gtm_reference.edn")))))

(defn- agrees-with-python? [variant opts]
  (let [r (apply market/simulate (mapcat identity (assoc opts :lock (:lock @python-run))))
        py (get-in @python-run [:runs variant])]
    (and (= (:customers py) (mapv :customers (:series r)))
         (every? true? (map close? (:fund py) (map :fund (:series r))))
         (= (:entered py)
            (into {} (map (juxt :kind :entered-month)) (filter :entered-month (:kinds r)))))))

(deftest market-run-reproduces-the-python-run
  (testing "on the same businesses: customers every month, the fund every month, and each entry month"
    (is (agrees-with-python? "shared" {}))
    (is (agrees-with-python? "platform-per-kind" {:shared-platform? false}))
    (is (agrees-with-python? "own-track-record" {:shared-track? false}))
    (is (agrees-with-python? "onboard-7" {:onboard 7})))
  (testing "and a different setting does not pass for the same run"
    (is (not (agrees-with-python? "onboard-7" {})))
    (is (not (agrees-with-python? "shared" {:shared-platform? false})))))

(deftest fund-allocated-by-recorded-work
  (let [r (market/simulate :migrates #{"transaction history" "catalogue and price list"})
        full (market/allocate r)
        half (market/allocate r :capture {"operating the platform" 0.5 "building the platform" 0.5})
        none (market/allocate r :capture {"operating the platform" 0.0 "building the platform" 0.0})
        platform (fn [rows] (first (filter #(= market/platform-team (:agent %)) rows)))]
    (is (= 10 (count full)) "the platform team and nine co-ops")
    (is (close? 1.0 (reduce + (map :share full))))
    (is (close? (:fund-end r) (reduce + (map :amount full))) "the whole fund is allocated")
    (is (close? (reduce + (map :resourceQuantity (:work r))) (reduce + (map :hours full))))
    (is (not-any? :claim-refused? full))
    (testing "work that is recorded less earns a smaller share, though the hours were worked"
      (is (= (:hours (platform full)) (:hours (platform half))))
      (is (< (:share (platform half)) (:share (platform full)))))
    (testing "an agent with no recorded work has its claim refused by the ownership rule"
      (is (:claim-refused? (platform none)))
      (is (zero? (:amount (platform none)))))))
