(ns futon3c.bizmodel.standing-test
  "Scores against rings and unseen work: each score on graphs small enough
  to work by hand, then on the FUTON dispatch graph."
  (:require [clojure.test :refer [deftest is testing]]
            [futon3c.bizmodel.ledger :as l]
            [futon3c.bizmodel.standing :as s]))

(defn- close? [a b] (< (Math/abs (- (double a) (double b))) 1e-6))

(deftest pagerank-by-hand
  (testing "it sums to 1, and with no edges everyone is equal"
    (let [pr (s/pagerank ["a" "b" "c"] {})]
      (is (close? 1.0 (reduce + (vals pr))))
      (is (close? (/ 1.0 3) (pr "a")))))
  (testing "two members crediting each other are equal; a third nobody credits has less"
    (let [pr (s/pagerank ["a" "b" "c"] {["a" "b"] 1.0 ["b" "a"] 1.0})]
      (is (close? (pr "a") (pr "b")))
      (is (< (pr "c") (pr "a")))
      (is (close? 1.0 (reduce + (vals pr))))))
  (testing "a star: the one everyone credits stands highest, and weights split a member's credit"
    (let [pr (s/pagerank [] {["a" "hub"] 1.0 ["b" "hub"] 1.0 ["c" "hub"] 3.0 ["c" "a"] 1.0})]
      (is (= "hub" (key (apply max-key val pr))))
      (is (> (pr "a") (pr "b")))))
  (testing "the two-node chain a->b with damping 0.5 has the closed form b = 3/5... a = 2/5"
    (let [pr (s/pagerank ["a" "b"] {["a" "b"] 1.0} :damping 0.5)]
      ;; b passes to nobody, so its credit is spread: a = .25 + .25 b, b = .25 + .25 b + .5 a
      (is (close? 0.4 (pr "a")))
      (is (close? 0.6 (pr "b"))))))

(deftest council-by-hand
  (let [truth {"a" 6.0 "b" 3.0 "c" 1.0}]
    (testing "with no noise the panel sees the work exactly"
      (is (close? 0.6 ((s/council truth :noise 0.0) "a"))))
    (testing "it sums to 1 and the same seed gives the same view"
      (is (close? 1.0 (reduce + (vals (s/council truth :seed 4)))))
      (is (= (s/council truth :seed 4) (s/council truth :seed 4)))
      (is (not= (s/council truth :seed 4) (s/council truth :seed 5))))
    (testing "when the whole error is shared, a second judge changes nothing"
      (is (close? ((s/council truth :shared 1.0 :judges 1 :seed 2) "a")
                  ((s/council truth :shared 1.0 :judges 9 :seed 2) "a"))))
    (testing "a captured panel over-rates the member it is captured by"
      (is (> ((s/council truth :noise 0.0 :captured {"c" 3.0}) "c") 0.1)))))

(deftest unseen-work-and-rings
  (let [work {"dir" 0.0 "w1" 10.0 "w2" 10.0 "w3" 10.0 "solo" 10.0}
        edges {["dir" "w1"] 10.0 ["dir" "w2"] 10.0 ["dir" "w3"] 10.0}
        sc (s/scores work edges :noise 0.0)]
    (testing "the one who asked for the work has no commits and the highest standing on the graph"
      (is (zero? (get-in sc [:count "dir"])))
      (is (= "dir" (key (apply max-key val (:pagerank sc)))))
      (is (zero? (get-in sc [:council "dir"])) "a council judging commits does not see it either")
      (is (pos? (get-in sc [:blend "dir"]))))
    (testing "a ring of two padding 20 commits each: the count and the graph reward it, the council does not"
      (let [r (into {} (map (juxt :score identity)) (:scores (s/ring-test work edges :ring ["w3" "solo"] :extra 20.0 :noise 0.0)))]
        (is (close? (/ 60.0 80.0) (get-in r ["count" :ring-after])))
        (is (> (get-in r ["pagerank" :times]) 1.0))
        (is (close? 1.0 (get-in r ["council" :times])))
        (is (< 1.0 (get-in r ["blend" :times]) (get-in r ["pagerank" :times])))
        (is (= 3 (get-in r ["count" :others])))))
    (testing "a ring that has the panel's ear gains from the council too"
      (let [r (into {} (map (juxt :score identity))
                    (:scores (s/ring-test work edges :ring ["w3" "solo"] :extra 20.0 :noise 0.0 :captured 3.0)))]
        (is (> (get-in r ["council" :times]) 1.0))))
    (testing "the ring's extra commits are recorded as asked for by the next member, and by nobody else"
      (let [[w e] (s/with-ring work edges ["w3" "solo"] 5.0)]
        (is (= 15.0 (w "w3") (w "solo")))
        (is (= 5.0 (e ["solo" "w3"]) (e ["w3" "solo"])))
        (is (= 10.0 (e ["dir" "w1"])))))))

(deftest shared-error-does-not-average-out
  (let [work (zipmap (map #(str "m" %) (range 40)) (map #(+ 1.0 %) (range 40)))
        by (into {} (map (juxt (juxt :judges :shared) :misjudged))
                 (s/council-error work [[1 0.0] [25 0.0] [25 1.0]] :noise 0.8))]
    (is (> (by [1 0.0]) (by [25 0.0])) "independent errors: more judges, fewer members misjudged")
    (is (> (by [25 1.0]) (by [25 0.0])) "shared errors: 25 judges are as wrong as one")))

(deftest on-the-futon-history
  (let [d (l/futon-dispatches)
        v (s/view)]
    (testing "every commit read is on an edge, a channel, self-dispatched or without a trailer"
      (is (= (:commits d) (+ (reduce + (vals (:edges d))) (reduce + (vals (:channels d))) (:self d) (:undispatched d)))))
    (testing "an agent named without a session is an edge, not a channel"
      (is (not-any? #(re-matches #"[a-z]+-\d+" %) (keys (:channels d)))))
    (testing "each score sums to 1 over the members"
      (doseq [k [:count :pagerank :council :blend]]
        (is (close? 1.0 (reduce + (map k (:rows v)))) (str k))))
    (testing "some member stands at least three times higher on the graph than by count: work asked for, not committed"
      (is (some #(and (pos? (:count %)) (> (:pagerank %) (* 3 (:count %))) (> (:asked-for %) (:commits %))) (:rows v))))
    (testing "the figures carry what they were computed from"
      (let [w (:warrant v)]
        (is (= (set l/futon-repos) (set (keys (:repositories w)))))
        (is (every? #(re-matches #"[0-9a-f]{10}" %) (vals (:repositories w))))
        (is (every? w [:history :unit :member :graph :not-on-the-graph :pagerank :council :left-out]))))
    (testing "the ledger's view carries one too, naming the income"
      (is (re-find #"invented" (get-in (l/view "futons") [:warrant :income])))
      (is (re-find #"users" (get-in (l/view "futons" :income "users") [:warrant :income])))
      (is (nil? (:warrant (l/view "drawn")))))))
