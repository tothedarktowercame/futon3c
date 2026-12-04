(ns futon3c.watcher.commit-mission-attribution-test
  (:require [clojure.test :refer [deftest is testing]]
            [futon3c.mission-ids :as mission-ids]
            [futon3c.watcher.commit-mission-attribution :as sut]))

(def known
  {"M-alpha" "demo-d/mission/alpha"
   "M-beta" "demo-d/mission/beta"})

(defn- attrs [commit]
  (sut/mission-attributions
   (merge {:subject "ordinary" :body "ordinary" :files-changed []} commit)
   known))

(deftest explicit-trailer-is-checked-and-wins
  (let [a (attrs {:body "work\n\nMission: M-alpha"
                  :subject "M-alpha: work"})]
    (is (= 1 (count a)))
    (is (= {:mission-id "M-alpha" :endpoint "demo-d/mission/alpha" :rule :trailer}
           (select-keys (first a) [:mission-id :endpoint :rule])))
    (is (re-find #"40 of 40" (:confidence-note (first a))))))

(deftest subject-can-name-several-known-missions
  (let [a (attrs {:subject "M-alpha and M-beta advance"})]
    (is (= ["M-alpha" "M-beta"] (mapv :mission-id a)))
    (is (every? #(= :subject (:rule %)) a))
    (is (every? #(re-find #"18 of 20" (:confidence-note %)) a))))

(deftest unchecked-and-body-only-identifiers-are-absent
  (testing "unknown and dotted companion ids do not resolve"
    (is (empty? (attrs {:subject "M-unknown and M-alpha.notes"}))))
  (testing "a known id only in the body is not attributed"
    (is (empty? (attrs {:body "mentions M-alpha"}))))
  (testing "an unknown trailer is not attributed"
    (is (empty? (attrs {:body "Mission: M-unknown"})))))

(deftest subject-safety-filters
  (is (empty? (attrs {:subject "inbox-zero: pre-witnessing baseline, M-alpha"})))
  (is (empty? (attrs {:subject "M-alpha work"
                      :files-changed (mapv #(str "holes/missions/M-x" % ".md")
                                           (range 6))}))))

(deftest known-missions-use-canonical-endpoint-constructor
  (let [missions (sut/known-missions)
        endpoint (get missions "M-first-flights")]
    (is (string? endpoint) "the real watched mission document must exist")
    (is (= (mission-ids/mission-doc-id "futon3c-d" "M-first-flights")
           endpoint))))
