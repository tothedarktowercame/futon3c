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

(def sample-history
  {:commits 2
   :rows [{:sha "a" :repo "demo-d" :mission-id "M-alpha"
           :endpoint "demo-d/mission/alpha" :rule :trailer :confidence-note "40/40"}
          {:sha "b" :repo "demo-d" :mission-id "M-beta"
           :endpoint "demo-d/mission/beta" :rule :subject :confidence-note "18/20"}]})

(deftest backfill-default-is-read-only-and-skips-absent
  (let [lookups (atom [])]
    (with-redefs [sut/history-attributions (constantly sample-history)
                  sut/commit-mission-edge-count (constantly 0)
                  sut/*entity-status* (fn [e] (swap! lookups conj e)
                                        (if (.endsWith e "beta") :absent :present))
                  sut/*post-edge!* (fn [& _] (throw (ex-info "must not post" {})))]
      (is (= {:commits 2 :attributions 2 :by-rule {:trailer 1 :subject 1}
              :missions 2 :absent-endpoints ["demo-d/mission/beta"] :would-write 1}
             (sut/backfill-edges! {})))
      (is (= 2 (count @lookups)) "each distinct endpoint is checked once"))))

(deftest writing-carries-identity-and-attribution-props
  (let [calls (atom [])
        run! (fn []
               (with-redefs [sut/history-attributions (constantly sample-history)
                             sut/commit-mission-edge-count (constantly 0)
                             sut/*entity-status* (constantly :present)
                             sut/*post-edge!* (fn [type endpoints labels props]
                                                (swap! calls conj [type endpoints labels props])
                                                {:ok? true :hx/id (str type endpoints)})]
                 (sut/backfill-edges! {:write? true})))]
    (is (= 2 (:written (run!))))
    (let [[type endpoints labels props] (first @calls)]
      (is (= ["a" "demo-d/mission/alpha"] endpoints))
      (is (= ["v05" "phase-3" "demo-d"] labels))
      (is (= {"repo" "demo-d" "phase" 3 "relation/provenance" "trailer"
              "mission-id" "M-alpha" "attribution/confidence-note" "40/40"
              "attribution/rule" "ml-c3-2026-12-04"} props))
      (is (= "code/v05/commit→mission" type)))
    (let [first-ids (mapv #(str (first %) (second %)) @calls)]
      (reset! calls []) (run!)
      (is (= first-ids (mapv #(str (first %) (second %)) @calls))
          "the same type and endpoints derive the same store ids"))))

(deftest one-post-failure-does-not-stop-the-rest
  (let [n (atom 0)]
    (with-redefs [sut/history-attributions (constantly sample-history)
                  sut/commit-mission-edge-count (constantly 0)
                  sut/*entity-status* (constantly :present)
                  sut/*post-edge!* (fn [& _] (if (= 1 (swap! n inc))
                                               {:ok? false :status 500}
                                               {:ok? true}))]
      (let [result (sut/backfill-edges! {:write? true})]
        (is (= 1 (:written result)))
        (is (= 1 (count (:failed result))))
        (is (= 2 @n))))))

(deftest unreachable-store-stops-before-endpoint-or-post
  (with-redefs [sut/history-attributions (constantly sample-history)
                sut/commit-mission-edge-count (fn [] (throw (ex-info "offline" {})))
                sut/*entity-status* (fn [_] (throw (ex-info "not reached" {})))
                sut/*post-edge!* (fn [& _] (throw (ex-info "not reached" {})))]
    (is (= :store-unreachable (:status (sut/backfill-edges! {:write? true}))))))
