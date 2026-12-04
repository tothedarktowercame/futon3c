(ns futon3c.scripts.mission-scope-ingest-skip-test
  "Unchanged-write skip (2026-12-04). Shapes are as futon1b returns them:
   keyword values, nil-valued keys kept, :hx/ends / :hx/props."
  (:require [clojure.test :refer [deftest is testing]]
            [futon3c.scripts.mission-scope-ingest :as msi]))

(def ^:private unchanged-entity? @#'msi/unchanged-entity?)
(def ^:private unchanged-hyperedge? @#'msi/unchanged-hyperedge?)

(def stored-entity
  {:id "M/x" :name "x" :type :scope/loose-section :external-id "M/x"
   :source "mission-scope-tree"
   :props {:anchor/state :anchored :scope/parent nil :mission "M"}})

(def payload
  {:id "M/x" :name "x" :type "scope/loose-section" :external-id "M/x"
   :source "mission-scope-tree"
   :props {:anchor/state "anchored" :mission "M"}})

(deftest entity-skip
  (is (unchanged-entity? stored-entity payload) "same content, stored shape")
  (testing "the bad cases still write"
    (is (not (unchanged-entity? nil payload)) "absent entity")
    (is (not (unchanged-entity? stored-entity (assoc payload :name "y"))) "renamed")
    (is (not (unchanged-entity? stored-entity (assoc-in payload [:props :anchor/state] "detached")))
        "prop value changed")
    (is (not (unchanged-entity? (assoc-in stored-entity [:props :extra] 1) payload))
        "a non-nil key only in the store")
    (is (not (binding [msi/*write-buffer-has?* true]
               (unchanged-entity? stored-entity payload)))
        "an id already buffered this run merges and writes as before")))

(def stored-hx
  {:hx/id "hx|mission-scope|M/x" :hx/type :mission-scope/loose-section
   :hx/ends [{:entity-id "m" :role :entity} {:entity-id "M/x" :role :environment}]
   :hx/props {:scope/id "M/x" :anchor/state :anchored :target/state nil}
   :hx/labels [:mission-scope/loose-section]})

(def desired-hx
  {:hx/id "hx|mission-scope|M/x" :hx/type "mission-scope/loose-section"
   :hx/endpoints [{:role :entity :entity-id "m"} {:role :environment :entity-id "M/x"}]
   :props {:scope/id "M/x" :anchor/state :anchored :target/state nil}})

(deftest hyperedge-skip
  (is (unchanged-hyperedge? stored-hx desired-hx))
  (testing "the bad cases still write"
    (is (not (unchanged-hyperedge? nil desired-hx)))
    (is (not (unchanged-hyperedge? stored-hx (assoc-in desired-hx [:props :anchor/state] :detached))))
    (is (not (unchanged-hyperedge? stored-hx (update desired-hx :hx/endpoints reverse)))
        "end order changed")
    (is (not (unchanged-hyperedge? stored-hx (update desired-hx :hx/endpoints conj {:role :concept :entity-id "c"}))))))

(deftest flush-drops-entities-whose-final-content-is-unchanged
  (testing "an id ensured twice in a run (nil state first, then linked) is not re-sent when it ends as stored"
    (let [sent (atom [])
          stored {:id "M/p" :name "p" :type :scope/pattern :external-id "M/p"
                  :source "mission-scope-tree"
                  :props {:pattern/state :linked :mission "M"}}
          final {:id "M/p" :name "p" :type "scope/pattern" :external-id "M/p"
                 :source "mission-scope-tree" :penholder "api"
                 :props {:pattern/state "linked" :mission "M"}}
          changed (assoc-in (assoc final :id "M/q" :external-id "M/q") [:props :pattern/state] "detached")
          fresh (assoc final :id "M/new" :external-id "M/new")]
      (reset! @#'msi/!entity-stored {"M/p" stored
                                     "M/q" (assoc stored :id "M/q" :external-id "M/q")
                                     "M/new" nil})
      (with-redefs [msi/http-edn (fn [_ _ _ body]
                                   (swap! sent into (map :id (:entities body)))
                                   {:status 200 :body {:results []}})]
        (binding [msi/*write-buffer* {:entities (atom {"M/p" final "M/q" changed "M/new" fresh})
                                      :hyperedges (atom [])}]
          (#'msi/flush-writes! nil "http://x")))
      (is (= #{"M/q" "M/new"} (set @sent))
          "the changed entity and the new one are sent; the unchanged one is not"))))
