(ns futon3c.arxana.pattern-feedback-backfill-test
  (:require [clojure.test :refer [deftest is]]
            [futon3c.arxana.pattern-feedback :as feedback]
            [futon3c.arxana.pattern-feedback-backfill :as sut]
            [futon3c.arxana.queries :as queries]
            [futon3c.xiang.turn-store :as turn-store]))

(defn turn [id pattern]
  {:id id :record
   {:created_at "2026-01-02T03:04:05.000Z"
    :reply_text (str "done\nPattern " pattern ": adapted — narrowed it")
    :proposed_patterns [{:patterns [(str "~" pattern)]
                         :shown_text {:pattern pattern :path (str pattern ".flexiarg")
                                      :sha256 "shown"}}]}})

(deftest dry-run-promotes-only-exact-shown-focused-turns
  (let [writes (atom [])
        rows [(turn "turn-focused" "p/a")
              (turn "turn-no-focus" "p/b")
              (update-in (turn "turn-no-shown" "p/c") [:record :proposed_patterns 0]
                         dissoc :shown_text)]]
    (with-redefs [turn-store/list-records (fn [& _] rows)
                  queries/records-by-type
                  (fn [_ {:keys [after]}]
                    (if after
                      {:status :ok :records [] :truncated? false}
                      {:status :ok
                       :records [{:asserted-content {:hou/turn "turn-focused"}}]
                       :truncated? false}))
                  feedback/plan
                  (fn [_ t]
                    (swap! writes conj (:id t))
                    {:rows [:would-write]})]
      (let [result (sut/backfill! {:graph-store :graph :turn-store :turns})]
        (is (= :dry-run (:mode result)))
        (is (= 3 (:fixed-form-count result)))
        (is (= 2 (:shown-revision-count result)))
        (is (= 1 (:eligible-count result)))
        (is (= 2 (:unlinked-count result)))
        (is (= {:would-write 1} (:results result)))
        (is (= ["turn-focused"] @writes))))))

(deftest write-mode-retains-historical-time-and-receipt
  (let [saved (atom nil)
        row (turn "turn-focused" "p/a")]
    (with-redefs [turn-store/list-records (fn [& _] [row])
                  queries/records-by-type
                  (fn [& _] {:status :ok
                             :records [{:asserted-content {:hou/turn "turn-focused"}}]
                             :truncated? false})
                  feedback/plan (fn [& _] {:rows [:ok]})
                  feedback/write! (fn [_ t]
                                    (is (= "2026-01-02T03:04:05.000Z"
                                           (get-in t [:pattern_use :at])))
                                    {:written "feedback-1"})
                  turn-store/update-record!
                  (fn [_ id f]
                    (reset! saved [id (f (:record row))]))]
      (let [result (sut/backfill! {:graph-store :graph :turn-store :turns :write? true})]
        (is (= {:written 1} (:results result)))
        (is (= "feedback-1" (get-in @saved [1 :pattern_feedback :written])))
        (is (= "adapted" (get-in @saved [1 :pattern_use :outcome])))))))
