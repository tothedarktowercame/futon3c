(ns futon3c.arxana.pattern-feedback-test
  (:require [clojure.test :refer [deftest is]]
            [futon3c.arxana.pattern-feedback :as sut]
            [futon3c.arxana.records :as records]
            [futon3c.arxana.store-http :as http]
            [futon3c.arxana.turn-mention-writer :as mentions]
            [futon3c.circus.hou-store :as hou-store]))

(def turn-ref
  (records/make-external-reference
   {:ref/kind :evidence-text :store/id "futon1b/evidence" :store/endpoint "x"
    :record/id "ev/body/text" :schema/authority :futon1b/evidence-text
    :valid-time "now" :revision/digest "turn-sha"}))

(def focus
  (records/make-clusion
   {:type-revision [:hou/focus 1]
    :endpoints [{:role :evidence :kind :external-ref
                 :target {:ref/id (:id turn-ref) :revision/digest "turn-sha"}}]
    :asserted-content {:hou/turn "turn-f" :hou/at "now" :hou/rule :named-items
                       :hou/relations [] :hou/associated-radius 1 :hou/hop-bound 0
                       :hou/evidence-pin [] :hou/sources []}}))

(def turn
  {:id "turn-f" :evidence_id "ev" :source_text "operator" :origin "operator"
   :pattern_use {:source "line" :pattern "p/a" :outcome "rejected"
                 :rejection_kind "text" :text "THEN is stale" :at "now"}
   :proposed_patterns [{:patterns ["~p/a"] :shown_source "驴/previous-round"
                        :ranked [{:id "p/a" :rank 1 :score 0.72}
                                 {:id "p/b" :rank 2 :score 0.61}]
                        :shown_text {:pattern "p/a" :path "p/a.flexiarg"
                                     :sha256 "shown-sha"}}]
   :lu_ranked {:candidate_ids ["p/a" "p/b"] :ranked [{:id "p/a" :rank 1}]}})

(deftest feedback-links-focus-turn-and-the-exact-shown-pattern-revision
  (let [calls (atom [])]
    (with-redefs [hou-store/headers-for-turn (fn [& _] {:headers [focus]})
                  mentions/field-evidence (fn [& _] {:reference turn-ref})
                  http/append-batch! (fn [_ _ rows] (swap! calls conj rows) {:ok {}})]
      (let [result (sut/write! {:graph-store :stub :pattern-library "/library"} turn)
            rows (first @calls)
            feedback (->> rows (filter #(= :clusion/assert (:operation %))) first :record)
            pattern-ref (->> rows (filter #(= :external-reference/assert (:operation %)))
                             (map :record) (filter #(= :pattern-file (:ref/kind %))) first)]
        (is (string? (:written result)))
        (is (= [:pattern/feedback 2] (:type-revision feedback)))
        (is (= [(:id focus) (:id turn-ref) (:id pattern-ref)]
               (mapv #(or (get-in % [:target :clusion/id])
                           (get-in % [:target :ref/id]))
                     (:endpoints feedback))))
        (is (= "shown-sha" (:revision/digest pattern-ref))
            "a later file edit cannot retarget the application backlink")
        (is (= {:pattern-id "p/a" :outcome "rejected" :rejection-kind "text"
                :text "THEN is stale" :shown-source "驴/previous-round"
                :candidate-ids ["p/a" "p/b"] :shown-rank 1 :shown-score 0.72
                :at "now"}
               (:asserted-content feedback)))))))

(deftest feedback-waits-for-focus-and-refuses-a-pattern-that-was-not-shown
  (with-redefs [hou-store/headers-for-turn (fn [& _] {:pending :header-absent})
                mentions/field-evidence (fn [& _] {:reference turn-ref})]
    (is (= :focus-header-absent (:pending (sut/plan {:pattern-library "/library"} turn)))))
  (is (= :shown-pattern-mismatch
         (:failed (sut/plan {:pattern-library "/library"}
                            (assoc-in turn [:pattern_use :pattern] "p/not-shown"))))))
