(ns futon3c.giraffe.held-order-test
  "The order written after readings keeps held items last. Kept apart from
  excursions-test, which cannot load while futon2.aif.outer-score is absent."
  (:require [clojure.test :refer [deftest is]]
            [futon3c.giraffe.excursions :as ge]))

(deftest held-rows-come-after-not-ready-rows-in-source-order
  (let [row (fn [id status order unblocks]
              {:id id :status status :source-order order :unblocks unblocks :cone unblocks})
        out (ge/after-reading-order
             [(row :held-early :held 0 5)
              (row :blocked :not-ready 1 0)
              (row :unread :undetermined 2 0)
              (row :go :ready 3 0)
              (row :held-late :held 4 9)])]
    (is (= [:go :unread :blocked :held-early :held-late] (mapv :id out)))
    (is (= [1 2 3 4 5] (mapv :rank out)))))
