(ns futon3c.cascade.link-coverage-test
  "Planted cases: a new open item with no row is listed, never dropped; closed items are not
  counted; a gap-only item is reported apart; an unreadable newest run refuses."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [cheshire.core :as json]
            [futon3c.cascade.link-coverage :as lc])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(defn- tmp-dir [] (str (Files/createTempDirectory "lc-test" (make-array FileAttribute 0))))

(defn- write-run! [root run-id input]
  (let [d (io/file root run-id)]
    (.mkdirs d)
    (spit (io/file d "manifest.edn") (pr-str {:sources {:missions "x"}}))
    (spit (io/file d "input.edn") input)))

(defn- fixture []
  (let [root (tmp-dir)
        seed (str (io/file root "seed.edn"))
        dec (str (io/file root "link-decisions.json"))
        rea (str (io/file root "link-reasons.json"))]
    (spit seed (pr-str {:cards [{:id "B01" :sources ["M-seeded"] :foundations ["K5"]}]
                        :gaps [{:id "G1" :items ["M-gap-only"]}]}))
    (spit dec (json/generate-string {"acceptance" {} "links" {"M-linked" {"target" "capability:K5"}}
                                     "benefit-ambiguous-or-shadow" {"M-ambiguous" {"target" "unclear"}}}))
    (spit rea (json/generate-string {"acceptance" {} "reasons" {"M-reasoned" {"target" "reason:stale" "reason" "stale"}}}))
    (write-run! root "20261127T000000.000Z-a"
                (pr-str {:items [{:id :M-seeded :state-group :started}
                                 {:id :M-linked :state-group :started}
                                 {:id :M-ambiguous :state-group :unstarted}
                                 {:id :M-reasoned :state-group :unstarted}
                                 {:id :M-gap-only :state-group :started}
                                 {:id :M-brand-new :state-group :unstarted}
                                 {:id :M-closed-new :state-group :completed}]}))
    {:root root :seed-path seed :decisions-path dec :reasons-path rea}))

(deftest a-new-item-with-no-row-is-listed
  (let [res (lc/coverage (fixture))]
    (is (= :ok (:status res)))
    (is (= 6 (:open res)) "the completed item is not open")
    (is (= 4 (:rowed res)) "seed source, link, ambiguous row and reason all count as rows")
    (is (= ["M-gap-only"] (:gap-only res)))
    (is (= ["M-brand-new"] (:unrowed res)))))

(deftest an-unreadable-newest-run-refuses
  (let [opts (fixture)]
    (write-run! (:root opts) "20261127T010000.000Z-b" "not edn {")
    (let [res (lc/coverage opts)]
      (is (= [:refused :unreadable] [(:status res) (:reason res)]))
      (is (not (contains? res :unrowed))))))

(deftest no-field-run-refuses
  (is (= :no-field-run (:reason (lc/coverage {:root (tmp-dir)})))))
