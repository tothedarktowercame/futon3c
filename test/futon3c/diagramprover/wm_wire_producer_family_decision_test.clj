(ns futon3c.diagramprover.wm-wire-producer-family-decision-test
  "Family test namespace for the 6 decision wire producers. Each producer is a
  support namespace (its deftest is a plain test var); one deftest per producer
  runs that var so the whole family carries a single warrant."
  (:require [clojure.test :refer [deftest testing]]
            [futon3c.diagramprover.wm-wire-producer-rates-observe :as rates-observe]
            [futon3c.diagramprover.wm-wire-producer-rates-observe-g28 :as rates-g28]
            [futon3c.diagramprover.wm-wire-producer-rates-observe-g29 :as rates-g29]
            [futon3c.diagramprover.wm-wire-producer-rates-observe-g30 :as rates-g30]
            [futon3c.diagramprover.wm-wire-producer-temperature-observe :as temperature]
            [futon3c.diagramprover.wm-wire-producer-wm-wire-r9-selection-law-decision-per-policy-argmax-test-lit :as argmax-lit]))

(defmacro ^:private defproducer
  "Define one family deftest named after the producer's record stem. Runs the
  producer's test var via clojure.test/test-vars so every assertion is reported
  once; the testing context names the producer test var and record stem, so a
  failure identifies both the producer and the record field path."
  [stem test-sym]
  `(deftest ~(symbol stem)
     (testing ~(str "producer " test-sym " record " stem)
       (clojure.test/test-vars [(var ~test-sym)]))))

(defproducer "rates-observe" rates-observe/rates-observe-producer)
(defproducer "rates-observe-g28" rates-g28/rates-observe-g28-producer)
(defproducer "rates-observe-g29" rates-g29/rates-observe-g29-producer)
(defproducer "rates-observe-g30" rates-g30/rates-observe-g30-producer)
(defproducer "temperature-observe" temperature/temperature-observe-producer)
(defproducer "wm-wire-r9-selection-law-decision-per-policy-argmax-test-lit" argmax-lit/selection-law-argmax-producer)
