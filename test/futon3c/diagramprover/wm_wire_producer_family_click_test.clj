(ns futon3c.diagramprover.wm-wire-producer-family-click-test
  (:require [clojure.test :as t :refer [deftest testing]]
            [futon3c.diagramprover.wm-wire-producer-r9-run-tick :as run-tick]))
(deftest r9-run-tick
  (testing "producer r9-run-tick"
    (t/test-vars [#'run-tick/r9-run-tick-producer])))
