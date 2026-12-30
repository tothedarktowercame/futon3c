(ns futon3c.diagramprover.wm-wire-producer-family-judge-fold-test
  (:require [clojure.test :as t :refer [deftest testing]]
            [futon3c.diagramprover.wm-wire-producer-wm-wire-r7-fold-call-enactment-fold-test-literal-fixture :as enactment-fold]))
(deftest wm-wire-r7-fold-call-enactment-fold-test-literal-fixture
  (testing "producer wm-wire-r7-fold-call-enactment-fold-test-literal-fixture"
    (t/test-vars [#'enactment-fold/enactment-fold-producer])))
