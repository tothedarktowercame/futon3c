(ns futon3c.diagramprover.wm-wire-producer-family-flight-test
  "FAMILY-flight (E-kimi-task-124, M-warrant-limit): the 7 remaining flight producer
  namespaces merged into one test namespace.

  Each producer below was renamed from wm_wire_producer_<stem>_test.clj to
  wm_wire_producer_<stem>.clj (namespace likewise, dropping -test) and is
  otherwise unchanged: same code, same deftest, same immutable record under
  test/fixtures/wire-producers/. One warrant is now carried by this family
  namespace instead of 7, so an edit to flight code makes one producer
  warrant stale rather than up to 7.

  One deftest per producer, named after the producer's record stem. Each
  runs its producer's deftest through clojure.test/test-vars, named as a
  literal var: the warrant's dependency record follows literal var
  references only, so a runtime ns-interns lookup would leave the flight
  code out of this warrant (claude-1, 2026-09-28: it did, 48 definitions
  reached), so each assertion is reported once, a failure
  still names the record field path (the producers wrap each leaf
  comparison in (testing (pr-str path))), and the producer is named by the
  (testing producer <ns>) context wrapped around the run."
  (:require [clojure.test :as t :refer [deftest testing]]
            [futon3c.diagramprover.wm-wire-producer-ask-out-step :as ask-out-step]
            [futon3c.diagramprover.wm-wire-producer-c2-chosen-precedence :as c2-chosen-precedence]
            [futon3c.diagramprover.wm-wire-producer-measured-tick-observe :as measured-tick-observe]
            [futon3c.diagramprover.wm-wire-producer-publication-enact-observe :as publication-enact-observe]
            [futon3c.diagramprover.wm-wire-producer-publication-publication-observe :as publication-publication-observe]
            [futon3c.diagramprover.wm-wire-producer-publication-r0-test-observe :as publication-r0-test-observe]
            [futon3c.diagramprover.wm-wire-producer-wm-wire-r1-outer-cascade-flight-entry-chosen-target-test-lit :as wm-wire-r1-outer-cascade-flight-entry-chosen-target-test-lit]))
(deftest ask-out-step
  (testing "producer futon3c.diagramprover.wm-wire-producer-ask-out-step"
    (t/test-vars [#'ask-out-step/ask-out-step-producer])))

(deftest c2-chosen-precedence
  (testing "producer futon3c.diagramprover.wm-wire-producer-c2-chosen-precedence"
    (t/test-vars [#'c2-chosen-precedence/producer-test])))

(deftest measured-tick-observe
  (testing "producer futon3c.diagramprover.wm-wire-producer-measured-tick-observe"
    (t/test-vars [#'measured-tick-observe/measured-tick-observe-producer])))

(deftest publication-enact-observe
  (testing "producer futon3c.diagramprover.wm-wire-producer-publication-enact-observe"
    (t/test-vars [#'publication-enact-observe/producer-test])))

(deftest publication-publication-observe
  (testing "producer futon3c.diagramprover.wm-wire-producer-publication-publication-observe"
    (t/test-vars [#'publication-publication-observe/publication-observe-producer])))

(deftest publication-r0-test-observe
  (testing "producer futon3c.diagramprover.wm-wire-producer-publication-r0-test-observe"
    (t/test-vars [#'publication-r0-test-observe/r0-test-observe-producer])))

(deftest wm-wire-r1-outer-cascade-flight-entry-chosen-target-test-lit
  (testing "producer futon3c.diagramprover.wm-wire-producer-wm-wire-r1-outer-cascade-flight-entry-chosen-target-test-lit"
    (t/test-vars [#'wm-wire-r1-outer-cascade-flight-entry-chosen-target-test-lit/wm-wire-r1-outer-cascade-flight-entry-chosen-target-test-lit-producer])))
