(ns futon3c.xiang.scope-rules-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [cheshire.core :as json]
            [futon3c.logic.xiang :as lx]
            [futon3c.transport.http :as http]
            [futon3c.xiang.scope-rules :as scopes]
            [futon3c.xiang.turn-acts :as ta]))

(def fixture
  (edn/read-string (slurp (io/resource "futon3c/xiang/turn_acts_fixtures/scope-session.edn"))))
(def acts (vec (mapcat :acts fixture)))

(defn- response-body [response]
  (json/parse-string (:body response) true))

(deftest within-edges-use-the-labelled-r3-opener-and-r1-fallback
  (let [edges (scopes/within-edges acts)
        isolated [{:id "isolated-f-s1-0" :kind :explore :author "operator"
                   :turn "isolated" :at "2026-09-28T23:02:00Z"}
                  {:id "isolated-f-s2-0" :kind :explore :author "operator"
                   :turn "isolated" :at "2026-09-28T23:02:00Z"}]]
    (is (some #(= {:act "claude-18-turn-87-f-s2-0"
                   :within "claude-18-turn-87-f-s1-0"
                   :rule "R3" :opener-kind :propose} %)
              edges))
    (is (not-any? #(= "claude-18-turn-87-f-s1-0" (:act %)) edges))
    ;; a turn's first fragment is not governed by the previous turn's opener:
    ;; the rules look inside the act's own turn, as the mined rules did
    (is (not-any? #(= "fixture-turn-2-f-s1-0" (:act %)) edges))
    (is (some #(= {:act "fixture-turn-2-r-0" :within "fixture-turn-2-f-s1-0"
                   :rule "R4" :opener-kind :prioritize} %)
              edges))
    (is (some #(= {:act "fixture-turn-2-r-1" :within "fixture-turn-2-r-0"
                   :rule "R5" :opener-kind :report} %)
              edges))
    (is (= [{:act "isolated-f-s2-0" :within "isolated-f-s1-0"
             :rule "R1" :opener-kind :explore}]
           (scopes/within-edges isolated)))))

(deftest scope-for-turn-is-this-turn-plus-one-previous-reply
  (let [edges (scopes/scope-for-turn acts "fixture-turn-3")]
    (is (every? #{"fixture-turn-3-f-s1-0" "fixture-turn-2-r-0"
                 "fixture-turn-2-r-1"}
                (map :act edges)))
    (is (= #{"fixture-turn-3-f-s1-0" "fixture-turn-2-r-0" "fixture-turn-2-r-1"}
           (set (map :id (scopes/acts-for-turn acts "fixture-turn-3")))))))

(deftest scopes-route-returns-offset-acts-and-404s-unknown-turn
  (let [service {:config {:scope-acts {"fixture-session" acts}}}
        route (ns-resolve 'futon3c.transport.http 'handle-xiang)
        request {:request-method :get :uri "/api/alpha/xiang/scopes"
                 :query-string "session=fixture-session&turn=fixture-turn-2"}]
    (with-redefs-fn {#'http/xiang-turn-service (constantly service)}
      (fn []
        (let [body (response-body (route request {}))]
          (is (= 200 (:status (route request {}))))
          (is (= "fixture-turn-2" (:turn body)))
          (is (= scopes/version (:rules-version body)))
          (is (some #(= {:id "fixture-turn-2-r-0" :kind "report"
                         :text "reported progress" :start 0 :end 16 :side "agent"}
                        %)
                    (:acts body))))))
    (let [bad (route (assoc request :query-string
                            "session=fixture-session&turn=missing") {})]
      (is (= 404 (:status bad))))))

(deftest open-edges-match-the-per-turn-kernel-answer
  ;; close-pairs builds one ports-context for the session instead of calling
  ;; turn-ports twice per turn. The OPEN edges it yields must be exactly the
  ;; explicit or inferred pairs whose opener turn-ports reports closed in
  ;; some turn, which is what the twice-per-turn version computed.
  (let [turns (distinct (map :turn acts))
        per-turn (map #(ta/turn-ports acts %) turns)
        closed (into #{} (mapcat :closed-this-turn) per-turn)
        by-id (into {} (map (juxt :id identity) acts))
        pairs (distinct (concat (lx/explicit-answers acts)
                                (mapcat #(map (juxt :answer :opener) (:inferred %)) per-turn)))
        expected (set (for [[answer opener] pairs
                            :when (and (contains? closed opener)
                                       (get by-id answer) (get by-id opener)
                                       (lx/port-act? (get by-id opener)))]
                        [answer opener]))
        edges (scopes/opens-edges acts)]
    (is (seq expected) "the fixture has at least one closed port")
    (is (= expected (set (map (juxt :act :within) edges))))
    (is (every? #(= "OPEN" (:rule %)) edges))))

(deftest concurrent-cold-requests-share-one-computation
  ;; The stall of 2026-12-03: every request that missed the cache ran the
  ;; kernel itself. Eight callers on one uncached act stream must start one.
  (let [calls (atom 0)
        acts [{:id (str "single-flight-" (random-uuid)) :turn "t1" :kind :ask :author "operator"}]]
    (with-redefs [futon3c.xiang.scope-rules/close-pairs
                  (fn [_] (swap! calls inc) (Thread/sleep 300) [])]
      (let [results (mapv deref (doall (repeatedly 8 #(future (futon3c.xiang.scope-rules/opens-edges acts)))))]
        (is (= 1 @calls))
        (is (every? #(= [] %) results))
        (futon3c.xiang.scope-rules/opens-edges acts)
        (is (= 1 @calls) "a later request is served from the cache")))))

(deftest failed-computation-is-not-left-in-flight
  (let [acts [{:id (str "single-flight-" (random-uuid)) :turn "t1" :kind :ask :author "operator"}]]
    (with-redefs [futon3c.xiang.scope-rules/close-pairs (fn [_] (throw (ex-info "boom" {})))]
      (is (thrown? clojure.lang.ExceptionInfo (futon3c.xiang.scope-rules/opens-edges acts))))
    (with-redefs [futon3c.xiang.scope-rules/close-pairs (fn [_] [])]
      (is (= [] (futon3c.xiang.scope-rules/opens-edges acts))))))

(defn- reset-scope-caches! []
  (reset! @#'scopes/opens-cache {})
  (reset! @#'scopes/closure-cache []))

(defn- from-scratch [stream]
  (reset-scope-caches!)
  (set (scopes/opens-edges stream)))

(deftest per-turn-cache-agrees-with-full-recomputation
  ;; Grow the session one turn at a time with the caches kept, and compare
  ;; each step with a computation that starts from empty caches.
  (let [prefixes (map (fn [n] (vec (mapcat :acts (take n fixture))))
                      (range 1 (inc (count fixture))))
        expected (mapv from-scratch prefixes)]
    (reset-scope-caches!)
    (doseq [[stream want] (map vector prefixes expected)]
      (is (= want (set (scopes/opens-edges stream)))))))

(deftest a-new-turn-asks-the-kernel-about-that-turn-only
  (let [all-but-last (vec (mapcat :acts (butlast fixture)))
        asked (atom [])
        real ta/turn-closure]
    (reset-scope-caches!)
    (scopes/opens-edges all-but-last)
    (with-redefs [ta/turn-closure (fn [ctx turn & more] (swap! asked conj turn) (apply real ctx turn more))]
      (scopes/opens-edges acts))
    ;; the two-argument form calls the three-argument one through the var
    (is (= [(:turn (last fixture))] (distinct @asked)))))

(deftest a-changed-earlier-turn-is-recomputed
  ;; An answer added to an early turn after the cache was filled must show.
  (let [opener (first (filter #(and (= "operator" (:author %)) (lx/port-act? %)) acts))
        late-answer {:id "late-answer" :kind :withdraw :author "operator"
                     :turn (:turn opener) :record (:record opener)
                     :at (:at opener) :target (:id opener) :text "withdrawn"}
        changed (conj acts late-answer)
        want (from-scratch changed)]
    (reset-scope-caches!)
    (scopes/opens-edges acts)
    (is (= want (set (scopes/opens-edges changed))))
    (is (not= (from-scratch acts) want) "the added answer changes the edges")))
