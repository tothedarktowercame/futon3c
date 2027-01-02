(ns futon3c.xiang.lu-rerank-test
  "驴 reranker: pool construction (embedding leg + graph leg, earlier records
  only), the verbatim-quote ground, and the embedding fallback. Synthetic text
  only; the embedding search and the 驴 seat are stubbed. Run:
  clojure -M:test -n futon3c.xiang.lu-rerank-test"
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [futon3c.agency.pattern-use :as pattern-use]
            [clojure.test :refer [deftest is testing]]
            [futon3c.arxana.pattern-proposals :as proposals]
            [futon3c.arxana.pattern-occurrences :as occurrences]
            [futon3c.xiang.lu-rerank :as lu]
            [futon3c.xiang.turn-service]
            [futon3c.xiang.turn-store :as ts]))

(defn- temp-store []
  (ts/store (str (java.nio.file.Files/createTempDirectory
                  "lu-rerank-" (make-array java.nio.file.attribute.FileAttribute 0)))))

(defn- record!
  [store id over]
  (let [record (merge {:origin "operator" :agent_id "claude-3"
                       :session_id "sess-1" :turn_id id
                       :created_at "2026-10-24T00:00:00Z"
                       :source_text (str "operator words of " id
                                         " that a verbatim quote can be taken from")
                       :reply_text "reply words"}
                      over)]
    (if (ts/read-record store id)
      (ts/update-record! store id #(merge % record))
      (ts/write-record-id! store id record)))
  store)

(def verdict
  "A stored :pattern_verdicts map with one occurrence and one partial."
  {:version 1 :at "x" :window [] :reader "馬-sonnet"
   :patterns [{:pattern "~occ/found-occurrence" :status "occurrence"}
              {:pattern "~occ/found-partial" :status "partial"}
              {:pattern "~occ/not-seeded" :status "void"}]})

(def graph
  {:edges [{:a "occ/found-occurrence" :b "graph/why-nbr" :kind "why"}
           {:a "occ/found-occurrence" :b "graph/cocited-nbr" :kind "co-cited"}
           {:a "occ/found-partial" :b "graph/why-nbr" :kind "co-cited"}
           {:a "occ/not-seeded" :b "graph/void-nbr" :kind "why"}]})

(defn- stub-search [results]
  (fn [& _] (vec results)))

(deftest pool-combines-embedding-and-graph-legs-earlier-records-only
  (let [store (temp-store)]
    ;; an earlier record of the session carrying verdicts
    (record! store "turn-early" {:created_at "2026-10-24T00:01:00Z"
                                 :pattern_verdicts verdict})
    ;; a LATER record's verdicts must not seed (b)
    (record! store "turn-late-other" {:created_at "2026-10-24T00:03:00Z"
                                      :pattern_verdicts
                                      (assoc-in verdict [:patterns 0 :pattern]
                                                "~later/should-not-seed")})
    ;; a same-moment other-session record must not seed either
    (record! store "turn-other-session" {:session_id "sess-2"
                                         :created_at "2026-10-24T00:00:30Z"
                                         :pattern_verdicts verdict})
    (record! store "turn-n" {:created_at "2026-10-24T00:02:00Z"})
    (with-redefs [lu/embedding-top (stub-search ["emb/one" "emb/two"])
                  occurrences/read-turn
                  (fn [_ t]
                    (if (= "turn-early" (:id t))
                      {:rows [{:pattern "occ/found-occurrence" :status "occurrence"}
                              {:pattern "occ/not-seeded" :status "void"}
                              {:pattern "occ/found-partial" :status "partial"}]}
                      {:rows []}))
                  lu/load-graph (constantly graph)]
      (let [pool (lu/candidate-pool store "turn-n")]
        (is (= ["emb/one" "emb/two" "graph/why-nbr" "graph/cocited-nbr"] pool)
            "embedding leg first, then graph neighbours of the earlier
            occurrence/partial seeds only, ranked by best edge kind")
        (is (not (some #(str/starts-with? % "later/") pool))
            "a later record's verdicts do not seed the graph leg")
        (is (not (some #{"graph/void-nbr"} pool))
            "a void pattern's neighbours are not seeded")))))

(deftest seeds-come-from-gcc-in-turn-order-without-field-fallback
  (let [forbidden (reify clojure.lang.ILookup
                    (valAt [_ _] (throw (AssertionError. "pattern_verdicts field read")))
                    (valAt [_ _ _] (throw (AssertionError. "pattern_verdicts field read"))))]
    (with-redefs [ts/read-record
                  (fn [_ _] {:session_id "sess-1" :created_at "2026-10-24T00:02:00Z"})
                  ts/list-records
                  (fn [& _] [{:id "turn-a" :record
                              {:session_id "sess-1" :origin "operator"
                               :created_at "2026-10-24T00:00:00Z" :pattern_verdicts forbidden}}
                             {:id "turn-b" :record
                              {:session_id "sess-1" :origin "operator"
                               :created_at "2026-10-24T00:01:00Z" :pattern_verdicts forbidden}}])
                  occurrences/read-turn
                  (fn [_ t]
                    {:rows (case (:id t)
                             "turn-a" [{:pattern "~first" :status "partial"}]
                             "turn-b" [{:pattern "second" :status "occurrence"}
                                       {:pattern "first" :status "occurrence"}]
                             [])})]
      (is (= ["first" "second"] (lu/seed-patterns :stub "turn-now" :stub)))
      (is (= 0 (:skipped-turns (meta (lu/seed-patterns :stub "turn-now" :stub))))))))

(deftest seeds-read-only-the-last-n-earlier-turns
  ;; list-records serves newest first; ten earlier turns, so the two oldest
  ;; fall outside the bound and a later turn is not read at all.
  (let [read (atom [])
        rec (fn [i] {:id (format "turn-%02d" i)
                     :record {:session_id "sess-1" :origin "operator"
                              :created_at (format "2026-10-24T00:%02d:00Z" i)}})]
    (with-redefs [ts/read-record
                  (fn [_ _] {:session_id "sess-1" :created_at "2026-10-24T00:10:00Z"})
                  ts/list-records (fn [& _] (mapv rec (range 11 -1 -1)))
                  occurrences/read-turn
                  (fn [_ t] (swap! read conj (:id t))
                    {:rows [{:pattern (str "p" (:id t)) :status "occurrence"}]})]
      (is (= (mapv #(str "pturn-" (format "%02d" %)) (range 2 10))
             (lu/seed-patterns :stub "turn-now" :stub)))
      (is (= lu/seed-turn-limit (count @read))))))

(deftest rerank-reads-the-published-graph-when-opts-name-none
  ;; The live listener (start-live!) passes no :graph. Until 2027-01-01
  ;; rerank then built the pool from the embedding leg alone.
  (let [store (temp-store)]
    (record! store "turn-early" {:created_at "2026-10-24T00:01:00Z"})
    (record! store "turn-n" {:created_at "2026-10-24T00:02:00Z"})
    (with-redefs [lu/embedding-top (stub-search ["emb/one"])
                  occurrences/read-turn
                  (fn [_ t]
                    (if (= "turn-early" (:id t))
                      {:rows [{:pattern "occ/found-occurrence" :status "occurrence"}]}
                      {:rows []}))
                  lu/load-graph (constantly graph)]
      (is (some #{"graph/why-nbr"}
                (:candidate_ids (lu/rerank {:ask (fn [_] "[]")} store "turn-n")))
          "the graph leg is in the live pool"))))

(deftest a-pick-with-a-non-verbatim-quote-is-dropped-and-next-taken
  (let [store (temp-store)]
    (record! store "turn-q" {:source_text
                             "the operator asked for a verbatim quote ground here"})
    (with-redefs [lu/embedding-top (stub-search ["q/a" "q/b" "q/c"])
                  lu/load-graph (constantly nil)]
      (let [ask (fn [_] (json/generate-string
                         [{:pattern "q/a" :quote "these words appear nowhere at all"}
                          {:pattern "q/b" :quote "a verbatim quote ground here"}
                          {:pattern "q/c" :quote "asked for a verbatim quote ground here"}]))]
        (is (= [{:id "q/b" :rank 1 :quote "a verbatim quote ground here"}
                {:id "q/c" :rank 2 :quote "asked for a verbatim quote ground here"}]
               (:ranked (lu/rerank {:ask ask} store "turn-q")))
            "the non-verbatim pick is dropped and the next one taken")))))

(deftest typed-or-nil-failed-ask-gives-embedding-fallback-with-a-reason
  (let [store (temp-store)]
    (record! store "turn-f" {:source_text "some operator text"})
    (with-redefs [lu/embedding-top (stub-search ["f/one" "f/two" "f/three"])
                  lu/load-graph (constantly nil)]
      (let [quota (lu/rerank {:ask (fn [_] {:failure_kind "model/quota"
                                             :http_status 429})} store "turn-f")]
        (is (= "embedding-fallback" (:source quota)))
        (is (= "model/quota" (:reason quota)))
        (is (= {:failure_kind "model/quota" :http_status 429} (:model_outcome quota)))
        (is (= ["f/one" "f/two" "f/three"] (mapv :id (:ranked quota)))))
      (let [nil-result (lu/rerank {:ask (fn [_] nil)} store "turn-f")]
        (is (= "model/error" (:reason nil-result)))
        (is (= "model/error" (get-in nil-result [:model_outcome :failure_kind]))))
      (let [thrown (lu/rerank {:ask (fn [_] (throw (ex-info "seat down" {})))}
                              store "turn-f")]
        (is (= "embedding-fallback" (:source thrown)))
        (is (re-find #"ask-error" (str (:reason thrown))))
        (is (= 3 (count (:ranked thrown)))))
      (let [zero (lu/rerank {:ask (fn [_] "[]")} store "turn-f")]
        (is (= "embedding-fallback" (:source zero)))
        (is (= "zero-surviving-picks" (:reason zero)))))))

(deftest listener-stores-the-rerank-model-outcome
  (let [store (temp-store)]
    (record! store "turn-model-outcome" {})
    (with-redefs [lu/embedding-top (stub-search ["f/one" "f/two" "f/three"])
                  lu/load-graph (constantly nil)
                  proposals/write! (fn [& _] {:written 0})]
      (lu/handle-event {:store store :off-switch "/does/not/exist"
                        :ask (fn [_] {:failure_kind "model/quota" :http_status 429})}
                       {:event :recorded :id "turn-model-outcome"}))
    (is (= {:failure_kind "model/quota" :http_status 429}
           (get-in (ts/read-record store "turn-model-outcome")
                   [:lu_ranked :model_outcome])))))

(deftest rerank-never-throws
  (let [store (temp-store)]
    (record! store "turn-never" {:source_text "text"})
    (with-redefs [lu/embedding-top (fn [& _] (throw (ex-info "search down" {})))
                  lu/load-graph (constantly nil)]
      (is (map? (lu/rerank {:ask (fn [_] "garbage")} store "turn-never"))))))

;; ------------------------------------------- Packet B: the record-time trigger

(defn- wait-for
  "Poll PRED up to ~5 s (the trigger runs on the namespace's own thread)."
  [pred]
  (let [deadline (+ (System/nanoTime) (* 5 (long 1e9)))]
    (loop []
      (or (pred)
          (when (< (System/nanoTime) deadline)
            (Thread/sleep 20)
            (recur))))))

(defn- stub-ask [picks]
  (fn [_] (json/generate-string
           (mapv (fn [[pid quote]] {:pattern pid :quote quote}) picks))))

(deftest a-recorded-event-writes-lu-ranked-onto-the-record
  (let [store (temp-store)
        registered (atom nil)]
    (record! store "turn-trig"
             {:source_text "the operator asked for a rerank of patterns here"})
    (with-redefs [lu/embedding-top (stub-search ["trig/emb" "trig/emb2" "trig/emb3"])
                  lu/load-graph (constantly nil)
                  futon3c.xiang.turn-service/add-turn-listener!
                  (fn [_key f] (reset! registered f) nil)]
      (lu/start! {:store store
                  :ask (stub-ask [["trig/emb" "a rerank of patterns here"]])})
      (let [f @registered]
        (is (fn? f) "start! registers a turn listener")
        (f {:event :recorded :id "turn-trig"})
        (is (wait-for #(contains? (ts/read-record store "turn-trig") :lu_ranked))
            "the :recorded event leads to :lu_ranked on the record")
        (let [lu* (:lu_ranked (ts/read-record store "turn-trig"))]
          (is (= 1 (:version lu*)))
          (is (= "驴" (:source lu*)))
          (is (= [{:id "trig/emb" :rank 1 :quote "a rerank of patterns here"}]
                 (:ranked lu*)))
          (is (number? (:ms lu*)))
          (is (string? (:at lu*))))
        ;; idempotent: a second :recorded event does not re-run the whistle
        (let [first-at (:at (:lu_ranked (ts/read-record store "turn-trig")))]
          (f {:event :recorded :id "turn-trig"})
          (Thread/sleep 300)
          (is (= first-at (:at (:lu_ranked (ts/read-record store "turn-trig"))))
              "the second :recorded event leaves the first :lu_ranked alone"))))))

(deftest the-off-switch-file-stops-the-trigger
  (let [store (temp-store)
        off (str (java.nio.file.Files/createTempDirectory
                  "lu-off-" (make-array java.nio.file.attribute.FileAttribute 0)))
        off-file (java.io.File. (str off) "lu-off")]
    (spit off-file "")
    (record! store "turn-off" {:source_text "some operator text"})
    (with-redefs [lu/embedding-top (stub-search ["off/one" "off/two" "off/three"])
                  lu/load-graph (constantly nil)]
      (lu/handle-event {:store store :off-switch (.getPath off-file)
                        :ask (stub-ask [["off/one" "some operator text"]])}
                       {:event :recorded :id "turn-off"})
      (is (not (contains? (ts/read-record store "turn-off") :lu_ranked))
          "with the off-switch file present, nothing is written")
      ;; and the same event runs when the switch is a non-existent path
      (lu/handle-event {:store store :off-switch (str off "/absent")
                        :ask (stub-ask [["off/one" "some operator text"]])}
                       {:event :recorded :id "turn-off"})
      (is (wait-for #(contains? (ts/read-record store "turn-off") :lu_ranked))
          "without the off-switch, the same trigger writes"))))

(deftest the-trigger-skips-records-with-no-source-text
  (let [store (temp-store)]
    (record! store "turn-blank" {:source_text ""})
    (with-redefs [lu/embedding-top (stub-search ["b/one" "b/two" "b/three"])
                  lu/load-graph (constantly nil)]
      (lu/handle-event {:store store
                        :ask (stub-ask [["b/one" "nothing quotable"]])}
                       {:event :recorded :id "turn-blank"})
      (is (not (contains? (ts/read-record store "turn-blank") :lu_ranked))
          "no :source_text, no rerank"))))

(deftest listener-failures-leave-stage-specific-durable-receipts
  (testing "rerank failure"
    (let [store (temp-store)]
      (record! store "turn-rerank-fail" {})
      (with-redefs [lu/rerank (fn [& _] (throw (ex-info "synthetic rerank failure" {})))]
        (lu/handle-event {:store store :off-switch "/does/not/exist"}
                         {:event :recorded :id "turn-rerank-fail"}))
      (let [record (ts/read-record store "turn-rerank-fail")]
        (is (nil? (:lu_ranked record)))
        (is (= {:failure_kind "lu/listener-error"
                :stage "rerank"
                :error "synthetic rerank failure" :attempts 1}
               (dissoc (:lu_ranked_failure record) :at))))))
  (testing "ranked-record storage failure"
    (let [store (temp-store)
          update! ts/update-record!]
      (record! store "turn-store-fail" {})
      (with-redefs [lu/rerank (fn [& _] {:ranked [] :source "驴" :ms 1})
                    ts/update-record!
                    (fn [s id f]
                      (if (:lu_ranked (f (ts/read-record s id)))
                        (throw (ex-info "synthetic store failure" {}))
                        (update! s id f)))]
        (lu/handle-event {:store store :off-switch "/does/not/exist"}
                         {:event :recorded :id "turn-store-fail"}))
      (let [record (ts/read-record store "turn-store-fail")]
        (is (nil? (:lu_ranked record)))
        (is (= "store-ranked" (get-in record [:lu_ranked_failure :stage])))
        (is (= "synthetic store failure" (get-in record [:lu_ranked_failure :error])))))))

(deftest a-successful-rerun-clears-the-listener-failure-receipt
  (let [store (temp-store)
        calls (atom 0)]
    (record! store "turn-recover" {})
    (with-redefs [lu/rerank (fn [& _]
                              (if (= 1 (swap! calls inc))
                                (throw (ex-info "first run failed" {}))
                                {:ranked [] :source "驴" :ms 1}))
                  proposals/write! (fn [& _] {:written 0})]
      (lu/handle-event {:store store :off-switch "/does/not/exist"}
                       {:event :recorded :id "turn-recover"})
      (is (contains? (ts/read-record store "turn-recover") :lu_ranked_failure))
      (lu/handle-event {:store store :off-switch "/does/not/exist"}
                       {:event :recorded :id "turn-recover"}))
    (let [record (ts/read-record store "turn-recover")]
      (is (map? (:lu_ranked record)))
      (is (not (contains? record :lu_ranked_failure))))))

(deftest a-later-turn-retries-a-failed-listener-run-up-to-the-cap
  ;; :recorded fires once per turn: the retry comes from the next turn.
  (let [store (temp-store)
        fail? (atom true)
        ranked (atom [])
        opts {:store store :off-switch "/does/not/exist"}]
    (record! store "turn-a" {:created_at "2026-10-24T00:01:00Z"})
    (with-redefs [lu/rerank (fn [_ _ id]
                              (swap! ranked conj id)
                              (if (and @fail? (= id "turn-a"))
                                (throw (ex-info "invented store busy" {}))
                                {:ranked [] :source "驴" :ms 1}))
                  proposals/write! (fn [& _] {:written 0})]
      (lu/handle-event opts {:event :recorded :id "turn-a"})
      (is (= 1 (get-in (ts/read-record store "turn-a") [:lu_ranked_failure :attempts])))
      (record! store "turn-b" {:created_at "2026-10-24T00:02:00Z"})
      (lu/handle-event opts {:event :recorded :id "turn-b"})
      (is (= 2 (get-in (ts/read-record store "turn-a") [:lu_ranked_failure :attempts]))
          "turn-b's event retried turn-a")
      (record! store "turn-c" {:created_at "2026-10-24T00:03:00Z"})
      (lu/handle-event opts {:event :recorded :id "turn-c"})
      (is (= 3 (get-in (ts/read-record store "turn-a") [:lu_ranked_failure :attempts])))
      (let [n (count (filter #{"turn-a"} @ranked))]
        (record! store "turn-d" {:created_at "2026-10-24T00:04:00Z"})
        (lu/handle-event opts {:event :recorded :id "turn-d"})
        (is (= n (count (filter #{"turn-a"} @ranked))) "capped at 3 attempts")))))

(deftest a-later-turn-recovers-a-failed-listener-run
  (let [store (temp-store)
        fail? (atom true)
        opts {:store store :off-switch "/does/not/exist"}]
    (record! store "turn-a" {:created_at "2026-10-24T00:01:00Z"})
    (with-redefs [lu/rerank (fn [_ _ id]
                              (if (and @fail? (= id "turn-a"))
                                (throw (ex-info "invented store busy" {}))
                                {:ranked [] :source "驴" :ms 1}))
                  proposals/write! (fn [& _] {:written 0})]
      (lu/handle-event opts {:event :recorded :id "turn-a"})
      (reset! fail? false)
      (record! store "turn-b" {:created_at "2026-10-24T00:02:00Z"})
      (lu/handle-event opts {:event :recorded :id "turn-b"}))
    (let [r (ts/read-record store "turn-a")]
      (is (map? (:lu_ranked r)))
      (is (not (contains? r :lu_ranked_failure))))))

(deftest policy-skips-do-not-write-listener-failure-receipts
  (let [store (temp-store)
        off-dir (java.nio.file.Files/createTempDirectory
                 "lu-policy-off-" (make-array java.nio.file.attribute.FileAttribute 0))
        off-file (java.io.File. (str off-dir) "switch")]
    (record! store "turn-policy-blank" {:source_text ""})
    (lu/handle-event {:store store :off-switch "/does/not/exist"}
                     {:event :recorded :id "turn-policy-blank"})
    (spit off-file "")
    (record! store "turn-policy-off" {})
    (lu/handle-event {:store store :off-switch (.getPath off-file)}
                     {:event :recorded :id "turn-policy-off"})
    (is (not (contains? (ts/read-record store "turn-policy-blank") :lu_ranked_failure)))
    (is (not (contains? (ts/read-record store "turn-policy-off") :lu_ranked_failure)))))

(deftest a-repeated-pick-cannot-take-two-slots
  (let [store (temp-store)]
    (record! store "turn-dup" {:source_text
                               "duplicate picks must not take two slots here"})
    (with-redefs [lu/embedding-top (stub-search ["d/one" "d/two" "d/three"])
                  lu/load-graph (constantly nil)]
      (let [ask (fn [_] (json/generate-string
                         [{:pattern "d/one" :quote "must not take two slots here"}
                          {:pattern "d/one" :quote "must not take two slots here"}
                          {:pattern "d/two" :quote "picks must not take two slots"}]))]
        (is (= [{:id "d/one" :rank 1 :quote "must not take two slots here"}
                {:id "d/two" :rank 2 :quote "picks must not take two slots"}]
               (:ranked (lu/rerank {:ask ask} store "turn-dup")))
            "the second d/one is skipped and d/two takes the next slot")))))

(deftest a-written-turn-is-read-once-until-its-record-changes
  (let [reads (atom 0)
        rec (atom {:session_id "sess-c" :origin "operator" :created_at "2026-10-24T00:00:00Z"
                   :pattern_verdicts {:at "t1"} :pattern_occurrences {:written 1}})]
    (with-redefs [ts/read-record
                  (fn [_ _] {:session_id "sess-c" :created_at "2026-10-24T00:05:00Z"})
                  ts/list-records (fn [& _] [{:id "turn-cache-a" :record @rec}])
                  occurrences/read-turn
                  (fn [_ _] (swap! reads inc) {:rows [{:pattern "p" :status "partial"}]})]
      (lu/seed-patterns :stub "turn-now" :stub)
      (lu/seed-patterns :stub "turn-now" :stub)
      (is (= 1 @reads) "an unchanged written turn is not re-read")
      (swap! rec assoc-in [:pattern_verdicts :at] "t2")
      (lu/seed-patterns :stub "turn-now" :stub)
      (is (= 2 @reads) "a re-read verdict is read again")
      (swap! rec dissoc :pattern_occurrences)
      (lu/seed-patterns :stub "turn-now" :stub)
      (lu/seed-patterns :stub "turn-now" :stub)
      (is (= 4 @reads) "an unwritten turn is always read"))))

;; --- M-pattern-donkey D4: the session's rejections reach the prompt -----------

(defn- shown
  "A record field set: PATTERN was shown with its text and the reply was REPLY."
  [pattern reply]
  {:reply_text reply
   :proposed_patterns [{:patterns [(str "~" pattern)] :job_id "j"
                        :shown_text {:pattern pattern :sha256 "x"}}]})

(deftest the-sessions-recent-rejections-are-listed-in-the-prompt
  (let [store (temp-store)
        seen (atom nil)]
    (record! store "turn-r1" (merge {:created_at "2026-10-24T00:00:01Z"}
                                    (shown "rej/first" "Pattern rej/first: rejected — about the sigil index, not this")))
    (record! store "turn-r2" (merge {:created_at "2026-10-24T00:00:02Z"}
                                    (shown "ok/used" "Pattern ok/used: applied — followed it")))
    ;; Not counted: prose, a rejection with no reason, another session, a later turn.
    (record! store "turn-r3" (merge {:created_at "2026-10-24T00:00:03Z"}
                                    (shown "rej/prose" "I rejected rej/prose because it did not fit.")))
    (record! store "turn-r4" (merge {:created_at "2026-10-24T00:00:04Z"}
                                    (shown "rej/bare" "Pattern rej/bare: rejected —")))
    (record! store "turn-r5" (merge {:created_at "2026-10-24T00:00:05Z" :session_id "other"}
                                    (shown "rej/elsewhere" "Pattern rej/elsewhere: rejected — other session")))
    (record! store "turn-r9" (merge {:created_at "2026-10-24T00:00:09Z"}
                                    (shown "rej/later" "Pattern rej/later: rejected — after the turn")))
    ;; Counted from the stored field when the settle hook has written it.
    (record! store "turn-r6" {:created_at "2026-10-24T00:00:06Z"
                              :pattern_use {:pattern "rej/stored" :source "line"
                                            :outcome "rejected" :text "no seat was capped"}})
    ;; Text faults are not scope misfits, whether already settled or parsed on demand.
    (record! store "turn-r7" (merge {:created_at "2026-10-24T00:00:07Z"}
                                    (shown "rej/text-fresh" "Pattern rej/text-fresh: rejected (text) — THEN is stale")))
    (record! store "turn-r8" {:created_at "2026-10-24T00:00:07.500Z"
                              :pattern_use {:pattern "rej/text-stored" :source "line"
                                            :outcome "rejected" :rejection_kind "text"
                                            :text "THEN is wrong"}})
    (record! store "turn-now" {:created_at "2026-10-24T00:00:08Z"
                               :source_text "the operator asked for a rerank of patterns here"})
    (is (= [{:pattern "rej/first" :reason "about the sigil index, not this"}
            {:pattern "rej/stored" :reason "no seat was capped"}]
           (lu/recent-rejections store "turn-now")))
    (with-redefs [lu/embedding-top (stub-search ["q/a"])
                  lu/load-graph (constantly nil)]
      (let [ask (fn [{:keys [prompt]}]
                  (reset! seen prompt)
                  (json/generate-string [{:pattern "q/a" :quote "a rerank of patterns here"}]))
            off (java.io.File/createTempFile "pattern-mining-off" "")]
        (.delete off)
        (binding [pattern-use/*off-switch-path* (.getPath off)]
          (let [result (lu/rerank {:ask ask} store "turn-now")]
            (is (= ["rej/first" "rej/stored"] (:rejections_shown result)))
            (is (= ["q/a"] (:candidate_ids result)))
            (is (str/includes? @seen "- rej/first: about the sigil index, not this"))
            (is (str/includes? @seen "- rej/stored: no seat was capped"))
            (is (not (str/includes? @seen "rej/prose")))
            (is (not (str/includes? @seen "rej/elsewhere")))
            (is (not (str/includes? @seen "rej/later"))))
          (spit off "")
          (let [result (lu/rerank {:ask ask} store "turn-now")]
            (is (nil? (:rejections_shown result)) "mode off")
            (is (not (str/includes? @seen "rej/first")))
            (is (= @seen (lu/prompt-for "the operator asked for a rerank of patterns here" ["q/a"]))
                "with no rejections the prompt is the old prompt")))))))

(deftest typed-pattern-use-feedback-moves-the-rerank-result
  (let [store (temp-store)
        off (java.io.File/createTempFile "pattern-mining-off" "")]
    (.delete off)
    (record! store "turn-before"
             (merge {:created_at "2026-10-24T00:00:01Z"}
                    (shown "q/a" "Pattern q/a: rejected — this pattern assumes a capped seat")))
    (record! store "turn-now" {:created_at "2026-10-24T00:00:02Z"
                               :source_text "please choose a useful pattern for this operator turn"})
    (with-redefs [lu/embedding-top (stub-search ["q/a" "q/b"])
                  lu/load-graph (constantly nil)]
      (let [ask (fn [{:keys [prompt]}]
                  (if (str/includes? prompt "q/a: this pattern assumes a capped seat")
                    (json/generate-string [{:pattern "q/b" :quote "a useful pattern for this operator"}])
                    (json/generate-string [{:pattern "q/a" :quote "a useful pattern for this operator"}])))]
        (binding [pattern-use/*off-switch-path* (.getPath off)]
          (is (= "q/b" (get-in (lu/rerank {:ask ask} store "turn-now") [:ranked 0 :id]))
              "the typed refusal changes the inference result")
          (spit off "")
          (is (= "q/a" (get-in (lu/rerank {:ask ask} store "turn-now") [:ranked 0 :id]))
              "holding the feedback channel absent restores the control result"))))))

;; ------------------------------------------------------------- step 2b: votes

(defn- vote
  [over]
  (merge {"outcome" "applied" "text" "a reason" "rejection_kind" nil
          "session" "sess-2" "turn" "turn-x" "at" "2026-10-20T00:00:00Z"
          "agent" "claude-9" "offered_with" []}
         over))

(deftest vote-lines-filters
  (let [votes {"p/a" [(vote {"session" "sess-1" "text" "same session"})
                      (vote {"outcome" nil "text" "no outcome"})
                      (vote {"outcome" "rejected" "rejection_kind" "text"
                             "text" "wording fault"})
                      (vote {"outcome" "adapted" "text" "counts"})]}]
    (is (= ["- p/a adapted by claude-9 (2026-10-20): counts"]
           (mapv :line (lu/vote-lines votes ["p/a"] "sess-1")))
        "same-session, outcome-less and text-fault votes are not shown")))

(deftest vote-lines-prefers-overlap-then-newest
  (let [votes {"p/a" [(vote {"text" "old no overlap" "at" "2026-10-18"})
                      (vote {"text" "newest no overlap" "at" "2026-10-19"})
                      (vote {"text" "overlaps pool" "at" "2026-10-17"
                             "offered_with" ["p/b" "p/c"]})]}]
    (is (= ["- p/a applied by claude-9 (2026-10-17): overlaps pool"
            "- p/a applied by claude-9 (2026-10-19): newest no overlap"]
           (mapv :line (lu/vote-lines votes ["p/a" "p/b" "p/c"] "sess-1")))
        "overlap outranks recency; per-candidate cap of 2")))

(deftest vote-lines-caps
  (let [many (vec (for [i (range 5)]
                    (vote {"text" (str "reason " i)
                           "at" (str "2026-10-1" i "T00:00:00Z")})))
        votes (into {} (map (fn [i] [(str "p/" i) many])) (range 6))]
    (testing "per-candidate cap"
      (is (= 2 (count (lu/vote-lines {"p/a" many} ["p/a"] "sess-1")))))
    (testing "overall cap takes candidates in pool order"
      (let [lines (lu/vote-lines votes ["p/0" "p/1" "p/2" "p/3" "p/4" "p/5"]
                                 "sess-1")]
        (is (= 8 (count lines)))
        (is (= ["p/0" "p/0" "p/1" "p/1" "p/2" "p/2" "p/3" "p/3"]
               (mapv :pattern lines)))))))

(deftest vote-lines-trims-long-reasons
  (let [long-reason (str/join " " (repeat 60 "word"))
        [line] (lu/vote-lines {"p/a" [(vote {"text" long-reason})]} ["p/a"]
                              "sess-1")]
    (is (str/ends-with? (:line line) "…"))
    (is (>= (+ 200 1) (count (subs (:line line)
                                   (+ 2 (count "- p/a applied by claude-9 (2026-10-20): "))))))))

(deftest prompt-with-no-votes-is-byte-identical
  (is (= (lu/prompt-for "source words" ["q/a"] nil nil)
         (lu/prompt-for "source words" ["q/a"] nil)
         (lu/prompt-for "source words" ["q/a"]))))

(deftest prompt-votes-block-wording
  (let [votes [{:pattern "p/a" :line "- p/a applied by claude-9 (2026-10-20): fit"}]
        prompt (lu/prompt-for "source words" ["q/a"] nil votes)]
    (is (str/includes? prompt "- p/a applied by claude-9 (2026-10-20): fit"))
    (is (str/includes? prompt "may concern an older wording")
        "the header says votes carry no hash of the pattern text")
    (is (str/includes? prompt "Do not drop a candidate"))))

(deftest load-graph-keeps-votes
  (let [f (java.io.File/createTempFile "graph" ".json")]
    (spit f (json/generate-string
             {"edges" [{"a" "p/a" "b" "p/b" "kind" "why" "evidence" []}]
              "votes" {"p/a" [{"outcome" "applied" "text" "x"
                               "session" "s" "offered_with" ["p/b"]}]}}))
    (let [g (lu/load-graph (.getPath f))]
      (is (= 1 (count (:edges g))))
      (is (= {"p/a" [{"outcome" "applied" "text" "x"
                      "session" "s" "offered_with" ["p/b"]}]}
             (:votes g))
          "votes survive with string keys"))
    (.delete f)))

(deftest rerank-shows-cross-session-votes-and-returns-votes-shown
  (let [store (temp-store)
        off (java.io.File/createTempFile "pattern-mining-off" "")]
    (.delete off)
    (record! store "turn-now" {:created_at "2026-10-24T00:00:02Z"
                               :source_text "please choose a useful pattern for this operator turn"})
    (let [graph {:edges []
                 :votes {"q/a" [(vote {"text" "fit a similar turn"})]
                         "q/b" [(vote {"text" "same session" "session" "sess-1"})]}}
          seen (atom nil)
          ask (fn [{:keys [prompt]}]
                (reset! seen prompt)
                (json/generate-string
                 [{"pattern" "q/a"
                   "quote" "choose a useful pattern for"}]))]
      (binding [pattern-use/*off-switch-path* (.getPath off)]
        (with-redefs [lu/embedding-top (stub-search ["q/a" "q/b"])]
          (let [result (lu/rerank {:ask ask :graph graph} store "turn-now")]
            (is (= ["q/a"] (:votes_shown result)))
            (is (str/includes? @seen "- q/a applied by claude-9 (2026-10-20): fit a similar turn"))
            (is (not (str/includes? @seen "same session"))
                "the same-session vote on q/b is not shown")
            (is (= "驴" (:source result)))))))))

(deftest listener-stores-votes-shown-on-the-record
  ;; rerank returning :votes_shown is not enough: the listener must store it
  ;; on :lu_ranked, as it does :rejections_shown (2027-01-01 review).
  (let [store (temp-store)
        off (java.io.File/createTempFile "pattern-mining-off" "")]
    (.delete off)
    (record! store "turn-votes-stored"
             {:created_at "2026-10-24T00:00:02Z"
              :source_text "please choose a useful pattern for this operator turn"})
    (binding [pattern-use/*off-switch-path* (.getPath off)]
      (with-redefs [lu/embedding-top (stub-search ["q/a" "q/b"])
                    lu/load-graph (constantly
                                   {:edges []
                                    :votes {"q/a" [(vote {"text" "fit a similar turn"})]}})
                    proposals/write! (fn [& _] {:written 0})]
        (lu/handle-event {:store store :off-switch "/does/not/exist"
                          :ask (fn [_] (json/generate-string
                                        [{"pattern" "q/a"
                                          "quote" "choose a useful pattern for"}]))}
                         {:event :recorded :id "turn-votes-stored"})))
    (is (= ["q/a"] (get-in (ts/read-record store "turn-votes-stored")
                           [:lu_ranked :votes_shown])))))

;; ------------------------------------------------------------- R3: redirects

(defn- redirect
  [over]
  (merge {"from" "p/a" "to" "p/w" "raw" "p/w" "turn" "turn-r"
          "session" "sess-2" "agent" "kimi-2" "at" "2027-01-02T00:00:00Z"
          "intents" [] "kind" "use"}
         over))

(deftest redirect-lines-excludes-same-session
  (let [redirects [(redirect {})
                   (redirect {"session" "sess-1" "raw" "same session"})]]
    (is (= ["- p/a: rejected by kimi-2 on 2027-01-02; wanted p/w"]
           (mapv :line (lu/redirect-lines redirects ["p/a"] "sess-1"))))
    (is (= [] (lu/redirect-lines redirects ["p/other"] "sess-1"))
        "redirects on non-pool patterns are not shown")))

(deftest redirect-lines-intents-in-line
  (let [r (redirect {"intents" [{"about" "status vocabulary"}
                                {"about" "status vocabulary"}
                                {"about" "other"}]})]
    (is (= ["- p/a: rejected by kimi-2 on 2027-01-02 for a turn about status vocabulary, other; wanted p/w"]
           (mapv :line (lu/redirect-lines [r] ["p/a"] "sess-1"))))))

(deftest redirect-lines-caps
  (let [many (vec (for [i (range 4)]
                    (redirect {"to" (str "p/w" i)
                               "at" (str "2027-01-0" i "T00:00:00Z")})))
        per (lu/redirect-lines many ["p/a"] "sess-1")]
    (testing "per-candidate cap of 2, newest first"
      (is (= ["p/w3" "p/w2"] (mapv #(get (:redirect %) "to") per))))
    (testing "overall cap of 6 in pool order"
      (let [redirects (vec (mapcat (fn [p]
                                     [(redirect {"from" p "to" (str p "-w1")
                                                 "at" "2027-01-01T00:00:00Z"})
                                      (redirect {"from" p "to" (str p "-w2")
                                                 "at" "2027-01-02T00:00:00Z"})])
                                   ["p/a" "p/b" "p/c" "p/d"]))
            lines (lu/redirect-lines redirects ["p/a" "p/b" "p/c" "p/d"]
                                     "sess-1")]
        (is (= 6 (count lines)))
        (is (= ["p/a" "p/a" "p/b" "p/b" "p/c" "p/c"]
               (mapv :pattern lines)))))))

(deftest redirect-additions-library-only-and-capped
  (let [redirects [(redirect {"from" "p/a" "to" "p/w1"})
                   (redirect {"from" "p/a" "to" "p/w2"})
                   (redirect {"from" "p/b" "to" "p/w3"})
                   (redirect {"from" "p/b" "to" "p/w4"})
                   (redirect {"from" "p/b" "to" "p/not-in-graph"})
                   (redirect {"from" "p/b" "to" "p/a"})
                   (redirect {"from" "p/a" "to" "p/same"
                              "session" "sess-1"})]]
    (is (= ["p/w1" "p/w2" "p/w3"]
           (lu/redirect-additions redirects ["p/a" "p/b"] "sess-1"
                                  #{"p/w1" "p/w2" "p/w3" "p/w4" "p/same"}))
        "graph members only, pool members and same-session excluded, cap 3")))

(deftest prompt-with-no-redirects-is-byte-identical
  (is (= (lu/prompt-for "source words" ["q/a"] nil nil nil)
         (lu/prompt-for "source words" ["q/a"] nil nil)
         (lu/prompt-for "source words" ["q/a"] nil)
         (lu/prompt-for "source words" ["q/a"]))))

(deftest prompt-redirects-block-wording
  (let [redirects [{:pattern "p/a"
                    :line "- p/a: rejected by kimi-2 on 2027-01-02; wanted p/w"}]
        prompt (lu/prompt-for "source words" ["q/a"] nil nil redirects)]
    (is (str/includes? prompt "- p/a: rejected by kimi-2 on 2027-01-02; wanted p/w"))
    (is (str/includes? prompt "Other sessions' redirects"))
    (is (str/includes? prompt "may fit this turn if the turn is alike"))
    (is (str/includes? prompt "Never drop a candidate only because of a redirect"))))

(deftest rerank-shows-redirects-and-adds-wanted-to-pool
  (let [store (temp-store)
        off (java.io.File/createTempFile "pattern-mining-off" "")]
    (.delete off)
    (record! store "turn-now-r3"
             {:created_at "2027-01-03T00:00:02Z"
              :source_text "please choose a useful pattern for this operator turn"})
    (let [graph {:edges []
                 :pattern_ids ["q/a" "q/b" "q/w"]
                 :redirects [(redirect {"from" "q/a" "to" "q/w"
                                        "intents" [{"about" "vocab"}]})
                             (redirect {"from" "q/b" "to" "q/x"
                                        "session" "sess-1"})]}
          seen (atom nil)
          ask (fn [{:keys [prompt]}]
                (reset! seen prompt)
                (json/generate-string
                 [{"pattern" "q/a"
                   "quote" "choose a useful pattern for"}]))]
      (binding [pattern-use/*off-switch-path* (.getPath off)]
        (with-redefs [lu/embedding-top (stub-search ["q/a" "q/b"])]
          (let [result (lu/rerank {:ask ask :graph graph} store "turn-now-r3")]
            (is (= "驴" (:source result)))
            (is (= ["q/w"] (:redirect_added result))
                "the wanted library id joins the pool")
            (is (= ["q/a" "q/b" "q/w"] (:candidate_ids result)))
            (is (= 1 (count (:redirects_shown result)))
                "the same-session redirect on q/b is not shown")
            (is (str/includes? @seen
                               "- q/a: rejected by kimi-2 on 2027-01-02 for a turn about vocab; wanted q/w"))
            (is (str/includes? @seen "--- pattern q/w")
                "the added wanted pattern is a full candidate")))))))

;; ------------------------------------------------------------- O1b: standings

(defn- standing
  [over]
  (merge {"fit" 0 "reject" 0 "text_fault" 0 "redirected_from" 0
          "redirected_to" 0 "by_context" {}}
         over))

(deftest standing-lines-format-and-filter
  (let [standings {"p/a" (standing {"fit" 5 "reject" 2})
                   "p/b" (standing {"fit" 0 "reject" 0 "text_fault" 3})
                   "p/c" (standing {"fit" 1 "reject" 0 "text_fault" 1})
                   "p/d" (standing {"fit" 3 "reject" 1
                                    "by_context" {"propose" {"fit" 2 "reject" 1}
                                                  "explain" {"fit" 1}}})}]
    (is (= ["- p/a: fit 5, rejected 2"
            "- p/c: fit 1, rejected 0, text faults 1"
            "- p/d: fit 3, rejected 1"]
           (mapv :line (lu/standing-lines standings ["p/a" "p/b" "p/c" "p/d"]
                                          nil)))
        "no standings (fit+reject 0) and non-pool patterns are left out")
    (testing "context counts only for this turn's operator intent kinds"
      (is (= ["- p/d: fit 3, rejected 1; in propose turns fit 2, rejected 1"]
             (mapv :line (lu/standing-lines {"p/d" (get standings "p/d")}
                                            ["p/d"] ["propose"])))))
    (testing "a kind with no context entry is skipped, not zero-filled"
      (is (= ["- p/d: fit 3, rejected 1"]
             (mapv :line (lu/standing-lines {"p/d" (get standings "p/d")}
                                            ["p/d"] ["defer"])))))))

(deftest standing-lines-cap
  (let [standings (into {} (map (fn [i] [(str "p/" i) (standing {"fit" 1})])
                                (range 20)))]
    (is (= 12 (count (lu/standing-lines standings
                                        (mapv #(str "p/" %) (range 20))
                                        nil)))
        "max-standing-lines = 12, in pool order")))

(deftest prompt-with-no-standings-is-byte-identical
  (is (= (lu/prompt-for "source words" ["q/a"] nil nil nil nil)
         (lu/prompt-for "source words" ["q/a"] nil nil nil)
         (lu/prompt-for "source words" ["q/a"] nil nil)
         (lu/prompt-for "source words" ["q/a"] nil)
         (lu/prompt-for "source words" ["q/a"]))))

(deftest prompt-standings-block-wording
  (let [standings [{:pattern "p/a" :line "- p/a: fit 5, rejected 2"}]
        prompt (lu/prompt-for "source words" ["q/a"] nil nil nil standings)]
    (is (str/includes? prompt "- p/a: fit 5, rejected 2"))
    (is (str/includes? prompt "17 of 69 fits but 18 of 20 rejections"))
    (is (str/includes? prompt "Never drop a candidate for its counts alone"))))

(deftest operator-intent-kinds-from-operator-acts-only
  (is (= ["propose" "question"]
         (lu/operator-intent-kinds
          {:acts [{:author "operator" :kind "propose"}
                  {:author "claude-4" :kind "note"}
                  {:author "operator" :kind "question"}
                  {:author "operator" :kind "propose"}]})))
  (is (nil? (lu/operator-intent-kinds {:acts [{:author "claude-4" :kind "note"}]})))
  (is (nil? (lu/operator-intent-kinds {}))))

(deftest rerank-shows-standings-and-stores-them
  (let [store (temp-store)
        off (java.io.File/createTempFile "pattern-mining-off" "")]
    (.delete off)
    (record! store "turn-now-o1b"
             {:created_at "2027-01-04T00:00:02Z"
              :source_text "please choose a useful pattern for this operator turn"})
    (let [graph {:edges []
                 :standings {"q/a" (standing {"fit" 5 "reject" 2
                                              "by_context" {"propose" {"fit" 3}}})
                             "q/b" (standing {"fit" 0 "reject" 0})}}
          seen (atom nil)
          ask (fn [{:keys [prompt]}]
                (reset! seen prompt)
                (json/generate-string
                 [{"pattern" "q/a"
                   "quote" "choose a useful pattern for"}]))]
      (binding [pattern-use/*off-switch-path* (.getPath off)]
        (with-redefs [lu/embedding-top (stub-search ["q/a" "q/b"])]
          (let [result (lu/rerank {:ask ask :graph graph} store "turn-now-o1b")]
            (is (= "驴" (:source result)))
            (is (= ["q/a"] (:standings_shown result))
                "q/b has no standing (fit+reject 0) and is not shown")
            (is (str/includes? @seen "- q/a: fit 5, rejected 2"))
            (is (not (str/includes? @seen "in propose turns"))
                "the record carries no acts at ranking time: overall only")))))))
