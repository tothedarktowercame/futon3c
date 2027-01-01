(ns futon3c.circus.hou-store-test
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [futon3c.arxana.batch-read :as batch]
            [futon3c.arxana.digest :as digest]
            [futon3c.arxana.giraffe-needs :as giraffe-needs]
            [futon3c.arxana.item-inventory :as items]
            [futon3c.arxana.read-cache :as cache]
            [clojure.test :refer [deftest is]]
            [clojure.string :as str]
            [futon3c.arxana.records :as records]
            [futon3c.arxana.store :as store]
            [futon3c.arxana.store-http :as http]
            [futon3c.arxana.turn-mention-writer :as mentions]
            [futon3c.circus.hou :as hou]
            [futon3c.circus.hou-store :as sut]
            [futon3c.circus.hou-test :as toy]
            [futon3c.xiang.turn-store :as turns]))

(def turn {:id "toy" :evidence_id "toy-evidence" :created_at "2026-01-01" :analysis_status "analyzed"
           :source_text "M-a M-b" :reply_text ""})
(def cfg {:read-evidence (fn [_] {:evidence/body {:text "M-a M-b"}}) :graph-store :stub :turn-store {:dir "/invented"} :item-ids ["M-a" "M-b" "M-c" "M-d"]})

(deftest snapshots-share-one-verification-per-census
  (let [census (atom [{:id "M-a"} {:id "M-b"}])
        records (mapv items/item-record ["M-a" "M-b" "M-c"])
        planned (:mentions (mentions/plan-field cfg turn :source_text))
        by-id (into {} (map (juxt :id identity)) (concat records planned))
        reads (atom [])
        c (assoc (dissoc cfg :item-ids) :graph-store (Object.)
                 :read-needs (constantly {:readings [] :basis-records [] :sources []}))]
    (binding [cache/*enabled* true]
      (with-redefs [items/current-items (fn [_] @census)
                    store/get-entity (fn [_ id]
                                       (if-let [item (get by-id id)]
                                         (do (when (= [:workplan/item 1] (:type-revision item))
                                               (swap! reads conj id))
                                             {:ok item})
                                         {:error {:error/category :missing}}))]
        (let [a (sut/snapshot c turn)
              b (sut/snapshot c turn)]
          (is (= a b))
          (is (= ["M-a" "M-b"] (:items a)))
          (is (= (mapv :id (take 2 records)) @reads)))
        (swap! census conj {:id "M-c"})
        (is (= ["M-a" "M-b" "M-c"] (:items (sut/snapshot c turn))))
        (is (= (mapv :id (concat (take 2 records) records)) @reads))
        (swap! census pop)
        (is (= ["M-a" "M-b"] (:items (sut/snapshot c turn))))))))

(deftest snapshot-defaults-to-gcc-needs-without-opening-run-input
  (let [called (atom 0)
        need-data {:readings [] :basis-records [] :sources []}]
    (with-redefs [giraffe-needs/read-needs-gcc (fn [_] (swap! called inc) need-data)
                  sut/read-needs (fn [_] (throw (AssertionError. "legacy input.edn reader called")))
                  mentions/inventory (fn [& _] [])
                  mentions/plan-field (fn [& _] {:mentions [] :batches []})]
      (is (= "toy" (:turn-id (sut/snapshot (dissoc cfg :read-needs) turn))))
      (is (= 1 @called)))))

(deftest atomic-focus-batch-and-typed-refusal
  (let [calls (atom [])]
    (with-redefs [sut/snapshot (fn [_ _] (toy/fixture))
                  http/append-batch! (fn [_ message rows] (swap! calls conj [message rows]) {:ok {}})]
      (let [out (sut/write-focus! cfg turn) rows (second (first @calls))]
        (is (:written out))
        (is (= 1 (count @calls)))
        (is (= [:hou/focus 1] (get-in rows [0 :record :type-revision])))
        (is (every? #(= [:hou/focus-relation 1] (get-in % [:record :type-revision])) (butlast (rest rows))))
        (is (= :evidence/append (:operation (last rows))))
        (is (= :parser (get-in (last rows) [:record :basis])))))
    (reset! calls [])
    (with-redefs [sut/snapshot (fn [_ _] (throw (AssertionError. "readiness must precede I/O")))
                  mentions/inventory (fn [_ _] ["M-a"])
                  http/append-batch! (fn [_ _ rows] (swap! calls conj rows) {:ok {}})]
      (is (= {:failed :turnNotSettled} (sut/write-focus! cfg (assoc turn :analysis_status "requested"))))
      (is (= [:attempt/append] (mapv :operation (first @calls)))))))

(deftest reader-shape-and-link-disagreement
  (let [in (toy/fixture) out (hou/hou-run in) h (:written out) links (:links out)
        rows (into {(:id h) h} (map (juxt :id identity)) links)
        state (atom rows)]
    (with-redefs [sut/newest-headers (fn [_] [h])
                  sut/snapshot (fn [_ _] in)
                  turns/read-record (fn [_ _] turn)
                  store/get-entity (fn [_ id] {:ok (get @state id)})
                  store/bounded-query! (fn [_ q]
                                         {:ok {:status :ok :truncated? false
                                               :total (count (filter #(= [:hou/focus-relation 1] (:type-revision %)) (vals @state)))
                                               :edge-ids (mapv :id (filter #(= (:endpoint-id q)
                                                                                (get-in % [:endpoints (if (= :item (:endpoint-role q)) 1 0) :target :clusion/id]))
                                                                          (filter #(= [:hou/focus-relation 1] (:type-revision %)) (vals @state))))}})]
      (is (= {:relations {"M-a" :focus} :evidence-pin (get-in h [:asserted-content :hou/evidence-pin])}
             (sut/newest-focus-input cfg ["M-a"])))
      (let [old (last links)
            bad (records/make-clusion (assoc-in (dissoc old :id) [:asserted-content :relation] :focus))]
        (swap! state #(-> % (dissoc (:id old)) (assoc (:id bad) bad))))
      (is (nil? (sut/newest-focus-input cfg ["M-a"]))))))

(defn temp-world []
  (let [root (.toFile (java.nio.file.Files/createTempDirectory "hou-fixture-" (make-array java.nio.file.attribute.FileAttribute 0)))
        run (io/file root "toy-run") generation (io/file root "generation")
        doc (io/file root "toy.txt") batch (io/file generation "batch-1.jsonl")
        _ (.mkdirs run) _ (.mkdirs generation) _ (spit doc "toy evidence")
        sha #(digest/sha256-hex (.getBytes % "UTF-8"))
        pin {:path (str doc) :sha256 (sha "toy evidence")}
        raw {:id "M-b" :source pin :edges [{:kind "depends-on" :to "M-c" :evidence pin}]}
        line (json/generate-string raw)
        _ (spit batch (str line "\n"))
        input {:edges [{:from :M-b :to :M-c :class :closure :reading-member "M-b"}
                       {:from :M-b :to :M-d :class :alternative :reading-member "M-b"}]
               :graph-coverage {:members [{:id "M-b" :status :read
                                          :record-pin {:batch (str batch) :line 1 :sha256 (sha line)}}]}}
        _ (spit (io/file run "input.edn") (pr-str input))
        _ (spit (io/file run "manifest.edn")
                (pr-str {:files [{:file "input.edn" :sha256 (sha (pr-str input))}]
                         :readings-generation {:path (str generation)}}))
        party (io/file root "party.json")
        _ (spit party (json/generate-string {:sources {:giraffe_run "toy-run"}}))]
    {:root root :doc doc :batch batch :run run
     :cfg (merge cfg {:runs-dir (str root) :party-path (str party)})}))

(defn delete-world! [world]
  (doseq [f (reverse (file-seq (:root world)))] (io/delete-file f)))

(defn- counted-store [records calls]
  (let [by-id (into {} (map (juxt :id identity)) records)
        claims (filter #(= [:needs 1] (:type-revision %)) records)
        history (group-by :subject-clusion-id records)
        edges (group-by #(get-in % [:endpoints 0 :target :ref/id]) claims)
        page (fn [id ids-key group]
               (let [ids (mapv :id (get group id))]
                 {:id id :status :ok :total (count ids) :truncated? (> (count ids) 200)
                  ids-key (vec (take 200 ids))}))]
    (reify store/ArxanaGraphStore
      (get-entity [_ id]
        (swap! calls conj :get-entity)
        {:ok (get by-id id)})
      (bounded-query! [_ query]
        (let [kind (:query/type query)]
          (swap! calls conj kind)
          {:ok (case kind
                 :role-reverse (assoc (page (:endpoint-id query) :edge-ids edges) :watermark 1)
                 :attestations (let [id (:subject-id query)
                                     ids (mapv :id (get history id))
                                     remaining (if (:after query) (drop 200 ids) ids)]
                                 (assoc (page id :attestation-ids history)
                                        :attestation-ids (vec (take 200 remaining))
                                        :watermark 1
                                        :next-after (when (> (count remaining) 200) ["stamp" "cursor"])))
                 :role-reverse-many {:status :ok :watermark 1
                                     :results (mapv #(page % :edge-ids edges) (:endpoint-ids query))}
                 :attestations-by-subjects
                 {:status :ok :watermark 1
                  :results (mapv #(page % :attestation-ids history) (:subject-ids query))}
                 :records-by-ids
                 {:status :ok :truncated? false
                  :results (mapv (fn [id] (if-let [record (get by-id id)]
                                            {:status :ok :record-id id :record record}
                                            {:status :missing :record-id id}))
                                 (:record-ids query))})})))))

(deftest snapshot-bounds-all-reads-and-rechecks-changed-inputs
  (let [world (temp-world)
        c (:cfg world)
        ids (:item-ids c)
        readings (:readings (giraffe-needs/full-plan (dissoc c :graph-store)))
        mentions (mapcat :mentions (map #(mentions/plan-field c turn %) [:source_text :reply_text]))
        records (concat (map items/item-record ids) mentions (map :record (mapcat :rows readings)))
        calls (atom [])
        s (counted-store records calls)
        config (assoc (dissoc c :item-ids) :graph-store s :cache-needs? true
                      :read-evidence (fn [_] (swap! calls conj :evidence)
                                       {:evidence/body {:text (:source_text turn)}}))]
    (try
      (binding [cache/*enabled* true]
        (with-redefs [items/current-items (constantly (mapv #(hash-map :id %) ids))]
          (let [first-snap (sut/snapshot config turn)]
            (is (= {:evidence 1 :records-by-ids 4 :role-reverse-many 1
                    :attestations-by-subjects 1} (frequencies @calls)))
            (reset! calls [])
            (is (= first-snap (sut/snapshot config turn)))
            (is (= [:evidence :records-by-ids] @calls))
            (is (= first-snap (sut/snapshot (assoc config :cache-needs? false) turn)))
            (with-redefs [batch/batch-store? (constantly false)]
              (is (= first-snap (sut/snapshot (assoc config :cache-needs? false) turn))))
            (reset! calls [])
            (spit (:doc world) "replacement")
            (let [changed (sut/snapshot config turn)]
              (is (some :stale-source (:sources changed)))
              (is (= 1 (get (frequencies @calls) :attestations-by-subjects)))
              (is (= changed (sut/snapshot (assoc config :cache-needs? false) turn))))
            (spit (:batch world) "{}\n")
            (is (thrown? clojure.lang.ExceptionInfo (sut/snapshot config turn))))))
      (finally (delete-world! world)))))

(deftest snapshot-pages-only-the-long-history-and-retries-a-refused-batch
  (let [world (temp-world)
        c (:cfg world)
        rows (map :record (mapcat :rows (:readings (giraffe-needs/full-plan (dissoc c :graph-store)))))
        att (first (filter :subject-clusion-id rows))
        old (map #(-> att (assoc :id (str "old-" %))
                      (assoc-in [:content :record-pin :sha256] "old-pin")) (range 200))
        calls (atom [])
        s (counted-store (concat old rows) calls)
        refused? (atom true)
        port (reify store/ArxanaGraphStore
               (bounded-query! [_ query]
                 (if (and @refused? (= :attestations-by-subjects (:query/type query)))
                   (do (swap! calls conj :refused) {:error {:error/category :failed}})
                   (store/bounded-query! s query))))
        config (assoc c :graph-store port :cache-needs? true
                      :read-evidence (constantly {:evidence/body {:text "no items"}}))
        empty-turn (assoc turn :source_text "no items")]
    (try
      (is (thrown? clojure.lang.ExceptionInfo (sut/snapshot config empty-turn)))
      (reset! refused? false)
      (reset! calls [])
      (let [snap (sut/snapshot config empty-turn)]
        (is (= [["M-b" "M-c"]] (mapcat :needs (:readings snap))))
        (is (= {:role-reverse-many 1 :records-by-ids 2 :attestations-by-subjects 1
                :attestations 2} (frequencies @calls)))
        (reset! calls [])
        (is (= snap (sut/snapshot config empty-turn)))
        (is (empty? @calls))
        (is (thrown? clojure.lang.ExceptionInfo
                     (sut/snapshot (assoc config :read-evidence (:read-evidence c)) turn))))
      (finally (delete-world! world)))))

(deftest actual-snapshot-port-checks-pins-and-normalized-needs
  (let [w (temp-world)]
    (try
      (let [c (assoc (:cfg w) :read-needs sut/read-needs) n (sut/read-needs c)
            plans (map #(mentions/plan-field c turn %) [:source_text :reply_text])
            records (into {} (map (fn [r] [(:id r) r])) (map :record (mapcat :records (mapcat :batches plans))))]
        (is (= [["M-b" "M-c"]] (mapcat :needs (:readings n))))
        (with-redefs [store/get-entity (fn [_ id] {:ok (get records id)})]
          (let [snap (sut/snapshot c turn) out (hou/hou-run snap)]
            (is (:written out))
            (is (= 4 (get-in out [:written :asserted-content :hou/hop-bound])))
            (is (some #(= "turn-record/toy" (first %))
                      (get-in out [:written :asserted-content :hou/evidence-pin]))))))
      (spit (:doc w) "changed evidence")
      (let [n (sut/read-needs (:cfg w))
            stale (first (filter :stale-source (:sources n)))]
        (is (= (str (:doc w)) (:stale-source stale)))
        (is (string? (:read-sha stale)))
        (is (not= (:read-sha stale) (:current-sha stale)))
        (with-redefs [store/get-entity (fn [_ id]
                                         {:ok (some #(when (= id (:id %)) %)
                                                    (map :record (mapcat :records
                                                                       (mapcat :batches
                                                                               (map #(mentions/plan-field (:cfg w) turn %)
                                                                                    [:source_text :reply_text])))))})]
          (let [header (:written (hou/hou-run
                                  (sut/snapshot (assoc (:cfg w) :read-needs sut/read-needs)
                                                turn)))]
            (is header)
            (is (some #(= (str (:doc w)) (:stale-source %))
                      (get-in header [:asserted-content :hou/sources]))))))
      (spit (:doc w) "toy evidence")
      (spit (:batch w) "{}\n")
      (is (= :evidenceChanged (try (sut/read-needs (:cfg w)) (catch Exception e (:reason (ex-data e))))))
      (finally (delete-world! w)))))

(deftest readings-outside-the-current-item-inventory-do-not-poison-focus
  (let [w (temp-world)]
    (try
      (let [sha #(digest/sha256-hex (.getBytes % "UTF-8"))
            input-file (io/file (:run w) "input.edn")
            manifest-file (io/file (:run w) "manifest.edn")
            input (read-string (slurp input-file))
            old-raw {:id "E-old-requisition" :source {:path (str (:doc w)) :sha256 (sha "toy evidence")}
                     :edges [{:kind "depends-on" :to "E-old-input"
                              :evidence {:path (str (:doc w)) :sha256 (sha "toy evidence")}}]}
            old-line (json/generate-string old-raw)
            old-pin {:batch (str (:batch w)) :line 2 :sha256 (sha old-line)}
            input (-> input
                      (update :edges conj {:from :E-old-requisition :to :E-old-input
                                           :class :closure :reading-member "E-old-requisition"})
                      (update-in [:graph-coverage :members] conj
                                 {:id "E-old-requisition" :status :read :record-pin old-pin}))
            first-line (first (str/split-lines (slurp (:batch w))))]
        (spit (:batch w) (str first-line "\n" old-line "\n"))
        (spit input-file (pr-str input))
        (spit manifest-file
              (pr-str {:files [{:file "input.edn" :sha256 (sha (pr-str input))}]
                       :readings-generation {:path (str (io/file (:root w) "generation"))}}))
        (let [out (sut/read-needs (:cfg w))]
          (is (= ["giraffe-reading/M-b"] (mapv #(get-in % [:record :id]) (:readings out))))
          (is (not-any? #(= "giraffe-reading/E-old-requisition" (first %))
                        (get-in (hou/hou-run
                                 (assoc (toy/fixture) :readings (:readings out)))
                                [:written :asserted-content :hou/evidence-pin])))))
      (finally (delete-world! w)))))

(deftest newest-empty-focus-does-not-resurrect-old-relations
  (let [in (assoc (toy/fixture "none named" "" []) :at "2026-01-02")
        h (:written (hou/hou-run in))
        old (:written (hou/hou-run (toy/fixture)))]
    (with-redefs [sut/newest-headers (fn [_] [h old])
                  sut/snapshot (fn [_ _] in) turns/read-record (fn [_ _] turn)
                  store/bounded-query! (fn [_ _] {:ok {:status :ok :truncated? false :total 0 :edge-ids []}})]
      (is (= {} (:relations (sut/newest-focus-input cfg ["M-a"])))))))

(deftest header-discovery-uses-evidence-not-target-links
  (let [h (:written (hou/hou-run (toy/fixture))) calls (atom [])]
    (with-redefs [turns/list-records (fn [& _] [{:id "toy" :record turn}])
                  store/bounded-query! (fn [_ q] (swap! calls conj q)
                                         {:ok {:status :ok :truncated? false :edge-ids [(:id h)]}})
                  store/get-entity (fn [_ _] {:ok h})]
      (is (= [h] (sut/newest-headers cfg)))
      (is (= [:hou/focus 1] (:edge-type (first @calls))))
      (is (= :evidence (:endpoint-role (first @calls)))))))

(deftest per-turn-header-reader-refuses-incomplete-links-without-reading-text
  (let [h (:written (hou/hou-run (toy/fixture)))]
    (with-redefs [mentions/evidence-text (fn [& _] (throw (AssertionError. "text read")))
                  store/bounded-query! (fn [_ q]
                                         {:ok (if (= [:hou/focus 1] (:edge-type q))
                                                {:status :ok :truncated? false :edge-ids [(:id h)]}
                                                {:status :ok :truncated? false :total 0 :edge-ids []})})
                  store/get-entity (fn [_ id] {:ok (when (= id (:id h)) h)})]
      (is (= {:pending :incomplete-header-links}
             (sut/headers-for-turn cfg turn))))))

(deftest full-link-set-is-checked-beyond-the-index-page-limit
  (let [base (:written (hou/hou-run (toy/fixture)))
        h (records/make-clusion
           (assoc-in (dissoc base :id) [:asserted-content :hou/relations]
                     (mapv #(vector (str "M-toy-" %) :associated) (range 201))))
        links (hou/relation-links h) rows (into {} (map (juxt :id identity)) links)
        total (atom 201)]
    (with-redefs [store/bounded-query! (fn [& _] {:ok {:status :ok :truncated? true :total @total
                                                       :edge-ids (mapv :id (take 200 links))}})
                  store/get-entity (fn [_ id] {:ok (get rows id)})]
      (is (= links (#'sut/complete-header-links cfg h)))
      (reset! total 202)
      (is (thrown? clojure.lang.ExceptionInfo (#'sut/complete-header-links cfg h))))))

(deftest no-mention-evidence-is-valid-without-stored-reference
  (let [c (assoc cfg :read-evidence (fn [_] {:evidence/body {:text "Nothing named."}})
                 :read-needs (fn [_] {:readings [] :basis-records [] :sources []}))
        calls (atom [])]
    (with-redefs [store/get-entity (fn [& _] (throw (AssertionError. "no reference store read needed")))
                  http/append-batch! (fn [_ _ rows] (swap! calls conj rows) {:ok {}})]
      (let [snap (sut/snapshot c turn)
            out (sut/write-focus! c turn)]
        (is (:written out))
        (is (= [] (get-in out [:written :asserted-content :hou/relations])))
        (is (= 1 (count @calls)))
        (is (= [:clusion/assert :evidence/append] (mapv :operation (first @calls))))
        (is (= {:failed :invalidEvidence}
               (hou/hou-run (assoc-in snap [:text-by-ref (:source-ref snap)] "Changed."))))))))

(deftest refusal-with-no-named-item-has-an-evidence-subject-receipt
  (let [calls (atom [])
        ref (records/make-external-reference
             {:ref/kind :evidence-text :store/id "toy" :store/endpoint "toy"
              :record/id "toy/body/text" :schema/authority :toy
              :valid-time "now" :revision/digest "sha"})]
    (with-redefs [mentions/inventory (constantly [])
                  mentions/field-evidence (fn [& _] {:reference ref :text "nothing named"})
                  http/append-batch! (fn [_ _ rows] (swap! calls conj rows) {:ok {}})]
      (is (= {:failed :turnNotSettled}
             (sut/write-focus! cfg (assoc turn :source_text "nothing named" :analysis_status "requested"))))
      (is (= [:external-reference/assert :attempt/append]
             (mapv :operation (first @calls))))
      (is (= (:id ref) (get-in @calls [0 1 :record :subject/id]))))))

(deftest backfill-dry-run-never-calls-a-write-port
  (with-redefs [turns/list-records (fn [& _] [{:id "toy" :record (assoc turn :origin "operator"
                                                                        :created_at (str (.minusSeconds (java.time.Instant/now) 1)))}])
                sut/headers-for-turn (constantly {:pending :header-absent})
                sut/snapshot (fn [& _] (toy/fixture))
                http/append-batch! (fn [& _] (throw (AssertionError. "write port called")))]
    (is (= {:would-write 1}
           (:outcomes (sut/backfill! (assoc cfg :read-needs (constantly {:readings [] :basis-records []}))
                                     {:write? false :pause-ms 0}))))))

(deftest quoted-mentions-are-pinned-not-focus
  (let [text ">>> M-a\n>>>\nM-b"
        c (assoc cfg :read-evidence (fn [_] {:evidence/body {:text text}})
                 :read-needs (fn [_] {:readings [{:record {:id "toy-needs"} :needs [["M-b" "M-a"]]}]
                                      :basis-records [] :sources []}))
        plan (mentions/plan-field c turn :source_text)
        stored (into {} (map (juxt :id identity)) (:mentions plan))]
    (with-redefs [store/get-entity (fn [_ id] {:ok (get stored id)})]
      (let [out (hou/hou-run (sut/snapshot c turn))]
        (is (= [["M-b" :focus]] (get-in out [:written :asserted-content :hou/relations])))
        (is (every? (set (map first (get-in out [:written :asserted-content :hou/evidence-pin]))) (keys stored)))
        (is (= {:failed :invalidEvidence}
               (hou/hou-run (update (sut/snapshot c turn) :stored dissoc (first (keys stored))))))))))
