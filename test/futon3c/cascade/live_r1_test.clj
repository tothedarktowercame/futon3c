(ns futon3c.cascade.live-r1-test
  "Acceptance tests for Cascade Live E2 (M-cascade-live-causal): R1's
  three-axis belief served from the record log. Temp dirs only; nothing in
  ~/storage is written. The witness readback transcribes
  R1ThreeAxesWitness.witness_pending_marginal / witness_reach_unmoved
  (mathlib4 worktree c14-cascade-outcome, branch c14/cascade-outcome-type)."
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [futon3c.arxana.cascade-loader :as cascade-loader]
            [futon3c.cascade.live-r1 :as live-r1]
            [futon3c.cascade.store-links :as store-links]
            [futon3c.transport.http :as http])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(defn- temp-dir []
  (str (Files/createTempDirectory "live-r1-test" (into-array FileAttribute []))))

(defn- demo-bundle-files [root]
  (->> (file-seq (io/file root))
       (filter #(.isFile ^java.io.File %))
       vec))

(defn- files-without-demo-marker [root]
  (->> (demo-bundle-files root)
       (remove #(re-find #"(?i)\bdemo\b" (slurp %)))
       (mapv #(.getPath ^java.io.File %))))

(defn- copy-tree! [source target]
  (let [source-path (.toPath (io/file source))]
    (doseq [f (demo-bundle-files source)]
      (let [relative (.toString (.relativize source-path (.toPath f)))
            destination (io/file target relative)]
        (io/make-parents destination)
        (io/copy f destination)))))

(defn- demo-store-ask [input]
  (let [planned (:records (cascade-loader/plan input))
        clusions (mapv :record (filter #(= :clusion (:kind %)) planned))
        attestations (mapv :record (filter #(= :attestation (:kind %)) planned))
        item-record (ns-resolve 'futon3c.arxana.cascade-loader 'item-record)
        item-records (mapv #(item-record (:item %)) (:builds input))
        records (into {} (map (juxt :id identity)) (concat clusions item-records attestations))
        of-type (fn [t] (filterv #(= [t 1] (:type-revision %)) clusions))]
    (fn [q]
      (case (:query/type q)
        :type-census {:status :ok
                      :types (mapv (fn [t] {:type-revision [t 1]
                                            :count (count (of-type t))})
                                   store-links/link-types)}
        :records-by-type {:status :ok :records (of-type (first (:type-revision q)))
                          :truncated? false}
        :role-reverse (let [ids (->> (of-type (first (:edge-type q)))
                                     (filter (fn [r]
                                               (some #(and (= (:endpoint-role q) (:role %))
                                                           (= (:endpoint-id q)
                                                              (get-in % [:target :clusion/id])))
                                                     (:endpoints r))))
                                     (mapv :id))]
                        {:status :ok :total (count ids) :truncated? false :edge-ids ids})
        :records-by-ids {:status :ok
                         :results (mapv (fn [id]
                                          (if-let [record (records id)]
                                            {:status :ok :record-id id :record record}
                                            {:status :missing :record-id id}))
                                        (:record-ids q))}
        :attestations {:status :ok
                       :attestation-ids
                       (->> attestations
                            (filter #(= (:subject-id q) (:subject-clusion-id %)))
                            (mapv :id))}))))

(defn- spit-jsonl [dir name records]
  (spit (io/file dir name)
        (apply str (map #(str (json/generate-string %) "\n") records))))

(defn- write-fixture!
  "A minimal Cascade Live fixture in a temp dir: two benefits, an A table,
  and one records file. Returns the opts map for live-r1."
  []
  (let [root (temp-dir)
        records-dir (io/file root "records")]
    (.mkdirs records-dir)
    (spit (io/file root "seed.edn")
          (pr-str {:cards [{:id "B17" :sources [] :state "PENDING"}
                           {:id "B42" :sources [] :state "PROMISED"}]}))
    (spit (io/file root "A.edn")
          (pr-str {"reader says pending" {:axis :avail :value :pending :r 3/4
                                          :calibration :placeholder
                                          :note "test row"}
                   "habit observed" {:axis :habit :value true :r 2/3
                                     :calibration :joe
                                     :note "test row"}}))
    {:seed-path (str (io/file root "seed.edn"))
     :records-dir (str records-dir)
     :a-path (str (io/file root "A.edn"))
     :root root
     ;; the 2026-11-29 seed/link-file reading; the store path has its own tests
     :links :files}))

(defn- record
  [id type benefit-id & {:keys [modality reliability polarity absence retracts]}]
  (cond-> {:id id :recorded-at "2026-11-25T00:00:00Z" :source "test"
           :type type :modality (or modality "verified")
           :roles {:about [(str "benefit:" benefit-id)]}}
    reliability (assoc :reliability reliability)
    polarity (assoc :polarity polarity)
    absence (assoc :absence absence)
    retracts (assoc :retracts retracts)))

(use-fixtures :each (fn [f] (live-r1/reset-cache!) (f)))

(deftest cascade-live-root-precedence
  (testing "FUTON_CASCADE_LIVE_ROOT is the specific override"
    (is (= "/specific"
           (live-r1/cascade-live-root
            {"FUTON_CASCADE_LIVE_ROOT" "/specific"
             "FUTON_STORAGE_ROOT" "/storage"}))))
  (testing "FUTON_STORAGE_ROOT supplies its cascade-live child"
    (is (= "/storage/cascade-live"
           (live-r1/cascade-live-root {"FUTON_STORAGE_ROOT" "/storage"}))))
  (testing "a blank variable is unset, not a relative root"
    (is (= "/storage/cascade-live"
           (live-r1/cascade-live-root {"FUTON_CASCADE_LIVE_ROOT" "  "
                                       "FUTON_STORAGE_ROOT" "/storage"}))))
  (testing "user.home supplies the unchanged Zone-compatible default"
    (is (= (str (System/getProperty "user.home") "/storage/cascade-live")
           (live-r1/cascade-live-root {})))))

(deftest configured-root-paths-and-explicit-opts
  (let [paths (live-r1/cascade-live-paths
               {:env {"FUTON_CASCADE_LIVE_ROOT" "/configured"}
                :seed-path "/explicit/seed.edn"})]
    (is (= "/explicit/seed.edn" (:seed-path paths)))
    (is (= "/configured/records" (:records-dir paths)))
    (is (= "/configured/A.edn" (:a-path paths)))
    (is (= "/configured/link-decisions.json" (:decisions-path paths)))
    (is (= "/configured/link-reasons.json" (:reasons-path paths)))))

(deftest missing-seed-is-a-typed-refusal
  (let [root (temp-dir)
        records (io/file root "records")]
    (.mkdirs records)
    (spit (io/file root "A.edn") "{}")
    (let [result (live-r1/item-r1
                  "M-missing-seed"
                  {:env {"FUTON_CASCADE_LIVE_ROOT" root} :links :files})]
      (is (= {:status :refused :item "M-missing-seed" :reason :no-seed
              :path (str (io/file root "benefits-v1" "seed.edn"))}
             result)))
    (testing "store links (the click path's default) refuse the same way"
      (is (= :no-seed
             (:reason (live-r1/item-r1
                       "M-missing-seed"
                       {:env {"FUTON_CASCADE_LIVE_ROOT" root} :links :store
                        :graph {:status :ok :read-id "fixture" :targets ["B01"]}})))))))

(deftest repository-demo-bundle-is-readable-and-marked
  (let [root (.getPath (io/file "resources" "cascade-demo"))
        result (live-r1/answers
                {:env {"FUTON_CASCADE_LIVE_ROOT" root} :links :files})]
    (is (= :ok (:status result)))
    (is (= #{"D01" "D02" "D03" "D04"}
           (set (keys (:benefits result)))))
    (is (every? (comp seq :used val) (:benefits result))
        "every demo benefit has a real reading rather than the uniform prior")
    (is (empty? (files-without-demo-marker root))
        "every bundle file identifies itself as demo content")
    (let [copy (temp-dir)]
      (copy-tree! root copy)
      (spit (io/file copy "README.md") "marker removed\n")
      (is (= [(.getPath (io/file copy "README.md"))]
             (files-without-demo-marker copy))
          "the marker walk catches a newly unmarked file"))))

(deftest repository-demo-bundle-is-coherent-in-store-mode
  (let [root (.getPath (io/file "resources" "cascade-demo"))
        input (edn/read-string (slurp (io/file root "capability-load" "demo.edn")))
        graph (store-links/read-graph (demo-store-ask input))
        opts {:env {"FUTON_CASCADE_LIVE_ROOT" root} :links :store :graph graph}
        mission-ids ["M-typed-memories" "M-federated-agency-hardening"
                     "M-invariant-queue-extend" "M-codex-sorry-loop"]
        results (mapv #(live-r1/item-r1 % opts) mission-ids)]
    (is (= :ok (:status graph)))
    (is (every? #(= :linked (:status %)) results)
        (pr-str results))
    (is (some #(contains? (:calibration %) :placeholder) results)
        "a store-linked benefit consumed a placeholder-calibrated demo record")
    (is (some (fn [result]
                (some #(not= 3/5 (:below %)) (:by-benefit result)))
              results)
        "a demo record moves at least one store-linked benefit off the uniform prior")))

(deftest witness-pending-marginal
  (testing "R1ThreeAxesWitness.witness_pending_marginal via the log: one
  record of a type with A row {:axis :avail :value :pending :r 3/4} ->
  avail :pending = 3/7 exactly, and every reach marginal = 1/3
  (witness_reach_unmoved)"
    (let [opts (write-fixture!)]
      (spit-jsonl (:records-dir opts) "test.jsonl"
                  [(record "r1" "reader says pending" "B17")])
      (let [result (live-r1/answers opts)
            answer (get-in result [:benefits "B17"])]
        (is (= :ok (:status result)))
        (is (= 3/7 (get-in answer [:marginals :avail :pending])))
        (doseq [r [:none :witness :realised]]
          (is (= 1/3 (get-in answer [:marginals :reach r]))))
        (is (= ["r1"] (:used answer)))
        (is (= [] (:unread answer)))
        (is (= #{:placeholder} (:calibration answer)))
        (is (string? (:log-hash answer)))))))

(deftest other-benefit-unmoved
  (testing "a record about another benefit does not move this one"
    (let [opts (write-fixture!)]
      (spit-jsonl (:records-dir opts) "test.jsonl"
                  [(record "r1" "reader says pending" "B42")])
      (let [answer (get-in (live-r1/answers opts) [:benefits "B17"])]
        (is (= 1/5 (get-in answer [:marginals :avail :pending])))
        (is (= 1/5 (get-in answer [:marginals :habit true])))
        (is (= [] (:used answer)))))))

(deftest unknown-type-unread
  (testing "a record whose type has no A row is :unread :no-A-row and the
  belief stays uniform"
    (let [opts (write-fixture!)]
      (spit-jsonl (:records-dir opts) "test.jsonl"
                  [(record "r1" "agent opens artifact" "B17")])
      (let [answer (get-in (live-r1/answers opts) [:benefits "B17"])]
        (is (= [{:id "r1" :reason :no-A-row}] (:unread answer)))
        (is (= [] (:used answer)))
        (is (= 1/5 (get-in answer [:marginals :avail :pending])))))))

(deftest deduced-ignored
  (testing "deduced.jsonl content is ignored: R1's own output is never read back.
  Mutant: drop the deduced.jsonl exclusion from record-files — this record
  would be read and fail the :no-A-row/uniform assertions."
    (let [opts (write-fixture!)]
      (spit-jsonl (:records-dir opts) "deduced.jsonl"
                  [(record "d1" "reader says pending" "B17")])
      (let [answer (get-in (live-r1/answers opts) [:benefits "B17"])]
        (is (= [] (:used answer)))
        (is (= [] (:unread answer)))
        (is (= 1/5 (get-in answer [:marginals :avail :pending])))))))

(deftest retraction-removes-effect
  (testing "a retraction removes the record's effect"
    (let [opts (write-fixture!)]
      (spit-jsonl (:records-dir opts) "test.jsonl"
                  [(record "r1" "reader says pending" "B17")
                   (record "r2" "retracts things" "B17" :retracts "r1")])
      (let [answer (get-in (live-r1/answers opts) [:benefits "B17"])]
        (is (= [] (:used answer)))
        (is (= 1/5 (get-in answer [:marginals :avail :pending])))))))

(deftest argued-without-reliability-unread
  (testing "modality \"argued\" without a reliability field is unread with
  reason :argued-without-reliability (the channel needs an explicit r)"
    (let [opts (write-fixture!)]
      (spit-jsonl (:records-dir opts) "test.jsonl"
                  [(record "r1" "reader says pending" "B17" :modality "argued")])
      (let [answer (get-in (live-r1/answers opts) [:benefits "B17"])]
        (is (= [{:id "r1" :reason :argued-without-reliability}] (:unread answer)))
        (is (= 1/5 (get-in answer [:marginals :avail :pending])))))))

(deftest record-reliability-overrides-row
  (testing "a record's own reliability overrides the A row's r: r = 1/2 moves
  nothing"
    (let [opts (write-fixture!)]
      (spit-jsonl (:records-dir opts) "test.jsonl"
                  [(record "r1" "reader says pending" "B17" :reliability 0.5)])
      (let [answer (get-in (live-r1/answers opts) [:benefits "B17"])]
        (is (= ["r1"] (:used answer)))
        (is (= 1/5 (get-in answer [:marginals :avail :pending])))))))

(deftest no-A-table
  (testing "missing A.edn -> typed :no-A-table, never uniform-with-no-comment.
  Mutant: return a default table when A.edn is missing — this test then sees
  :ok and a moved marginal instead of the refusal."
    (let [opts (write-fixture!)]
      (.delete (io/file (:a-path opts)))
      (spit-jsonl (:records-dir opts) "test.jsonl"
                  [(record "r1" "reader says pending" "B17")])
      (let [result (live-r1/answers opts)]
        (is (= :no-A-table (:status result)))
        (is (nil? (:benefits result)))))))

(deftest cache-recomputes-on-append
  (testing "cache: appending a line to a records file changes the next call's
  answer and names the new id"
    (let [opts (write-fixture!)]
      (spit-jsonl (:records-dir opts) "test.jsonl"
                  [(record "r1" "reader says pending" "B17")])
      (let [first-answer (get-in (live-r1/cached-answers opts) [:benefits "B17"])
            _ (is (= ["r1"] (:used first-answer)))
            ;; ensure the mtime actually changes on fast filesystems
            _ (Thread/sleep 5)
            _ (spit (io/file (:records-dir opts) "test.jsonl")
                    (str (json/generate-string (record "r2" "habit observed" "B17")) "\n")
                    :append true)
            _ (.setLastModified (io/file (:records-dir opts) "test.jsonl")
                                (+ 10000 (System/currentTimeMillis)))
            second-answer (get-in (live-r1/cached-answers opts) [:benefits "B17"])]
        (is (= ["r1" "r2"] (:used second-answer)))
        (is (not= (:log-hash first-answer) (:log-hash second-answer)))
        (is (not= 3/7 (get-in second-answer [:marginals :avail :pending])))
        (is (= #{:placeholder :joe} (:calibration second-answer)))))))

(deftest polarity-negative-reads-says-false
  (testing "polarity negative reads :says-false: one negative PENDING reading
  moves :pending DOWN from 1/4 (3 pending states out of 15 -> 1/5 mass;
  the complement shares the rest)"
    (let [opts (write-fixture!)]
      (spit-jsonl (:records-dir opts) "test.jsonl"
                  [(record "r1" "reader says pending" "B17" :polarity "negative")])
      (let [answer (get-in (live-r1/answers opts) [:benefits "B17"])]
        ;; evid = 3/15 * 1/4 + 12/15 * 3/4 = 13/20; posterior pending = (3/15*1/4)/(13/20) = 1/13
        (is (= 1/13 (get-in answer [:marginals :avail :pending])))))))

;; ---------------------------------------------------------------- routes

(def ^:private test-opts (atom nil))

(defn- handler []
  (http/make-handler {:registry nil :patterns nil}))

(use-fixtures :once
  (fn [f]
    (let [opts (write-fixture!)]
      (spit-jsonl (:records-dir opts) "test.jsonl"
                  [(record "r1" "reader says pending" "B17")])
      (reset! test-opts opts)
      (with-redefs [live-r1/default-links :files
                    live-r1/default-seed-path (:seed-path opts)
                    live-r1/default-records-dir (:records-dir opts)
                    live-r1/default-a-path (:a-path opts)]
        (f)))))

(defn- get-json [uri]
  (let [resp ((handler) {:request-method :get :uri uri})]
    (assoc resp :json (json/parse-string (:body resp) true))))

(deftest route-all-benefits
  (testing "GET /api/alpha/cascade-live/r1 -> 200 with all seed benefits,
  ratios as strings plus doubles (the witness readback at the wire: \"3/7\")"
    (live-r1/reset-cache!)
    (let [{:keys [status json]} (get-json "/api/alpha/cascade-live/r1")]
      (is (= 200 status))
      (is (:ok json))
      (is (= #{:B17 :B42} (set (keys (:benefits json)))))
      (let [b17 (:B17 (:benefits json))]
        (is (= "3/7" (get-in b17 [:marginals :avail :pending :ratio])))
        (is (= (double 3/7) (get-in b17 [:marginals :avail :pending :value])))
        (is (= "1/3" (get-in b17 [:marginals :reach :none :ratio])))
        (is (= ["r1"] (:used b17)))
        (is (= ["placeholder"] (:calibration b17)))
        (is (string? (:log-hash b17)))))))

(deftest route-one-benefit
  (testing "GET /api/alpha/cascade-live/r1/B17 -> 200 with the witness numbers"
    (live-r1/reset-cache!)
    (let [{:keys [status json]} (get-json "/api/alpha/cascade-live/r1/B17")]
      (is (= 200 status))
      (is (= "3/7" (get-in json [:marginals :avail :pending :ratio]))))))

(deftest route-unknown-benefit-404
  (testing "GET /api/alpha/cascade-live/r1/B99 -> 404 typed"
    (live-r1/reset-cache!)
    (let [{:keys [status json]} (get-json "/api/alpha/cascade-live/r1/B99")]
      (is (= 404 status))
      (is (= "unknown-benefit" (str (:error json))))
      (is (= "B99" (:benefit json))))))


(deftest type-object-row-wins
  (testing "claude-14 review: an A row keyed [type object] reads the
  axis value (item enters state:completed -> capability; 6 of 15 states, so 2/3), while another object of the
  same type with no row of its own is unread :no-A-row"
    (let [opts (write-fixture!)
          a-path (:a-path opts)]
      (spit a-path (pr-str {["item enters state" "state:completed"]
                            {:axis :avail :value :capability :r 3/4 :calibration :placeholder}}))
      (spit-jsonl (:records-dir opts) "test.jsonl"
                  [(assoc (record "t1" "item enters state" "B17")
                          :sentence {:subject "item:M-x" :verb "enters" :object "state:completed"})
                   (assoc (record "t2" "item enters state" "B42")
                          :sentence {:subject "item:M-y" :verb "enters" :object "state:started"})])
      (let [res (live-r1/answers opts)]
        (is (= 2/3 (get-in res [:benefits "B17" :marginals :avail :capability]))) ; 6 of 15 states: (6*3/4)/(6*3/4 + 9*1/4)
        (is (= [{:id "t2" :reason :no-A-row}] (get-in res [:benefits "B42" :unread])))))))

(deftest contradiction-refuses-one-benefit
  (testing "claude-14 review: two certain readings (r = 1) that contradict leave zero
  evidence; that benefit is refused :zero-evidence and the others are still answered"
    (let [opts (write-fixture!)]
      (spit (:a-path opts) (pr-str {"sure" {:axis :avail :value :pending :r 1 :calibration :placeholder}}))
      (spit-jsonl (:records-dir opts) "test.jsonl"
                  [(record "s1" "sure" "B17")
                   (record "s2" "sure" "B17" :polarity "negative")])
      (let [res (live-r1/answers opts)]
        (is (= :ok (:status res)))
        (is (= :zero-evidence (get-in res [:benefits "B17" :reason])))
        ;; uniform prior: 3 of 15 states are :pending
        (is (= 1/5 (get-in res [:benefits "B42" :marginals :avail :pending])))))))

(deftest reliability-as-logged-map
  (testing "claude-14 review: the log writes reliability as {origin, value}; an argued record
  carrying it is read at that value and its origin shows in :calibration; argued with none
  stays unread"
    (let [opts (write-fixture!)]
      (spit-jsonl (:records-dir opts) "test.jsonl"
                  [(record "m1" "reader says pending" "B17" :modality "argued"
                           :reliability {:origin "placeholder" :value 0.75})
                   (record "m2" "reader says pending" "B42" :modality "argued")])
      (let [res (live-r1/answers opts)]
        (is (= 3/7 (get-in res [:benefits "B17" :marginals :avail :pending])))
        (is (= #{:record-placeholder} (get-in res [:benefits "B17" :calibration])))
        (is (= [{:id "m2" :reason :argued-without-reliability}]
               (get-in res [:benefits "B42" :unread])))))))

(deftest record-view-traverses
  (testing "E3: a used record id leads to the record and to each benefit it bears on,
  with how R1 reads it there; an unread one names its reason; an unknown id is typed"
    (let [opts (write-fixture!)]
      (spit-jsonl (:records-dir opts) "test.jsonl"
                  [(update (record "v1" "reader says pending" "B17") :roles
                           assoc :about ["benefit:B17" "benefit:B42"])
                   (record "v2" "no such type" "B17")])
      (let [v (live-r1/record-view "v1" opts)]
        (is (= :ok (:status v)))
        (is (= ["B17" "B42"] (mapv :benefit (:bears-on v))))
        (is (= :pending (get-in v [:bears-on 0 :reading :value])))
        (is (= "3/4" (get-in v [:bears-on 0 :reading :r :ratio]))))
      (is (= :no-A-row (get-in (live-r1/record-view "v2" opts) [:bears-on 0 :unread])))
      (is (= :unknown-record (:status (live-r1/record-view "nope" opts)))))))

(deftest item-r1-for-selection
  (testing "E4: an item linked to one benefit reads 1 - P(capability); two benefits multiply;
  unlinked is typed; a linked benefit refused makes the item refused, never a default"
    (let [opts (write-fixture!)]
      (spit (:seed-path opts)
            (pr-str {:cards [{:id "B17" :sources ["M-one" "M-both"] :missing ["G2"]}
                             {:id "B42" :sources ["M-both"]}]}))
      (spit (:a-path opts) (pr-str {"cap" {:axis :avail :value :capability :r 3/4 :calibration :placeholder}}))
      (spit-jsonl (:records-dir opts) "test.jsonl" [(record "c1" "cap" "B17")])
      (live-r1/reset-cache!)
      ;; B17: P(cap) = 2/3 (6 of 15 states, reading at 3/4); B42 uniform: 6/15 = 2/5
      (let [result (live-r1/item-r1 "m-one" opts)
            answer (get-in (live-r1/cached-answers opts) [:benefits "B17"])
            old-result (dissoc result :benefit-notes)]
        (is (= {:status :linked :below 1/3 :benefits ["B17"]}
               (select-keys result [:status :below :benefits])))
        (is (= "6d4edbc4e348e06fd76ea66fbb2aac174734b35a814f1f187d21813ea7870fc3"
               (:log-hash result)))
        (is (= (:log-hash (live-r1/cached-answers opts)) (:log-hash result)))
        (is (= (get-in answer [:marginals :avail])
               (get-in result [:benefit-notes 0 :avail])))
        (is (= (get-in answer [:marginals :reach])
               (get-in result [:benefit-notes 0 :reach])))
        (is (= ["G2"] (get-in result [:benefit-notes 0 :missing])))
        ;; R1ThreeAxesWitness.witness_reach_unmoved: the pending reading
        ;; leaves every reach marginal at exactly 1/3.
        (is (= {:none 1/3 :witness 1/3 :realised 1/3}
               (get-in result [:benefit-notes 0 :reach])))
        (is (= {:status :linked :item "m-one" :benefits ["B17"]
                :via [{:via :seed :target "benefit:B17"}]
                :by-benefit [{:benefit "B17" :below 1/3}]
                :below 1/3 :log-hash (:log-hash (live-r1/cached-answers opts))
                :calibration #{:placeholder}}
               old-result)))
      ;; PC-C2a (b): one linked benefit -- :by-benefit :below equals :below
      (let [one (live-r1/item-r1 "m-one" opts)]
        (is (= (:below one) (get-in one [:by-benefit 0 :below]))))
      ;; PC-C2a (a): two benefits with different capability marginals -- one
      ;; entry per benefit in :benefits order, each 1 - that benefit's own
      ;; P(capability), neither equal to the combined :below
      (let [both (live-r1/item-r1 "M-both" opts)]
        (is (= [{:benefit "B17" :below 1/3} {:benefit "B42" :below 3/5}]
               (:by-benefit both)))
        (is (= ["B17" "B42"] (mapv :benefit (:by-benefit both))))
        (is (not= (:below both) (get-in both [:by-benefit 0 :below])))
        (is (not= (:below both) (get-in both [:by-benefit 1 :below])))
        ;; PC-C2a (c): the first benefit's own figure is the same whether the
        ;; item has one link or two
        (is (= (get-in (live-r1/item-r1 "m-one" opts) [:by-benefit 0])
               (get-in both [:by-benefit 0]))))
      (is (= (- 1 (* 2/3 2/5)) (:below (live-r1/item-r1 "M-both" opts))))
      ;; PC-C2a (d): unlinked and refused results carry no :by-benefit key
      (is (nil? (:by-benefit (live-r1/item-r1 "M-nobody" opts))))
      (is (not (contains? (live-r1/item-r1 "M-nobody" opts) :by-benefit)))
      (is (= :unlinked (:status (live-r1/item-r1 "M-nobody" opts))))
      (is (not (contains? (live-r1/item-r1 "M-nobody" opts) :by-benefit)))
      (spit (:a-path opts) (pr-str {"cap" {:axis :avail :value :capability :r 1 :calibration :placeholder}}))
      (spit-jsonl (:records-dir opts) "test.jsonl" [(record "c1" "cap" "B17")
                                                    (record "c2" "cap" "B17" :polarity "negative")])
      (live-r1/reset-cache!)
      (is (= {:status :refused :reason :zero-evidence}
             (select-keys (live-r1/item-r1 "M-one" opts) [:status :reason])))
      ;; PC-C2a (d): a refused result carries no :by-benefit key either
      (is (not (contains? (live-r1/item-r1 "M-one" opts) :by-benefit))))))

(deftest item-r1-note-for-cardless-subject
  (testing "an R-K subject retains its marginals and says that no benefit card exists"
    (let [opts (write-fixture!)
          opts (assoc opts :links :store
                      :graph {:status :ok :read-id "fixture"
                              :counts {} :targets #{"R-K4"}
                              :builds [{:item "M-run" :capability "R-K4"}]
                              :enlarges [] :witnesses {}})]
      (spit (:a-path opts) (pr-str {}))
      (let [result (live-r1/item-r1 "M-run" opts)
            note (first (:benefit-notes result))]
        (is (= :linked (:status result)))
        (is (= "R-K4" (:benefit note)))
        (is (= :absent (:card note)))
        (is (not (contains? note :missing)))
        (is (= #{:avail :reach} (set (filter #(contains? note %) [:avail :reach]))))))))

(deftest item-paths-from-accepted-links
  (testing "claude-14 2026-11-27: an item reaches benefits by a seed source, an accepted
  benefit link, or a capability link through the cards' :foundations; an item with none says
  why (typed reason, benefit-ambiguous, or no row); a seed link outranks a reason"
    (let [opts (write-fixture!)
          dir (.getParent (io/file (:seed-path opts)))
          dpath (str (io/file dir "link-decisions.json"))
          rpath (str (io/file dir "link-reasons.json"))
          opts (assoc opts :decisions-path dpath :reasons-path rpath)]
      (spit (:seed-path opts)
            (pr-str {:cards [{:id "B17" :sources ["M-seeded"] :foundations ["K7" "K4"]}
                             {:id "B42" :sources [] :foundations ["K7"]}]}))
      (spit dpath (json/generate-string
                   {"links" {"M-direct" {"target" "benefit:B42"}
                             "M-store" {"target" "capability:K7"}
                             "M-proof" {"target" "capability:K4"}}
                    "benefit-ambiguous-or-shadow" {"M-vague" {"target" "unclear"}}}))
      (spit rpath (json/generate-string
                   {"reasons" {"M-old" {"reason" "stale"} "M-seeded" {"reason" "stale"}}}))
      (live-r1/reset-cache!)
      (is (= ["B42"] (:benefits (live-r1/item-r1 "M-direct" opts))))
      (is (= ["B17" "B42"] (:benefits (live-r1/item-r1 "M-store" opts))))
      (is (= ["B17"] (:benefits (live-r1/item-r1 "M-proof" opts))))
      (is (= :linked (:status (live-r1/item-r1 "M-seeded" opts))) "a seed link outranks a reason row")
      (is (= {:reason "stale"} (:why (live-r1/item-r1 "M-old" opts))))
      (is (= {:ambiguous "unclear"} (:why (live-r1/item-r1 "M-vague" opts))))
      (is (= {:no-row true} (:why (live-r1/item-r1 "M-new" opts))))
      (spit dpath (json/generate-string {"links" {"M-measure" {"target" "capability:K12"}}}))
      (is (= {:capability-without-benefit "capability:K12"} (:why (live-r1/item-r1 "M-measure" opts)))
          "a capability no card rests on is reported, not dropped")
      (testing "claude-14 2026-11-29: a gap link, or a seed gap's :items, reaches every benefit the gap blocks"
        (spit (:seed-path opts)
              (pr-str {:cards [{:id "B17" :sources [] :foundations ["K7"] :missing ["G5"]}
                               {:id "B42" :sources [] :foundations ["K7"] :missing ["G5" "G1"]}]
                       :gaps [{:id "G1" :items ["M-intake"]} {:id "G9" :items ["M-orphan-gap"]}]}))
        (spit dpath (json/generate-string {"links" {"M-host" {"target" "gap:G5"}}}))
        (is (= ["B17" "B42"] (:benefits (live-r1/item-r1 "M-host" opts))))
        (is (= [{:via :gap :target "gap:G5"}] (:via (live-r1/item-r1 "M-host" opts))))
        (is (= ["B42"] (:benefits (live-r1/item-r1 "M-intake" opts))) "seed gap :items count")
        (is (= {:gap-without-benefit "gap:G9"} (:why (live-r1/item-r1 "M-orphan-gap" opts)))
            "a gap no card lists is reported, not dropped")))))
