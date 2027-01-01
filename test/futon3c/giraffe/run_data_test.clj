(ns futon3c.giraffe.run-data-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.pprint :as pp]
            [clojure.java.io :as io]
            [futon3c.giraffe.run-data :as data]
            [futon3c.giraffe.object-migration :as migration]
            [futon3c.giraffe.run :as run]))

;; The original byte contract, independent of the production writer.
(defn- reference-sorted [x]
  (cond
    (map? x) (into (sorted-map) (map (fn [[k v]] [(reference-sorted k) (reference-sorted v)])) x)
    (set? x) (into (sorted-set) (map reference-sorted) x)
    (sequential? x) (mapv reference-sorted x)
    :else x))

(defn- reference-edn [x]
  (with-out-str (pp/pprint (reference-sorted x))))

(defn- reference-sha [x]
  (data/sha256-bytes (.getBytes ^String (reference-edn x) "UTF-8")))

(deftest canonical-bytes-match-pprint
  (let [scalars [nil true false 0 Long/MIN_VALUE 123456789012345678901234567890N
                 7/13 1.2300M -0.0 1.2e100 ##Inf ##-Inf ##NaN
                 "" "é雪🙂" "\n\r\b\f\t\"\\ " \newline \space \tab \λ
                 :foo/bar 'foo/bar #inst "2026-01-01T10:00:00.123Z"
                 #uuid "ee5d5c74-620e-4e29-aa0b-462b0a1a1b56"]
        collections [scalars (list 1 2 3) #{} #{:z :a :b} #{1 2N 3/2}
                     {:z [1 2] :a (list "x" "y") :b {:inner #{3 2 1}}}
                     {nil 0 1 :a 2N :b 3/2 :c}
                     {:a/x 1 :a/y 2} {'a/x 1 'a/y 2} {:a/x 1 :b/y 2}
                     (with-meta [(with-meta 'foo {:flag true})] {:m 1})]]
    (doseq [x (concat scalars collections)]
      (is (= (reference-edn x) (data/canonical-edn x)))
      (is (= (reference-sha x) (data/logical-sha x))))
    (doseq [lift? [true false]]
      (binding [*print-namespace-maps* lift?]
        (let [x {:ns/a {:ns/b 1} :ns/c [2 3]}]
          (is (= (reference-edn x) (data/canonical-edn x)))
          (is (= (reference-sha x) (data/logical-sha x))))))
    (testing "incomparable keys retain the original sorting failure"
      (is (thrown? ClassCastException (reference-sha {:a 1 "b" 2})))
      (is (thrown? ClassCastException (data/logical-sha {:a 1 "b" 2}))))))

(deftest canonical-breaks-match-at-the-margin
  (doseq [n (range 55 80)
          :let [s (apply str (repeat n "x"))]
          x [[1 s 2] {:a [1 2 s] :b 3} [[:a :b] {:x s :y [1 2]} :z]
             {:a {:b {:c s}} :d [1 2 3]}]]
    (is (= (reference-edn x) (data/canonical-edn x)) (str "width " n))
    (is (= (reference-sha x) (data/logical-sha x)) (str "width " n))))

(deftest logical-sha-large-value
  (let [text (apply str (repeat 210 "x"))
        input (mapv (fn [n] {:id n :text text :tags [:a :b]}) (range 1500))
        start (System/nanoTime)
        digest (data/logical-sha input)
        elapsed (/ (- (System/nanoTime) start) 1e9)]
    (is (= 64 (count digest)))
    (is (< elapsed 1.5) (str "logical-sha took " elapsed " s"))))

(defn- temp-root []
  (.toFile (java.nio.file.Files/createTempDirectory "giraffe-objects-test-"
             (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- legacy! [root text]
  (let [sha (data/sha256-bytes (.getBytes ^String text "UTF-8"))
        f (data/object-file root sha)]
    (io/make-parents f) (spit f text) [sha f]))

(deftest packing-roundtrip-and-idempotence
  (let [root (temp-root) [sha f] (legacy! root "{:invented 1}\n")]
    (is (= :dry-run (:status (migration/migrate! root {}))))
    (is (not (.exists (data/object-db root))))
    (is (= 1 (:deleted (migration/migrate! root {:write? true}))))
    (is (not (.exists f)))
    (is (= "{:invented 1}\n" (String. ^bytes (data/object-bytes root sha) "UTF-8")))
    (is (= 0 (:deleted (migration/migrate! root {:write? true}))))
    (with-open [c (data/connect-objects root true)]
      (dotimes [_ 2] (data/put-object-bytes! c sha (.getBytes "{:invented 1}\n" "UTF-8")))
      (with-open [s (.createStatement c) r (.executeQuery s "SELECT count(*) FROM objects")]
        (.next r) (is (= 1 (.getLong r 1)))))))

(deftest bad-source-refuses-before-write
  (let [root (temp-root) [_ f] (legacy! root "{:invented 1}\n")]
    (spit f "bad")
    (doseq [write? [false true]]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"digest mismatch"
            (migration/migrate! root {:write? write?}))))
    (is (.exists f))
    (is (not (.exists (data/object-db root))))))

(deftest bad-existing-row-and-bad-run-retain-files
  (let [root (temp-root)
        _ (with-open [c (data/connect-objects root true)] (.isClosed c))
        [sha f] (legacy! root "{:invented 1}\n")]
    (with-open [c (data/connect-objects root true)]
      (data/put-object-bytes! c sha (.getBytes "corrupt" "UTF-8")))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"copy verification"
          (migration/migrate! root {:write? true})))
    (is (.exists f)))
  (let [root (temp-root) [_ f] (legacy! root "{:invented 1}\n")
        manifest (io/file root "run" "manifest.edn")]
    (io/make-parents manifest) (spit manifest "{}")
    (spit (io/file root "run" "input.edn") (pr-str {:schema data/index-schema}))
    (with-redefs [run/verify-run (fn [_] {:ok? false})]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Run verification"
            (migration/migrate! root {:write? true}))))
    (is (.exists f))))

(deftest first-writer-must-not-mask-legacy-objects
  (let [root (temp-root) [sha _] (legacy! root "{:invented 1}\n")]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Migrate legacy"
          (data/make-indexes! root {:items []} {})))
    (is (not (.exists (data/object-db root))))
    (is (some? (data/object-bytes root sha)))))

(deftest independent-connections-insert-the-same-object
  (let [root (temp-root) bytes (.getBytes "{:invented 2}\n" "UTF-8")
        sha (data/sha256-bytes bytes)
        jobs (doall (for [_ (range 4)]
                      (future (with-open [c (data/connect-objects root true)]
                                (dotimes [_ 10] (data/put-object-bytes! c sha bytes))))))]
    (doseq [job jobs] @job)
    (is (= (seq bytes) (seq (data/object-bytes root sha))))
    (with-open [c (data/connect-objects root false)
                s (.createStatement c) r (.executeQuery s "SELECT count(*) FROM objects")]
      (.next r) (is (= 1 (.getLong r 1))))))
