(ns futon3c.giraffe.status-contradictions-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [futon3c.giraffe.pass :as pass]
            [futon3c.giraffe.readings :as readings]
            [futon3c.giraffe.run-data :as run-data]
            [futon3c.giraffe.status-contradictions :as sut]))

(defn- temp-root []
  (.toFile (java.nio.file.Files/createTempDirectory
            "giraffe-status-contradictions-"
            (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- item [root id text order]
  (let [f (io/file root (str (name id) ".md"))]
    (spit f text)
    {:id id :state-group :unstarted :source-order order
     :source-pin {:path (.getAbsolutePath f)
                  :sha256 (readings/sha256 text)}}))

(defn- repin [item]
  (assoc-in item [:source-pin :sha256]
            (readings/sha256 (slurp (get-in item [:source-pin :path])))))

(defn- annotated [items]
  (:items (sut/annotate-input {:as-of "2026-11-24" :items items :edges []})))

(defn- contradictions [items id]
  (:status-contradictions (first (filter #(= id (:id %)) (annotated items)))))

(deftest planted-status-contradictions
  (sut/clear-cache!)
  (let [root (temp-root)
        parent (item root :M-parent "# Parent\n\n**Status:** CLOSED 2026-11-01\n" 0)
        child (item root :E-child
                    (str "# Child\n\n**Status:** OPEN; parent mission status `READY-TO-CLOSE`\n"
                         "**Parent mission:** `M-parent.md`\n") 1)
        absent (item root :E-absent "# No status\n\nSome work.\n" 2)
        carry (item root :E-carry
                   (str "# Carry\n\n**Status:** OPEN — items moved here when Joe closed the mission.\n"
                        "**Parent:** `M-parent.md` (CLOSED).\n") 3)]
    (testing "1 open under closed parent"
      (is (= [:open-under-closed-parent :header-claim-contradicted]
             (mapv :kind (contradictions [parent child absent carry] :E-child)))))
    (testing "2 contradicted header claim carries both pins and quotes"
      (let [c (second (contradictions [parent child absent carry] :E-child))]
        (is (= "READY-TO-CLOSE" (get-in c [:item :claimed-status])))
        (is (= "CLOSED" (get-in c [:parent :actual-status])))
        (is (every? :source-pin [(:item c) (:parent c)]))
        (is (every? :quote [(:item c) (:parent c)]))))
    (testing "3 absent is typed, never default-open"
      (is (= [{:kind :status-absent
               :item {:source-pin (:source-pin absent) :line nil :quote nil}
               :parent nil}]
             (contradictions [parent child absent carry] :E-absent))))
    (testing "4 explicit carry-forward text suppresses open-under-closed"
      (is (empty? (contradictions [parent child absent carry] :E-carry))))
    (testing "contradictions are a separate pass field, without changing readiness"
      (let [input (sut/annotate-input {:as-of "2026-11-24"
                                       :items [parent child absent carry] :edges []})
            output (pass/pass input)]
        (is (= [:open-under-closed-parent :header-claim-contradicted]
               (mapv :kind (get-in output [:status-contradictions :E-child]))))
        (is (= :ready (get-in output [:readiness :E-child :status])))
        (is (= [:open-under-closed-parent :header-claim-contradicted]
               (mapv :kind (:status-contradictions
                            (first (filter #(= :E-child (:id %)) (:order output)))))))))))

(deftest parent-only-change-invalidates-child-not-unrelated
  (sut/clear-cache!)
  (let [root (temp-root)
        parent (item root :M-parent "# Parent\n\n**Status:** OPEN\n" 0)
        child (item root :E-child "# Child\n\n**Status:** OPEN\n**Parent:** M-parent\n" 1)
        other (item root :E-other "# Other\n\n**Status:** OPEN\n" 2)
        before (into {} (map (juxt :id identity)) (annotated [parent child other]))
        _ (spit (get-in parent [:source-pin :path]) "# Parent\n\n**Status:** CLOSED\n")
        parent' (repin parent)
        after (into {} (map (juxt :id identity)) (annotated [parent' child other]))]
    (testing "5 parent pin participates in the child's comparison key"
      (is (empty? (:status-contradictions (:E-child before))))
      (is (= [:open-under-closed-parent]
             (mapv :kind (:status-contradictions (:E-child after)))))
      (is (= (:E-other before) (:E-other after))))))

;; ------------------------------------------------ stored across runs

(defn- corpus
  "Parent with two children and two items it does not own. Source files live
  under SRC; the Giraffe root (object store) is separate."
  [src]
  [(item src :M-parent "# Parent\n\n**Status:** OPEN\n" 0)
   (item src :E-child "# Child\n\n**Status:** OPEN; parent mission status `OPEN`\n**Parent mission:** `M-parent.md`\n" 1)
   (item src :E-child2 "# Child 2\n\n**Status:** OPEN\n**Parent:** M-parent\n" 2)
   (item src :E-other "# Other\n\n**Status:** OPEN\n" 3)
   (item src :E-absent "# No status\n\nSome work.\n" 4)])

(defn- stored-run
  "One run over ITEMS against the Giraffe root ROOT with an empty process
  front (what a fresh JVM sees). Returns the items by id and the ids whose
  comparisons were computed."
  [root items]
  (sut/clear-cache!)
  (let [computed (atom [])
        annotated (:items (sut/annotate-input
                          {:as-of "2026-11-24" :items items :edges []}
                          {:root root :store? true :computed computed}))]
    {:items (into {} (map (juxt :id identity)) annotated)
     :computed @computed}))

(defn- contradiction-bytes [items]
  (run-data/canonical-edn (mapv :status-contradictions items)))

(defn- keyed-rows [root]
  (with-open [c (run-data/connect-objects root false)
              s (.createStatement c)
              r (.executeQuery s "SELECT key, sha FROM keyed_objects ORDER BY key")]
    (loop [rows []]
      (if (.next r)
        (recur (conj rows [(.getString r 1) (.getString r 2)]))
        rows))))

(defn- execute-sql! [root sql]
  (with-open [c (run-data/connect-objects root true)
              s (.createStatement c)]
    (.executeUpdate s sql)))

(deftest read-only-annotation-computes-cache-misses-without-writing
  (let [root (temp-root)
        src (str root "/src")
        _ (.mkdirs (io/file src))
        items (corpus src)
        ;; Create the database schema, but deliberately leave the keyed cache
        ;; empty so the read-only pass must compute every comparison.
        _ (with-open [_ (run-data/connect-objects root true)])
        computed (atom [])
        annotated (:items (sut/annotate-input
                           {:as-of "2026-11-24" :items items :edges []}
                           {:root root :store? false :computed computed}))]
    (is (= 5 (count annotated)))
    (is (= [:M-parent :E-child :E-child2 :E-other :E-absent] @computed))
    (is (empty? (keyed-rows root)))))

(deftest comparisons-persist-in-the-object-store-across-runs
  (let [root (temp-root)
        src (str root "/src")
        _ (.mkdirs (io/file src))
        items (corpus src)
        first-run (stored-run root items)
        second-run (stored-run root items)]
    (testing "1 second run over the same corpus computes nothing, output byte-identical"
      (is (= [:M-parent :E-child :E-child2 :E-other :E-absent] (:computed first-run)))
      (is (= [] (:computed second-run)))
      (is (= 5 (count (keyed-rows root))))
      (is (= (contradiction-bytes (:items first-run))
             (contradiction-bytes (:items second-run)))))
    (testing "2 a parent's edit recomputes that parent and its children, no others"
      (let [parent (get-in first-run [:items :M-parent])
            _ (spit (get-in parent [:source-pin :path]) "# Parent\n\n**Status:** CLOSED\n")
            items' (assoc (vec items) 0 (repin parent))
            run (stored-run root items')]
        (is (= [:M-parent :E-child :E-child2] (:computed run)))
        (is (= [:open-under-closed-parent :header-claim-contradicted]
               (mapv :kind (:status-contradictions (:E-child (:items run)))))
            "child's stored result was replaced, not merged")
        (is (empty? (:computed (stored-run root items'))))
        (testing "3 an unrelated item's edit recomputes exactly that item"
          (let [other (get-in first-run [:items :E-other])]
            (spit (get-in other [:source-pin :path]) "# Other\n\n**Status:** DONE\n")
            (let [run (stored-run root (assoc items' 3 (repin other)))]
              (is (= [:E-other] (:computed run)))
              (is (= (:status-contradictions (:E-child (:items run)))
                     (:status-contradictions (:E-child
                                              (:items (stored-run root items')))))))))))))

(deftest rule-version-bump-recomputes-everything-once
  (let [root (temp-root)
        src (str root "/src")
        _ (.mkdirs (io/file src))
        items (corpus src)]
    (stored-run root items)
    (with-redefs [sut/rule-version (fn [] 2)]
      (let [bumped (stored-run root items)]
        (testing "4 first run under the new rule computes every comparison"
          (is (= [:M-parent :E-child :E-child2 :E-other :E-absent] (:computed bumped)))
          (is (= 5 (count (:computed bumped)))))
        (testing "4 the next run under it computes none, identically"
          (let [again (stored-run root items)]
            (is (= [] (:computed again)))
            (is (= (contradiction-bytes (:items bumped))
                   (contradiction-bytes (:items again)))))))
      (testing "4 the old rule's entries were not overwritten"
        (is (= [] (:computed (stored-run root items))))))
    (is (= 10 (count (keyed-rows root))))))

(deftest tampered-store-entries-are-misses-never-served
  (let [root (temp-root)
        src (str root "/src")
        _ (.mkdirs (io/file src))
        items (corpus src)
        baseline (:items (stored-run root items))
        row-for (fn [needle]
                  (first (filter #(str/includes? (first %) needle) (keyed-rows root))))
        child-row (row-for "E-child.md")
        other-row (row-for "E-other.md")]
    (testing "5a a body that no longer hashes to its recorded digest"
      (execute-sql! root (format
                          "UPDATE objects SET body=X'7b3a6b65792022787b7d' WHERE sha='%s'"
                          (second child-row)))
      (let [run (stored-run root items)]
        (is (= [:E-child] (:computed run)))
        (is (= (:status-contradictions (:E-child baseline))
               (:status-contradictions (:E-child (:items run)))))
        (testing "the true bytes replace the corrupt row, so the next run is a hit"
          (is (= [] (:computed (stored-run root items)))))))
    (testing "5b a key row pointing at another item's valid object"
      (execute-sql! root (format
                          "UPDATE keyed_objects SET sha='%s' WHERE key='%s'"
                          (second other-row) (first child-row)))
      (let [run (stored-run root items)]
        (is (= [:E-child] (:computed run)))
        (is (= (:status-contradictions (:E-child baseline))
               (:status-contradictions (:E-child (:items run)))))))))

;; ---------------------------------------------- two fresh JVMs, real -main

(defn- fixture-repo!
  "A one-repo missions corpus under which -main --source missions reads."
  [base]
  (let [repo (io/file base "futonX")
        missions (io/file repo "holes/missions")
        _ (.mkdirs (io/file repo ".git"))
        edges (io/file base "edges.json")]
    (.mkdirs missions)
    (.mkdirs (io/file base "giraffe-root"))
    (spit (io/file missions "M-parent.md") "**Status:** OPEN\n\nwork\n")
    (spit (io/file missions "M-child.md")
          "**Status:** OPEN; parent mission status `OPEN`\n**Parent mission:** `M-parent.md`\n")
    (spit (io/file missions "M-other.md") "**Status:** OPEN\n\nwork\n")
    (spit edges "{\"edges\": [], \"rejected\": []}")
    {:root (.getAbsolutePath (io/file base "giraffe-root"))
     :repo (.getAbsolutePath repo)
     :edges (.getAbsolutePath edges)
     :parent (.getAbsolutePath (io/file missions "M-parent.md"))
     :pass-edn (fn [root run-id]
                 (io/file root run-id "pass.edn"))}))

(defn- giraffe-main
  "Run futon3c.giraffe.run -main in a fresh JVM. Returns its stdout."
  [{:keys [root repo edges]}]
  (let [{:keys [exit out err]}
        (shell/sh "timeout" "300s"
                  (str (io/file (System/getProperty "java.home") "bin/java"))
                  "-cp" (System/getProperty "java.class.path")
                  "clojure.main" "-m" "futon3c.giraffe.run"
                  "--source" "missions" "--repos" repo
                  "--edges" edges "--root" root)]
    (is (= 0 exit) (str "exit " exit "\n" out "\n" err))
    out))

(defn- computed-from [out]
  (let [[_ n ids] (re-find #"(?m)^status-contradictions-computed: (\d+) (.*)$" out)]
    [(Long/parseLong n) (edn/read-string ids)]))

(defn- pass-contradictions [pass-edn]
  (run-data/canonical-edn (:status-contradictions (run-data/read-run-file
                                                   (.getParentFile pass-edn)
                                                   "pass.edn"))))

(deftest ^:slow two-fresh-jvms-reuse-every-comparison
  (let [base (str (temp-root) "/fixture")
        _ (.mkdirs (io/file base))
        {:keys [root parent pass-edn] :as fx} (fixture-repo! base)
        out-1 (giraffe-main fx)
        run-1 (second (re-find #"(?m)^run id: (.*)$" out-1))]
    (testing "1 first JVM computes all three"
      (is (= [3 [:M-child :M-other :M-parent]] (computed-from out-1))))
    (let [out-2 (giraffe-main fx)
          run-2 (second (re-find #"(?m)^run id: (.*)$" out-2))]
      (testing "1 second JVM computes none; contradictions byte-identical"
        (is (= [0 []] (computed-from out-2)))
        (is (= (pass-contradictions (pass-edn root run-1))
               (pass-contradictions (pass-edn root run-2)))))
      (testing "2 parent's status line changed: parent and its child only"
        (spit parent "**Status:** CLOSED\n\nwork\n")
        (is (= [2 [:M-child :M-parent]] (computed-from (giraffe-main fx))))))))
