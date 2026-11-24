(ns futon3c.giraffe.status-contradictions-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [futon3c.giraffe.pass :as pass]
            [futon3c.giraffe.readings :as readings]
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
