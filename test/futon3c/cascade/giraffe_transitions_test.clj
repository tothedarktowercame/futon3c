(ns futon3c.cascade.giraffe-transitions-test
  "Planted cases for futon3c.cascade.giraffe-transitions (Cascade Live E1, first source).
  The run snapshots are real: giraffe_runs_fixture.edn holds the linked items' rows from two
  consecutive Giraffe field runs (2026-11-25 06:49 and 18:05). Where a test needs a change,
  it edits one state-group in memory and says which."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [cheshire.core :as json]
            [futon3c.cascade.giraffe-transitions :as gt])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def fixture (edn/read-string (slurp (io/resource "futon3c/cascade/giraffe_runs_fixture.edn"))))

(defn- as-read [{:keys [run-id items]}]
  {:status :ok :run-id run-id
   :items (into {} (for [{:keys [sha row]} items]
                     [(str/lower-case (name (:id row)))
                      {:id (name (:id row)) :state-group (some-> (:state-group row) name) :sha sha}]))})

(def links
  "Every fixture item linked to benefit:BT, M-turns-first also to benefit:BU."
  (into {} (for [{:keys [row]} (get-in fixture [:new :items])
                 :let [k (str/lower-case (name (:id row)))]]
             [k (if (= k "m-turns-first") ["benefit:BT" "benefit:BU"] ["benefit:BT"])])))

(defn- edit-state [snapshot id state]
  (update snapshot :items
          (fn [items] (mapv #(if (= id (name (get-in % [:row :id])))
                               (assoc-in % [:row :state-group] state) %)
                            items))))

(defn- tmp-dir [] (str (Files/createTempDirectory "gt-test" (make-array FileAttribute 0))))

(defn- write-run! [root run-id rows & {:keys [input]}]
  (let [d (io/file root run-id)]
    (.mkdirs d)
    (spit (io/file d "manifest.edn") (pr-str {:sources {:missions "x"}}))
    (when-not (= input :none)
      (spit (io/file d "input.edn") (or input (pr-str {:items rows}))))
    d))

(defn- write-seed! [dir]
  (let [f (io/file dir "seed.edn")]
    (spit f (pr-str {:cards (for [[b items] (reduce (fn [m [k bs]] (reduce #(update %1 %2 (fnil conj []) k) m bs))
                                                    {} links)]
                              {:id (subs b (count "benefit:")) :sources (vec items)})}))
    (str f)))

;; ---------------------------------------------------------------- the comparison

(deftest real-consecutive-runs-compare
  (testing "the two real runs as they are: the comparison runs and names both runs"
    (let [recs (gt/transitions (as-read (:prev fixture)) (as-read (:new fixture)) links)]
      ;; recorded so the acceptance can quote it: no linked item moved between these runs
      (is (= [] recs)))))

(deftest one-edited-state-group-is-exactly-one-record
  (testing "edit: M-turns-first :started -> :completed in the newer real run"
    (let [new (as-read (edit-state (:new fixture) "M-turns-first" :completed))
          prev (as-read (:prev fixture))
          [r & more] (gt/transitions prev new links)
          sha (:sha (first (filter #(= "M-turns-first" (name (get-in % [:row :id])))
                                   (get-in fixture [:new :items]))))]
      (is (nil? more))
      (is (= {"subject" "item:M-turns-first" "verb" "enters" "object" "state:completed"} (get r "sentence")))
      (is (= ["benefit:BT" "benefit:BU"] (get-in r ["roles" "about"])))
      (is (= "verified" (get r "modality")))
      (is (= (str "giraffe:" (get-in fixture [:new :run-id])) (get-in r ["evidence" "pin"])))
      (is (= sha (get-in r ["evidence" "object-ref"])))
      (is (= "started" (get-in r ["evidence" "from-state"])))
      (is (= (get-in fixture [:prev :run-id]) (get-in r ["evidence" "from-run"])))
      (is (= "2026-11-25T18:05:33.492Z" (get r "at"))))))

(deftest an-unlinked-item-emits-nothing
  (testing "edit: an item linked to no benefit changes state; and a linked item is dropped from links"
    (let [prev (as-read (:prev fixture))
          new (as-read (edit-state (:new fixture) "M-turns-first" :completed))]
      (is (= [] (gt/transitions prev new (dissoc links "m-turns-first"))))
      (is (= [] (gt/transitions (assoc-in prev [:items "m-nobody"] {:id "M-nobody" :state-group "started"})
                                (assoc-in (as-read (:new fixture)) [:items "m-nobody"]
                                          {:id "M-nobody" :state-group "completed"})
                                links))))))

(deftest a-vanished-linked-item-is-a-record-not-silence
  (let [prev (as-read (:prev fixture))
        new (update (as-read (:new fixture)) :items dissoc "m-turns-first")
        [r] (gt/transitions prev new links)]
    (is (= "state:not-in-run" (get-in r ["sentence" "object"])))))

;; ---------------------------------------------------------------- unreadable runs refuse

(deftest unreadable-runs-refuse-typed
  (let [root (tmp-dir)
        rows (mapv :row (get-in fixture [:prev :items]))]
    (write-run! root "20261125T000000.000Z-aaaa" rows)
    (testing "input.edn missing"
      (write-run! root "20261125T010000.000Z-bbbb" nil :input :none)
      (is (= :input-missing (:reason (gt/read-items (io/file root "20261125T010000.000Z-bbbb"))))))
    (testing "garbage input.edn"
      (write-run! root "20261125T020000.000Z-cccc" nil :input "{:items [")
      (is (= :unreadable (:reason (gt/read-items (io/file root "20261125T020000.000Z-cccc"))))))
    (testing "an indexed input whose items object is missing from the store"
      (write-run! root "20261125T030000.000Z-dddd" nil
                  :input (pr-str {:schema [:giraffe/run-index 1] :kind :input
                                  :content {:items {:giraffe/object-ref (apply str (repeat 64 "0"))}}}))
      (is (= :object-missing (:reason (gt/read-items (io/file root "20261125T030000.000Z-dddd"))))))
    (testing "no items"
      (write-run! root "20261125T040000.000Z-eeee" [])
      (is (= :no-items (:reason (gt/read-items (io/file root "20261125T040000.000Z-eeee"))))))
    (testing "compare-newest! on an unreadable newest run refuses; it never says no changes"
      (write-run! root "20261125T050000.000Z-ffff" nil :input "not edn {")
      (let [called (atom 0)
            res (gt/compare-newest! {:root root :seed (write-seed! root)
                                     :append! (fn [_] (swap! called inc) {"status" "appended"})})]
        (is (= :refused (:status res)))
        (is (= :unreadable (:reason res)))
        (is (= "20261125T050000.000Z-ffff" (:run-id res)))
        (is (not (contains? res :changes)))
        (is (zero? @called))))))

;; ---------------------------------------------------------------- the writer, end to end

(def type-decl
  {"item enters state" {"subject-kind" "item" "verb" "enters" "object-kind" "state"
                        "channel" "source" "where" "Giraffe field runs (state-group per item)"}})

(deftest through-the-one-writer-once-then-exists
  (testing "two legacy runs built from the real rows, edit M-turns-first -> :completed;
            appended through cascade_records.py into a temp log; a repeat is exists"
    (let [root (tmp-dir) log (tmp-dir)
          prev-rows (mapv :row (get-in fixture [:prev :items]))
          new-rows (mapv :row (get-in (edit-state (:new fixture) "M-turns-first" :completed) [:items]))
          _ (write-run! root (get-in fixture [:prev :run-id]) prev-rows)
          _ (write-run! root (get-in fixture [:new :run-id]) new-rows)
          _ (spit (io/file log "types.json") (json/generate-string type-decl))
          opts {:root root :seed (write-seed! root) :append! #(gt/append-via-script! % log)}
          a (gt/compare-newest! opts)
          b (gt/compare-newest! opts)
          lines (str/split-lines (slurp (io/file log "giraffe-watcher.jsonl")))]
      (is (= [:ok 1 1] [(:status a) (:changes a) (:appended a)]) (pr-str a))
      (is (= ["exists"] (mapv #(get % "status") (:replies b))))
      (is (= 1 (count lines)))
      (is (= "item:M-turns-first" (get-in (json/parse-string (first lines)) ["sentence" "subject"]))))))

(deftest the-writer-refuses-without-the-type-declared
  (let [log (tmp-dir)
        r (first (gt/transitions (as-read (:prev fixture))
                                 (as-read (edit-state (:new fixture) "M-turns-first" :completed)) links))
        reply (gt/append-via-script! r log)]
    (is (= "refused" (get reply "status")))
    (is (str/includes? (get reply "why") "unknown type"))))

;; ---------------------------------------------------------------- the watcher hook

(deftest on-cycle-compares-once-per-new-run
  (let [root (tmp-dir)
        calls (atom 0)
        opts {:root root :seed (write-seed! root) :append! (fn [_] (swap! calls inc) {"status" "appended"})}
        wait (fn [] (loop [i 0] (when (and (< i 50) (:in-flight (gt/status))) (Thread/sleep 100) (recur (inc i)))))]
    (write-run! root (get-in fixture [:prev :run-id]) (mapv :row (get-in fixture [:prev :items])))
    (write-run! root (get-in fixture [:new :run-id])
                (mapv :row (get-in (edit-state (:new fixture) "M-turns-first" :completed) [:items])))
    (gt/on-cycle! opts) (wait)
    (gt/on-cycle! opts) (wait)
    (is (= 1 @calls) "same newest run: compared once")
    (is (= (get-in fixture [:new :run-id]) (:last-run (gt/status))))
    (write-run! root "20261126T000000.000Z-zzzz"
                (mapv :row (get-in (edit-state (:new fixture) "M-turns-first" :unstarted) [:items])))
    (gt/on-cycle! opts) (wait)
    (is (= 2 @calls) "a newer run: compared again (M-turns-first completed -> unstarted)")))
