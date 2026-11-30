(ns futon3c.cascade.giraffe-transitions-test
  "Planted cases for futon3c.cascade.giraffe-transitions (Cascade Live E1, first source).
  The run snapshots are real: giraffe_runs_fixture.edn holds the linked items' rows from two
  consecutive Giraffe field runs (2026-11-25 06:49 and 18:05). Where a test needs a change,
  it edits one state-group in memory and says which."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [cheshire.core :as json]
            [futon3c.cascade.giraffe-transitions :as gt]
            [futon3c.cascade.live-r1 :as live-r1])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

;; The watcher hook's link coverage calls live-r1/item-paths with no :links option; in tests
;; that must be the seed and link files, never the live store (live-r1/default-links).
(use-fixtures :each (fn [f] (with-redefs [live-r1/default-links :files] (f))))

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

;; ---------------------------------------------------------------- runs that land between cycles

(defn- rows-with [state]
  (mapv :row (get-in (edit-state (:new fixture) "M-turns-first" state) [:items])))

(defn- counting-append [calls] (fn [r] (swap! calls conj r) {"status" "appended"}))

(deftest a-move-between-unhandled-runs-is-recorded
  (testing "A -> B -> C: M-turns-first moves A->B (started -> completed), B->C nothing;
            handled only at C, from A"
    (let [root (tmp-dir) seed (write-seed! root) calls (atom [])]
      (write-run! root "20261125T010000.000Z-A" (rows-with :started))
      (write-run! root "20261125T020000.000Z-B" (rows-with :completed))
      (write-run! root "20261125T030000.000Z-C" (rows-with :completed))
      (let [res (gt/compare-newest! {:root root :seed seed :append! (counting-append calls)
                                     :since "20261125T010000.000Z-A"})]
        (is (= [:ok 2 1 true] [(:status res) (:pairs res) (:changes res) (:since-found res)]))
        (is (= "giraffe:20261125T020000.000Z-B" (get-in (first @calls) ["evidence" "pin"])))
        (is (= "20261125T010000.000Z-A" (get-in (first @calls) ["evidence" "from-run"])))))))

(deftest without-a-seed-every-r1-linked-item-is-watched
  (testing "claude-14 2026-11-29: with no :seed the links are live-r1's item-paths, so an item
            linked only through a capability (no seed :sources) is watched and its move recorded"
    (let [root (tmp-dir) calls (atom [])
          seed (str (io/file root "r1-seed.edn"))
          dec (str (io/file root "link-decisions.json"))
          rea (str (io/file root "link-reasons.json"))]
      (spit seed (pr-str {:cards [{:id "BT" :sources [] :foundations ["K1"]}]}))
      (spit dec (json/generate-string {"links" {"M-turns-first" {"target" "capability:K1"}}}))
      (spit rea (json/generate-string {"reasons" {}}))
      ((requiring-resolve 'futon3c.cascade.live-r1/reset-cache!))
      (write-run! root "20261125T010000.000Z-A" (rows-with :started))
      (write-run! root "20261125T020000.000Z-B" (rows-with :completed))
      (let [res (gt/compare-newest! {:root root :append! (counting-append calls)
                                     :r1-paths {:links :files :seed-path seed :decisions-path dec :reasons-path rea}})]
        ((requiring-resolve 'futon3c.cascade.live-r1/reset-cache!))
        (is (= [:ok 1 1] [(:status res) (:linked res) (:changes res)]) (pr-str (dissoc res :replies)))
        (is (= ["benefit:BT"] (get-in (first @calls) ["roles" "about"])))))))

(defn- rows-without [id] (vec (remove #(= id (name (:id %))) (rows-with :started))))

(deftest a-one-run-absence-is-a-flicker-not-two-records
  (testing "claude-14 2026-11-29: A started, B absent, C started -> no record, one flicker"
    (let [root (tmp-dir) seed (write-seed! root) calls (atom [])]
      (write-run! root "20261125T010000.000Z-A" (rows-with :started))
      (write-run! root "20261125T020000.000Z-B" (rows-without "M-turns-first"))
      (write-run! root "20261125T030000.000Z-C" (rows-with :started))
      (let [res (gt/compare-newest! {:root root :seed seed :append! (counting-append calls)
                                     :since "20261125T010000.000Z-A"})]
        (is (= [0 1 {}] [(:changes res) (:flickers res) (:held res)]) (pr-str (dissoc res :replies)))))))

(deftest a-return-in-another-state-is-one-record
  (testing "A started, B absent, C completed -> one record, from started, pinned to C"
    (let [root (tmp-dir) seed (write-seed! root) calls (atom [])]
      (write-run! root "20261125T010000.000Z-A" (rows-with :started))
      (write-run! root "20261125T020000.000Z-B" (rows-without "M-turns-first"))
      (write-run! root "20261125T030000.000Z-C" (rows-with :completed))
      (gt/compare-newest! {:root root :seed seed :append! (counting-append calls) :since "20261125T010000.000Z-A"})
      (is (= [["state:completed" "started" "giraffe:20261125T030000.000Z-C"]]
             (mapv #(vector (get-in % ["sentence" "object"]) (get-in % ["evidence" "from-state"]) (get-in % ["evidence" "pin"])) @calls))))))

(deftest a-tip-absence-is-held-then-confirmed-or-dropped
  (testing "A started, B absent at the tip -> held, no record; the next call, as the watcher
            makes it (since B, :held passed back): C absent -> one vanish record pinned to B,
            confirmed by C; C present -> nothing"
    (doseq [[c-rows expect] [[(rows-without "M-turns-first")
                              [["state:not-in-run" "giraffe:20261125T020000.000Z-B" "20261125T030000.000Z-C" "started"]]]
                             [(rows-with :started) []]]]
      (let [root (tmp-dir) seed (write-seed! root) calls (atom [])]
        (write-run! root "20261125T010000.000Z-A" (rows-with :started))
        (write-run! root "20261125T020000.000Z-B" (rows-without "M-turns-first"))
        (let [r1 (gt/compare-newest! {:root root :seed seed :append! (counting-append calls)
                                      :since "20261125T010000.000Z-A"})]
          (is (= [0 #{"m-turns-first"}] [(:changes r1) (set (keys (:held r1)))]))
          (write-run! root "20261125T030000.000Z-C" c-rows)
          (gt/compare-newest! {:root root :seed seed :append! (counting-append calls)
                               :since (:to-run r1) :held (:held r1)})
          (is (= expect (mapv #(vector (get-in % ["sentence" "object"]) (get-in % ["evidence" "pin"])
                                       (get-in % ["evidence" "confirmed-by"]) (get-in % ["evidence" "from-state"]))
                              @calls))))))))

(deftest a-move-that-comes-back-is-two-records
  (testing "A started, B completed, C started: two records, not none"
    (let [root (tmp-dir) seed (write-seed! root) calls (atom [])]
      (write-run! root "20261125T010000.000Z-A" (rows-with :started))
      (write-run! root "20261125T020000.000Z-B" (rows-with :completed))
      (write-run! root "20261125T030000.000Z-C" (rows-with :started))
      (gt/compare-newest! {:root root :seed seed :append! (counting-append calls)
                           :since "20261125T010000.000Z-A"})
      (is (= ["state:completed" "state:started"] (mapv #(get-in % ["sentence" "object"]) @calls))))))

(deftest no-since-is-newest-against-previous-and-says-so
  (let [root (tmp-dir) seed (write-seed! root) calls (atom [])]
    (write-run! root "20261125T010000.000Z-A" (rows-with :started))
    (write-run! root "20261125T020000.000Z-B" (rows-with :completed))
    (write-run! root "20261125T030000.000Z-C" (rows-with :completed))
    (doseq [since [nil "20261124T000000.000Z-gone"]]
      (let [res (gt/compare-newest! {:root root :seed seed :append! (counting-append calls) :since since})]
        (is (= [:ok 1 0 false] [(:status res) (:pairs res) (:changes res) (:since-found res)]))))))

(deftest an-unreadable-middle-run-is-bridged-and-named
  (let [root (tmp-dir) seed (write-seed! root) calls (atom [])]
    (write-run! root "20261125T010000.000Z-A" (rows-with :started))
    (write-run! root "20261125T020000.000Z-B" nil :input "not edn {")
    (write-run! root "20261125T030000.000Z-C" (rows-with :completed))
    (let [res (gt/compare-newest! {:root root :seed seed :append! (counting-append calls)
                                   :since "20261125T010000.000Z-A"})]
      (is (= [:ok 1 1] [(:status res) (:pairs res) (:changes res)]))
      (is (= [["20261125T020000.000Z-B" :unreadable]] (mapv (juxt :run-id :reason) (:unreadable res)))))))

;; ---------------------------------------------------------------- the watcher hook

(defn- reset-state! []
  (reset! @#'gt/!state {:last-run nil :last-field-run nil :last-result nil :in-flight false}))

(defn- wait-idle []
  (loop [i 0] (when (and (< i 50) (:in-flight (gt/status))) (Thread/sleep 100) (recur (inc i)))))

(deftest on-cycle-carries-the-last-field-run
  (testing "cycle 1 sees A, B (no move); C (move) and D land before cycle 2; cycle 2 records C's move"
    (reset-state!)
    (let [root (tmp-dir) calls (atom [])
          opts {:root root :seed (write-seed! root) :append! (counting-append calls)}]
      (write-run! root "20261125T010000.000Z-A" (rows-with :started))
      (write-run! root "20261125T020000.000Z-B" (rows-with :started))
      (gt/on-cycle! opts) (wait-idle)
      (is (= "20261125T020000.000Z-B" (:last-field-run (gt/status))))
      (write-run! root "20261125T030000.000Z-C" (rows-with :completed))
      (write-run! root "20261125T040000.000Z-D" (rows-with :completed))
      (gt/on-cycle! opts) (wait-idle)
      (is (= ["giraffe:20261125T030000.000Z-C"] (mapv #(get-in % ["evidence" "pin"]) @calls)))
      (is (= "20261125T040000.000Z-D" (:last-field-run (gt/status)))))))

(deftest a-refusal-does-not-advance-the-last-field-run
  (reset-state!)
  (let [root (tmp-dir) calls (atom [])
        opts {:root root :seed (write-seed! root) :append! (counting-append calls)}]
    (write-run! root "20261125T010000.000Z-A" (rows-with :started))
    (write-run! root "20261125T020000.000Z-B" (rows-with :started))
    (gt/on-cycle! opts) (wait-idle)
    (write-run! root "20261125T030000.000Z-C" nil :input "not edn {")
    (gt/on-cycle! opts) (wait-idle)
    (is (= :refused (get-in (gt/status) [:last-result :status])))
    (is (= "20261125T020000.000Z-B" (:last-field-run (gt/status))))
    (write-run! root "20261125T040000.000Z-D" (rows-with :completed))
    (gt/on-cycle! opts) (wait-idle)
    (is (= ["giraffe:20261125T040000.000Z-D"] (mapv #(get-in % ["evidence" "pin"]) @calls)))
    (is (= "20261125T020000.000Z-B" (get-in (first @calls) ["evidence" "from-run"])))))

(deftest on-cycle-compares-once-per-new-run
  (reset-state!)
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
