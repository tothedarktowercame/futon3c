(ns futon3c.circus.operator-focus-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.test :refer [deftest is]]
            [futon3c.circus.operator-focus :as sut]
            [futon3c.circus.hou-store :as hou-store]
            [futon3c.arxana.records :as records]
            [futon3c.arxana.store :as store]
            [futon3c.arxana.turn-mention-writer :as writer]
            [futon3c.arxana.item-inventory :as inventory]
            [futon3c.xiang.turn-store :as turns]))

(def items [{:id "M-a" :state :open} {:id "M-b" :state :open}
            {:id "E-c" :state :closed :closed-at "2026-01-01T05:00:00Z" :closing-commit "toy-commit"}])
(def base {:until "2026-01-01T08:00:00Z" :window-hours 6 :items items :needs [["M-a" "M-b"]]})
(defn turn [id at seat named tag]
  {:id id :created-at (str "2026-01-01T" at ":00:00Z") :seat seat :named named :mission-id tag
   :pin [[id "toy-digest"]]})

(defn pending-turn [id at seat session tag]
  {:id id :created-at (str "2026-01-01T" at "Z") :seat seat :named [] :mission-id tag
   :pin [[id "toy-digest"]] :pending-reason :reply-not-landed :session session})

(deftest names-override-tags-and-seats-aggregate
  (let [out (sut/focus-window (assoc base :turns [(turn "a" "03" "seat-a" ["M-a"] "M-b")
                                                 (turn "b" "04" "seat-b" [] "M-a")
                                                 (turn "c" "05" "seat-c" [] nil)
                                                 (turn "d" "06" "seat-a" ["E-c"] nil)]))]
    (is (= [{:item "M-a" :turn-count 2 :seats ["seat-a" "seat-b"] :most-recent "2026-01-01T04:00:00Z"}]
           (get-in out [:report :focus])))
    (is (= [{:seat "seat-c" :turn-count 1}] (get-in out [:report :no-mission])))
    (is (= ["E-c"] (mapv :item (get-in out [:report :just-closed]))))
    (is (= {"M-a" :focus "M-b" :associated} (get-in out [:focus-input :relations])))
    (is (= 4 (count (get-in out [:focus-input :evidence-pin]))))
    (is (= #{:relations :evidence-pin :header-ids :needs-members :needs-expected}
           (set (keys (:focus-input out)))))))

(deftest window-boundaries-and-ranking
  (let [out (sut/focus-window (assoc base :turns [(turn "excluded" "02" "s" ["M-a"] nil)
                                                 (turn "included" "08" "s" ["M-b"] nil)
                                                 (turn "future" "09" "s" ["M-a"] nil)
                                                 (turn "earlier" "03" "s" ["M-a"] nil)]))]
    (is (= 2 (get-in out [:report :turns])))
    (is (= ["M-b" "M-a"] (mapv :item (get-in out [:report :focus]))))
    (is (= #{"included" "earlier"} (set (map first (get-in out [:focus-input :evidence-pin])))))))

(deftest closure-is-a-status-transition
  (is (sut/closing-change "**Status:** OPEN" "**Status:** DONE (toy)"))
  (is (sut/closing-change "Status: OPEN" "Status: CLOSED"))
  (is (not (sut/closing-change "Status: DONE old words" "Status: DONE new words")))
  (is (not (sut/closing-change "Status: OPEN" "Status: OPEN\nOrdinary prose says CLOSED"))))

(deftest pending-mission-tag-credited-once-per-session
  (let [flood (for [n (range 40)]
                (pending-turn (str "p" n) (format "05:%02d:00" n) "codex-seat" "session-1" "M-x"))
        out (sut/focus-window (assoc base
                                     :items [{:id "M-x" :state :open} {:id "M-y" :state :open}]
                                     :turns (concat flood
                                                    [(turn "a1" "03" "seat-a" ["M-y"] nil)
                                                     (turn "a2" "04" "seat-b" ["M-y"] nil)])))]
    (is (= [{:item "M-y" :turn-count 2 :seats ["seat-a" "seat-b"] :most-recent "2026-01-01T04:00:00Z"}
            {:item "M-x" :turn-count 1 :seats ["codex-seat"] :most-recent "2026-01-01T05:39:00Z"}]
           (get-in out [:report :focus])))
    (is (= 1 (get-in out [:report :turn-kinds :pending-mission-tag-sessions])))
    (is (= 40 (get-in out [:report :turn-kinds :pending])))))

(deftest pending-mission-tag-split-over-two-sessions-counts-two
  (let [flood (concat (for [n (range 20)]
                        (pending-turn (str "p1-" n) (format "05:%02d:00" n) "codex-seat" "session-1" "M-x"))
                      (for [n (range 20)]
                        (pending-turn (str "p2-" n) (format "04:%02d:00" n) "codex-seat" "session-2" "M-x")))
        out (sut/focus-window (assoc base :items [{:id "M-x" :state :open}]
                                     :turns flood))]
    (is (= [{:item "M-x" :turn-count 2 :seats ["codex-seat"] :most-recent "2026-01-01T05:19:00Z"}]
           (get-in out [:report :focus])))
    (is (= 2 (get-in out [:report :turn-kinds :pending-mission-tag-sessions])))))

(deftest pending-without-mission-tag-credited-to-nothing
  (let [out (sut/focus-window (assoc base
                                     :turns [(pending-turn "p" "05:00:00" "seat-a" "session-1" nil)
                                             (turn "a" "04" "seat-b" ["M-a"] nil)]))]
    (is (= [{:item "M-a" :turn-count 1 :seats ["seat-b"] :most-recent "2026-01-01T04:00:00Z"}]
           (get-in out [:report :focus])))
    (is (= 0 (get-in out [:report :turn-kinds :pending-mission-tag-sessions])))
    (is (= [] (get-in out [:report :no-mission]))
        "an unanswered untagged turn is pending, not no-mission")))

(deftest answered-mission-tagged-turn-counted-as-before
  ;; Answered (non-pending) turns keep today's counting: one turn each.
  (let [out (sut/focus-window (assoc base
                                     :turns [(turn "a" "03" "seat-a" [] "M-a")
                                             (turn "b" "04" "seat-a" [] "M-a")]))]
    (is (= [{:item "M-a" :turn-count 2 :seats ["seat-a"] :most-recent "2026-01-01T04:00:00Z"}]
           (get-in out [:report :focus])))
    (is (= 0 (get-in out [:report :turn-kinds :pending-mission-tag-sessions])))))

(deftest clock-joined-missions-credit-untagged-turns
  (with-redefs [inventory/current-items (fn [_] items)
                sut/with-closures (fn [xs _ _] xs)
                sut/with-gcc-successors (fn [_ xs _] xs)
                turns/list-records (fn [& _]
                                     [{:id "t1" :record {:origin "operator" :created_at "2026-01-01T04:00:00Z"
                                                         :agent_id "claude-16" :session_id "s"}}
                                      {:id "t2" :record {:origin "operator" :created_at "2026-01-01T05:00:00Z"
                                                         :agent_id "claude-16" :session_id "s"}}])
                hou-store/headers-for-turn
                (fn [_ _] {:headers [{:id "h-empty" :asserted-content {:hou/relations []}}]})
                writer/evidence-text (fn [& _] (throw (AssertionError. "evidence text path called")))]
    (let [out (sut/operator-focus {:turn-store {:dir "/invented"}
                                   :read-needs (fn [_] {:readings [] :basis-records []})
                                   :read-clocks (fn [_] {["claude-16" "s"]
                                                         [{:at "2026-01-01T03:00:00Z"
                                                           :mission-id "M-a" :status :clocked}]})}
                                  base)]
      (is (= [{:item "M-a" :turn-count 2 :seats ["claude-16"] :most-recent "2026-01-01T05:00:00Z"}]
             (get-in out [:report :focus])))
      (is (= [] (get-in out [:report :no-mission])))
      (is (= 2 (get-in out [:report :turn-kinds :clock-joined]))))))

(deftest clock-join-uses-the-latest-decision-and-does-not-revive-an-older-clock
  ;; Review addition (claude-27): the decision in force at the turn decides.
  ;; t1 falls after an unclocking, so the older M-a clock must not claim it;
  ;; t2 falls after a later clock on M-b.
  (with-redefs [inventory/current-items (fn [_] items)
                sut/with-closures (fn [xs _ _] xs)
                sut/with-gcc-successors (fn [_ xs _] xs)
                turns/list-records (fn [& _]
                                     [{:id "t1" :record {:origin "operator" :created_at "2026-01-01T04:00:00Z"
                                                         :agent_id "claude-16" :session_id "s"}}
                                      {:id "t2" :record {:origin "operator" :created_at "2026-01-01T05:00:00Z"
                                                         :agent_id "claude-16" :session_id "s"}}])
                hou-store/headers-for-turn
                (fn [_ _] {:headers [{:id "h-empty" :asserted-content {:hou/relations []}}]})
                writer/evidence-text (fn [& _] (throw (AssertionError. "evidence text path called")))]
    (let [out (sut/operator-focus {:turn-store {:dir "/invented"}
                                   :read-needs (fn [_] {:readings [] :basis-records []})
                                   :read-clocks (fn [_] {["claude-16" "s"]
                                                         [{:at "2026-01-01T02:00:00Z"
                                                           :mission-id "M-a" :status :clocked}
                                                          {:at "2026-01-01T03:00:00Z"
                                                           :mission-id nil :status :unclocked}
                                                          {:at "2026-01-01T04:30:00Z"
                                                           :mission-id "M-b" :status :clocked}]})}
                                  base)]
      (is (= ["M-b"] (mapv :item (get-in out [:report :focus]))))
      (is (= 1 (get-in out [:report :turn-kinds :clock-joined])))
      (is (= [{:seat "claude-16" :turn-count 1}] (get-in out [:report :no-mission]))))))

(deftest clock-join-never-overrides-an-existing-tag
  (with-redefs [inventory/current-items (fn [_] items)
                sut/with-closures (fn [xs _ _] xs)
                sut/with-gcc-successors (fn [_ xs _] xs)
                turns/list-records (fn [& _]
                                     [{:id "t1" :record {:origin "operator" :created_at "2026-01-01T04:00:00Z"
                                                         :agent_id "claude-16" :session_id "s"
                                                         :mission_id "M-b"}}])
                hou-store/headers-for-turn
                (fn [_ _] {:headers [{:id "h-empty" :asserted-content {:hou/relations []}}]})
                writer/evidence-text (fn [& _] (throw (AssertionError. "evidence text path called")))]
    (let [out (sut/operator-focus {:turn-store {:dir "/invented"}
                                   :read-needs (fn [_] {:readings [] :basis-records []})
                                   :read-clocks (fn [_] {["claude-16" "s"]
                                                         [{:at "2026-01-01T03:00:00Z"
                                                           :mission-id "M-a" :status :clocked}]})}
                                  base)]
      (is (= ["M-b"] (mapv :item (get-in out [:report :focus]))))
      (is (= 0 (get-in out [:report :turn-kinds :clock-joined]))))))

(deftest unavailable-clock-source-is-a-notice-never-an-exception
  (with-redefs [inventory/current-items (fn [_] items)
                sut/with-closures (fn [xs _ _] xs)
                sut/with-gcc-successors (fn [_ xs _] xs)
                turns/list-records (fn [& _]
                                     [{:id "t1" :record {:origin "operator" :created_at "2026-01-01T04:00:00Z"
                                                         :agent_id "claude-16" :session_id "s"}}])
                hou-store/headers-for-turn
                (fn [_ _] {:headers [{:id "h-empty" :asserted-content {:hou/relations []}}]})
                writer/evidence-text (fn [& _] (throw (AssertionError. "evidence text path called")))]
    (doseq [read-clocks [(fn [_] (throw (ex-info "futon1b down" {:reason :x})))
                         (fn [_] nil)]]
      (let [out (sut/operator-focus {:turn-store {:dir "/invented"}
                                     :read-needs (fn [_] {:readings [] :basis-records []})
                                     :read-clocks read-clocks}
                                    base)]
        (is (map? (get-in out [:report :turn-kinds])))
        (is (= 0 (get-in out [:report :turn-kinds :clock-joined])))
        (is (= [{:seat "claude-16" :turn-count 1}] (get-in out [:report :no-mission]))
            "no clock, no join: the turn stays no-mission, and the report still returns")
        (is (some #(= :clocks-unavailable (:reason %)) (get-in out [:report :notices])))))))

(deftest stored-headers-drive-window-and-tagged-pending-credits-once
  (with-redefs [inventory/current-items (fn [_] items)
                sut/with-closures (fn [xs _ _] xs)
                sut/with-gcc-successors (fn [_ xs _] xs)
                turns/list-records (fn [& _]
                                     [{:id "headered" :record {:origin "operator" :created_at "2026-01-01T03:00:00Z"}}
                                      {:id "pending" :record {:origin "operator" :created_at "2026-01-01T04:00:00Z"}}
                                      {:id "tagged-pending" :record {:origin "operator" :created_at "2026-01-01T05:00:00Z"
                                                                     :mission_id "M-b"}}])
                hou-store/headers-for-turn
                (fn [_ turn]
                  (if (= "headered" (:id turn))
                    {:headers [{:id "hou-header-1" :asserted-content
                                {:hou/turn "headered" :hou/relations [["M-a" :focus] ["M-b" :associated]]}}]}
                    {:pending :header-absent}))
                writer/evidence-text (fn [& _] (throw (AssertionError. "evidence text path called")))]
    (let [out (sut/operator-focus {:turn-store {:dir "/invented"}
                                   :read-needs (fn [_] {:readings [] :basis-records []})
                                   :read-clocks (fn [_] {})}
                                  base)]
      (is (= ["M-b" "M-a"] (mapv :item (get-in out [:report :focus])))
          "the tagged pending turn credits M-b once (most-recent ranks it first)")
      (is (= {:headered 1 :pending 2 :pending-mission-tag-sessions 1
              :clock-joined 0 :mission-tag 0 :no-mission 0}
             (get-in out [:report :turn-kinds])))
      (is (= 1 (:turn-count (second (get-in out [:report :focus])))))
      (is (= ["hou-header-1"] (get-in out [:focus-input :header-ids])))
      (is (= 2 (count (filter #(= :pending (:reason %)) (get-in out [:report :notices]))))))))

(deftest closure-time-comes-from-git-not-file-mtime
  (let [root (.toFile (java.nio.file.Files/createTempDirectory "focus-git" (make-array java.nio.file.attribute.FileAttribute 0)))
        doc (io/file root "holes" "M-toy.md")
        run (fn [& args] (let [r (apply shell/sh "git" "-C" (str root) args)]
                          (is (zero? (:exit r))) r))
        commit (fn [at]
                 (run "add" "holes/M-toy.md")
                 (run "-c" "user.name=Toy" "-c" "user.email=toy@example.invalid"
                      "-c" "commit.gpgsign=false" "commit" "-qm" "fixture"
                      :env (assoc (into {} (System/getenv)) "GIT_AUTHOR_DATE" at "GIT_COMMITTER_DATE" at)))]
    (try
      (.mkdirs (.getParentFile doc)) (run "init" "-q")
      (spit doc "# M-toy\nStatus: OPEN\n") (commit "2026-01-01T01:00:00Z")
      (spit doc "# M-toy\nStatus: DONE\n") (commit "2026-01-01T04:00:00Z")
      (let [xs (sut/with-closures [{:id "M-toy" :path (str doc) :state :closed}]
                                  "2026-01-01T08:00:00Z" 6)]
        (is (= (sut/millis "2026-01-01T04:00:00Z") (sut/millis (:closed-at (first xs)))))
        (is (= 40 (count (:closing-commit (first xs))))))
      (finally (doseq [f (reverse (file-seq root))] (io/delete-file f))))))

(deftest superseded-tags-follow-successors-but-names-do-not
  (let [old {:id "M-old" :state :closed :successors ["M-new"]}
        opts (assoc base :items [old {:id "M-new" :state :open}]
                    :turns [(turn "tagged" "03" "seat-a" [] "M-old")
                            (turn "named" "04" "seat-b" ["M-old"] "M-new")])
        out (sut/focus-window opts)]
    (is (= [{:item "M-new" :turn-count 1 :seats ["seat-a"] :most-recent "2026-01-01T03:00:00Z"}]
           (get-in out [:report :focus])))
    (is (= 1 (:turn-count (first (get-in out [:report :notices])))))
    (is (= "M-old" (:item (first (get-in out [:report :notices]))))))
  (let [out (sut/focus-window
             (assoc base :items [{:id "M-a" :state :closed :successors ["M-b"]}
                                {:id "M-b" :state :closed :successors ["M-a"]}]
                    :turns [(turn "cycle" "03" "seat-a" [] "M-a")]))]
    (is (= :supersession-cycle (:reason (first (get-in out [:report :notices])))))
    (is (empty? (get-in out [:report :focus]))))
  (let [by-id (into {} (for [n (range 10)]
                        [(str "M-" n) {:successors [(str "M-" (inc n))]}]))]
    (is (= :supersession-limit (get-in (sut/resolve-tag by-id "M-0") [:notice :reason]))))
  (is (= {:item "M-c" :path ["M-a" "M-b" "M-c"]}
         (sut/resolve-tag {"M-a" {:successors ["M-b"]}
                           "M-b" {:successors ["M-c"]}
                           "M-c" {:successors []}}
                          "M-a")))
  (is (= :supersession-ambiguous
         (get-in (sut/resolve-tag {"M-a" {:successors ["M-b" "M-c"]}} "M-a")
                 [:notice :reason]))))

(deftest gcc-successors-ignore-stale-attestations-and-never-read-files
  (let [old {:id "M-old" :source {:sha256 "current"}}
        new {:id "M-new" :source {:sha256 "new"}}
        old-ref (inventory/item-record "M-old") new-ref (inventory/item-record "M-new")
        claim (records/make-clusion
               {:type-revision [:supersedes 1]
                :endpoints [{:role :successor :kind :clusion :target {:clusion/id (:id new-ref)}}
                            {:role :predecessor :kind :clusion :target {:clusion/id (:id old-ref)}}]
                :asserted-content {}})
        att (records/make-attestation
             {:subject-clusion-id (:id claim) :basis :exact :standing :verified :coverage :complete
              :producer "futon3c/item-inventory"
              :method {:name :supersession-census :version 1}
              :content {:file/sha256 "current"}})
        entities {(:id claim) claim (:id att) att}
        cfg {:graph-store :stub
             :items-by-id {"M-old" old "M-new" new}
             :item-id-by-clusion {(:id old-ref) "M-old" (:id new-ref) "M-new"}}]
    (with-redefs [clojure.core/slurp (fn [& _] (throw (AssertionError. "read mission file")))
                  store/bounded-query!
                  (fn [_ q]
                    (case (:query/type q)
                      :role-reverse (do (is (= #{:edge-type :endpoint-role :endpoint-id :limit :order :query/type}
                                                (set (keys q))))
                                        {:ok {:status :ok :edge-ids [(:id claim)]}})
                      :attestations (do (is (= #{:subject-id :limit :query/type} (set (keys q))))
                                        {:ok {:status :ok :attestation-ids [(:id att)]}})))
                  store/get-entity (fn [_ id] {:ok (entities id)})]
      (is (= ["M-new"] (sut/read-successors cfg old)))
      (is (= [] (sut/read-successors cfg (-> old
                                             (assoc :status-line "OPEN")
                                             (assoc-in [:source :sha256] "changed"))))
          "un-superseding changes the source SHA, so the immutable old claim is stale"))))

(deftest lagging-graph-index-is-unread-not-no-successor
  ;; A :stale-index answer carries no edge ids. Read as "no successor", the
  ;; clock decision would cache it until the mission file changed.
  (let [answers (atom nil)]
    (with-redefs [store/bounded-query! (fn [_ _] (let [a (first @answers)]
                                                   (swap! answers #(or (next %) %))
                                                   a))
                  store/get-entity (fn [_ _] {:ok nil})]
      (reset! answers [{:ok {:status :stale-index}}])
      (is (= :supersession-unread
             (try (sut/read-successors {:graph-store :stub} {:id "M-a"}) nil
                  (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))))
      (reset! answers [{:ok {:status :stale-index}} {:ok {:status :ok :edge-ids []}}])
      (is (= [] (sut/read-successors {:graph-store :stub} {:id "M-a"}))
          "a lag that clears within the retries reads normally"))))

(deftest two-gcc-claims-for-one-predecessor-are-ambiguous
  (let [ids ["M-b" "M-c"]
        refs (into {} (map (fn [id] [id (inventory/item-record id)]))
                   (conj ids "M-a"))
        claims (mapv (fn [id]
                       (records/make-clusion
                        {:type-revision [:supersedes 1]
                         :endpoints [{:role :successor :kind :clusion
                                      :target {:clusion/id (:id (refs id))}}
                                     {:role :predecessor :kind :clusion
                                      :target {:clusion/id (:id (refs "M-a"))}}]
                         :asserted-content {}})) ids)
        atts (mapv #(records/make-attestation
                     {:subject-clusion-id (:id %) :basis :exact :standing :verified :coverage :complete
                      :producer "futon3c/item-inventory"
                      :method {:name :supersession-census :version 1}
                      :content {:file/sha256 "same"}}) claims)
        entities (into {} (map (juxt :id identity)) (concat claims atts))
        cfg {:graph-store :stub
             :item-id-by-clusion (into {} (map (fn [[id r]] [(:id r) id])) refs)}]
    (with-redefs [store/bounded-query!
                  (fn [_ q]
                    (if (= :role-reverse (:query/type q))
                      {:ok {:status :ok :edge-ids (mapv :id claims)}}
                      {:ok {:status :ok :attestation-ids
                            [(:id (first (filter #(= (:subject-id q) (:subject-clusion-id %)) atts)))]}}))
                  store/get-entity (fn [_ id] {:ok (entities id)})]
      (let [successors (sut/read-successors cfg {:id "M-a" :source {:sha256 "same"}})]
        (is (= ids successors))
        (is (= :supersession-ambiguous
               (get-in (sut/resolve-tag {"M-a" {:successors successors}} "M-a")
                       [:notice :reason])))))))

(deftest gcc-successors-follow-chains-from-turn-roots-only
  (let [graph {"M-a" ["M-b"] "M-b" ["M-c"] "M-c" [] "M-x" ["M-y"]}
        reads (atom [])
        items (mapv (fn [id] {:id id}) ["M-a" "M-b" "M-c" "M-x" "M-y"])]
    (with-redefs [sut/read-successors (fn [_ item] (swap! reads conj (:id item)) (graph (:id item)))]
      (let [out (into {} (map (juxt :id :successors))
                      (sut/with-gcc-successors {} items ["M-a" "M-a" "M-unknown"]))]
        (is (= {"M-a" ["M-b"] "M-b" ["M-c"] "M-c" [] "M-x" [] "M-y" []} out))
        (is (= {:item "M-c" :path ["M-a" "M-b" "M-c"]}
               (sut/resolve-tag (into {} (map (fn [[k v]] [k {:successors v}])) out) "M-a")))
        (is (= ["M-a" "M-b" "M-c"] @reads) "each reachable item is read once; unrelated items are not read")))))
