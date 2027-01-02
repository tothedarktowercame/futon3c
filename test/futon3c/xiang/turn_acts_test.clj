(ns futon3c.xiang.turn-acts-test
  "The turn->acts adapter against four real consecutive settled turns of
   session 564c8e50-c240-46fc-81ad-55afafbc63ee (claude-17 turns 391-394,
   2026-10-01T13:49-14:03Z), copied unmodified into turn_acts_fixtures/
   with claude-17's replies as text.

   The stretch: in turn 392's reply claude-17 posted the 🈸 offer
   \"Reply 'yes 1' or 'yes 2'\"; Joe accepted option 1 in turn 393
   (\"1\", read as approve) and commit d9d30ead in turn 393's happened
   carried it out. The 🈸 ask-actions of turns 391 (\"read how P11's
   records get written\") and 394 (\"do 1 now and look into 2\") Joe never
   answered."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [futon3c.logic.xiang :as lx]
            [futon3c.xiang.reply-target]
            [futon3c.xiang.turn-record]
            [futon3c.xiang.turn-acts :as ta]))

(def ^:private fixture-dir "test/futon3c/xiang/turn_acts_fixtures")

(def ^:private turn-files
  ["turn-455grB" "turn-xJ4TAP" "turn-I7n9AZ" "turn-HUylGP"])

(defn- read-json [name]
  (json/read-str (slurp (io/file fixture-dir name)) :key-fn keyword))

(defn- fixture-turn [base]
  {:record (read-json (str base ".json"))
   :reading (read-json (str base ".json.analysis.json"))
   :reply (slurp (io/file fixture-dir (str base ".reply.txt")))})

(defn- fixture-turns []
  (mapv (fn [base]
          (let [{:keys [record] :as turn} (fixture-turn base)]
            (assoc turn :commits (ta/happened-commits (:happened_summary record)))))
        turn-files))

(def turn-ids ["claude-17-turn-391" "claude-17-turn-392"
               "claude-17-turn-393" "claude-17-turn-394"])

;; ---------------------------------------------------------------------------

(deftest happened-commits-parse
  (let [t391 (:record (fixture-turn "turn-455grB"))
        t392 (:record (fixture-turn "turn-xJ4TAP"))]
    (is (= [{:repo "futon3c" :sha "1ee5fea7"
             :subject "xiaoxiang-preview: bind keys in REPL buffers running on their own copy of the mode map (+12 -0 over 1 files)"}]
           (ta/happened-commits (:happened_summary t391))))
    (is (= [] (ta/happened-commits (:happened_summary t392))))
    (is (= [] (ta/happened-commits nil)))))

(deftest turn-acts-kinds-and-ids
  (let [{:keys [record reading reply commits]} (first (fixture-turns))
        acts (ta/turn->acts record reading reply commits)
        by-id (into {} (map (juxt :id identity) acts))]
    (testing "operator fragments keep the reading's intents, with stable ids"
      (is (= :redirect (:kind (by-id "claude-17-turn-391-f-s1-0"))))
      (is (= :report-problem (:kind (by-id "claude-17-turn-391-f-s2-0"))))
      (is (= "operator" (:author (by-id "claude-17-turn-391-f-s1-0")))))
    (testing "reply paragraphs take the kind their mark declares"
      (let [reply-acts (filterv #(str/includes? (:id %) "-r-") acts)
            kinds (mapv :kind reply-acts)]
        (is (= [:report-problem :approve :ask-action] kinds)
            "㊩ ㊣ and 🈸; the ㊥ gist has no kind and is skipped"))
      (is (= ["㊩" "㊣" "🈸"]
             (mapv :mark (filter #(str/includes? (:id %) "-r-") acts))))
      (is (= 1 (:skipped (meta acts))) "the gist paragraph alone"))
    (testing "a 🈸 without options is :ask-action, not :offer"
      (is (some #(= :ask-action (:kind %)) acts))
      (is (not-any? #(= :offer (:kind %)) acts)))
    (testing "the happened commit is a :commit act"
      (is (= :commit (:kind (by-id "claude-17-turn-391-c-1ee5fea7")))))
    (testing "every kind is from the kernel's table"
      (is (every? #(contains? lx/kinds (:kind %)) acts)))))

(deftest reply-act-marks-keep-the-original-paragraph-index
  (let [record {:turn_id "agent-turn-1" :created_at "2026-11-17T00:00:00Z"
                :agent_id "agent" :session_id "session"}
        reply (str "㊢ [first] First report.\n\n"
                   "㊥ [middle] Skipped gist.\n\n"
                   "🈸 [third] Shall I continue?")
        acts (ta/turn->acts record {:sentences []} reply [])
        replies (filterv #(str/includes? (:id %) "-r-") acts)]
    (is (= ["agent-turn-1-r-0" "agent-turn-1-r-2"] (mapv :id replies)))
    (is (= ["㊢" "🈸"] (mapv :mark replies)))
    (is (= 1 (:skipped (meta acts))))
    (is (= [{:id "agent-turn-1-r-0" :mark "㊢" :text "[first] First report."}
            {:id "agent-turn-1-r-1" :mark "㊥" :text "[middle] Skipped gist."}
            {:id "agent-turn-1-r-2" :mark "🈸" :text "[third] Shall I continue?"}]
           (ta/reply-paragraphs record reply)))
    (is (not-any? #(= "agent-turn-1-r-1" (:id %)) replies)
        "the gist is a typed paragraph but not a kernel act")))

(deftest reply-and-commit-acts-use-the-reply-time
  (let [{:keys [record reading reply commits]} (first (fixture-turns))
        reply-at "2026-10-01T13:50:05Z"
        acts (ta/turn->acts (assoc record :reply_at reply-at) reading reply commits)]
    (is (every? #(= (:created_at record) (:at %))
                (filter (comp #{"operator"} :author) acts)))
    (is (every? #(= reply-at (:at %))
                (remove (comp #{"operator"} :author) acts)))))

(deftest absent-reply-time-preserves-established-acts
  (let [{:keys [record reading reply commits]} (first (fixture-turns))
        before (ta/turn->acts record reading reply commits)
        same-time (ta/turn->acts (assoc record :reply_at (:created_at record))
                                 reading reply commits)]
    (is (= (mapv (juxt :id :at) before)
           (mapv (juxt :id :at) same-time)))))

(deftest stored-system-acts-close-only-their-explicit-targets
  (let [operator {:record-id "turn-open"
                  :record {:turn_id "agent-turn-1" :created_at "2026-10-11T10:00:00Z"
                           :agent_id "agent" :session_id "session" :source_text "Please report."}
                  :reading {:sentences [{:id "s1" :fragments [{:intent "ask-action"
                                                                :text "Please report."}]}]}
                  :reply "🈸 Shall I also inspect it?" :commits []}
        system-acts [{:id "agent-session-end-n-0" :kind :notice :author "system"
                      :at "2026-10-11T10:01:00Z" :turn "agent-session-end"
                      :record "turn-end-abc" :port? false :standing? false}
                     {:id "agent-session-end-l-0" :kind :lapse :author "system"
                      :at "2026-10-11T10:01:00Z" :turn "agent-session-end"
                      :record "turn-end-abc" :target "agent-turn-1-r-0"
                      :port? false :standing? false}]
        ended {:record-id "turn-end-abc"
               :record {:turn_id "agent-session-end" :created_at "2026-10-11T10:01:00Z"
                        :agent_id "agent" :session_id "session" :origin "system"
                        :acts system-acts}
               :reading {} :reply "" :commits []}
        acts (ta/session-acts [operator ended])
        ports (ta/turn-ports acts "agent-session-end" "turn-end-abc")]
    (is (= system-acts (filterv #(= "turn-end-abc" (:record %)) acts))
        "system records contribute exactly their stored acts")
    (is (some #{"agent-turn-1-r-0"} (:closed-this-turn ports))
        "the agent-authored ask is lapsed")
    (is (some #{"agent-turn-1-f-s1-0"} (map :act (:still-open ports)))
        "the operator ask remains open")))

(deftest offer-options-are-detected
  (let [{:keys [record reading reply commits]} (second (fixture-turns))
        acts (ta/turn->acts record reading reply commits)
        offer (first (filter #(= :offer (:kind %)) acts))]
    (is (some? offer) "the 🈸 \"Reply 'yes 1' or 'yes 2'\" paragraph is an offer")
    (is (= [1 2] (:option offer)))
    (is (= "claude-17-turn-392" (:turn offer)))))

(deftest no-kind-intents-are-skipped-and-counted
  (let [record (:record (fixture-turn "turn-455grB"))
        reading {:sentences [{:id "s1"
                              :fragments [{:intent "frobnicate" :text "x"}
                                          {:intent "gist" :text "y"}
                                          {:intent "report" :text "z"}]}]}
        acts (ta/turn->acts record reading "" [])]
    (is (= 1 (count acts)) "only the report fragment has a kernel kind")
    (is (= :report (:kind (first acts))))
    (is (= 2 (:skipped (meta acts))) "the two no-kind intents are counted, not invented")))

(deftest reading-intent-aliases-name-kernel-kinds
  (let [record (:record (fixture-turn "turn-455grB"))
        reading {:sentences [{:id "s1"
                              :fragments [{:intent "agree" :text "Yes."}
                                          {:intent "challenge" :text "No."}]}]}
        acts (ta/turn->acts record reading "" [])]
    (is (= [:approve :disagree] (mapv :kind acts)))
    (is (zero? (:skipped (meta acts))))))

(deftest aliased-agree-accepts-the-preceding-offer
  (let [offer-turn {:record {:turn_id "agent-turn-offer"
                             :created_at "2026-10-11T03:59:00Z"
                             :agent_id "agent" :session_id "session"
                             :source_text "Choose."}
                    :reading {:sentences []}
                    :reply "🈸 Pick one:\n1. First\n2. Second"
                    :commits []}
        agree-turn {:record {:turn_id "agent-turn-agree"
                             :created_at "2026-10-11T04:00:00Z"
                             :agent_id "agent" :session_id "session"
                             :source_text "First."}
                    :reading {:sentences [{:id "s1"
                                           :fragments [{:intent "agree" :text "First."}]}]}
                    :reply "" :commits []}
        acts (ta/session-acts [offer-turn agree-turn])
        offer (first (filter #(= :offer (:kind %)) acts))
        accept (first (filter #(= :accept (:kind %)) acts))]
    (is (= "agent-turn-offer-r-0" (:id offer)))
    (is (= (:id offer) (:target accept)))
    (is (= :accept (:kind accept)))))

(deftest unknown-reading-intent-remains-skipped
  (let [record (:record (fixture-turn "turn-455grB"))
        acts (ta/turn->acts record
                            {:sentences [{:id "s1"
                                          :fragments [{:intent "muse" :text "Perhaps."}]}]}
                            "" [])]
    (is (empty? acts))
    (is (= 1 (:skipped (meta acts))))))

(deftest formerly-refusing-agree-reading-has-ports
  ;; Copied from turn-5JBr6g.json.analysis.json; no live-file dependency.
  (let [turn {:record {:turn_id "claude-3-turn-5"
                       :created_at "2026-10-04T14:46:23Z"
                       :agent_id "claude-3"
                       :session_id "49d366f7-dd42-4437-8b80-72ce9baf2e39"
                       :source_text "25 on 32 is how we roll"}
              :record-id "turn-5JBr6g"
              :reading {:sentences [{:id "s1"
                                     :fragments [{:start 0 :end 23
                                                  :text "25 on 32 is how we roll"
                                                  :intent "agree"
                                                  :target "the '25 on 32' configuration or practice stated in the seat"}]}]}
              :reply "" :commits []}
        acts (ta/session-acts [turn])]
    (is (= [:approve] (mapv :kind acts)))
    (is (map? (ta/turn-ports acts "claude-3-turn-5" "turn-5JBr6g")))))

(defn- synthetic-turn
  [fragments reply]
  {:record {:turn_id "agent-turn-1" :created_at "2026-10-11T04:00:00Z"
            :agent_id "agent" :session_id "session" :source_text "operator"}
   :reading {:sentences [{:id "s1" :fragments fragments}]}
   :reply reply
   :commits []})

(deftest session-acts-carry-port-and-standing-declarations
  (let [turn (synthetic-turn [{:intent "constrain" :text "Keep this rule."}
                              {:intent "ask-action" :text "Please do this."}
                              {:intent "propose" :text "We should do this."}]
                             "")
        acts (ta/session-acts [turn])
        by-kind (into {} (map (juxt :kind identity) acts))]
    (is (every? #(and (contains? % :port?) (contains? % :standing?)) acts))
    (is (= [false true] ((juxt :port? :standing?) (by-kind :constrain))))
    (is (= [true false] ((juxt :port? :standing?) (by-kind :ask-action))))
    (is (= [true true] ((juxt :port? :standing?) (by-kind :propose))))))

(deftest turn-ports-reports-standing-lifecycle
  (let [acts (ta/session-acts
              [(synthetic-turn [{:intent "constrain" :text "Keep this rule."}
                                {:intent "propose" :text "Adopt this change."}]
                               "")])
        by-kind (into {} (map (juxt :kind identity) acts))
        constrain (:id (by-kind :constrain))
        propose (:id (by-kind :propose))
        ports (ta/turn-ports acts "agent-turn-1")]
    (testing "a constraint is in force without opening a port"
      (is (some #{constrain} (:in-force ports)))
      (is (not (some #{constrain} (map :act (:still-open ports))))))
    (testing "an unapplied proposal is promulgated but not in force"
      (is (some #{propose} (:promulgated ports)))
      (is (not (some #{propose} (:in-force ports)))))))

(deftest a-carried-out-proposal-becomes-in-force
  (let [proposal (assoc (synthetic-turn [{:intent "propose" :text "Adopt this change."}] "")
                        :record-id "turn-proposal")
        approval (-> (synthetic-turn [{:intent "approve" :text "Approved."}] "")
                     (assoc :record-id "turn-approval")
                     (assoc-in [:record :turn_id] "agent-turn-2")
                     (assoc-in [:record :created_at] "2026-10-11T04:01:00Z")
                     (assoc :commits [{:repo "r" :sha "abc1234" :subject "apply"}]))
        base (ta/session-acts [proposal approval])
        proposal-id "agent-turn-1-f-s1-0"
        acts (mapv #(if (= :commit (:kind %)) (assoc % :carries-out proposal-id) %) base)
        ports (ta/turn-ports acts "agent-turn-2" "turn-approval")]
    (is (some #(= :approve (:kind %)) acts))
    (is (= proposal-id (:carries-out (some #(when (= :commit (:kind %)) %) acts))))
    (is (some #{proposal-id} (:in-force ports)))))

(deftest accepting-an-option-creates-an-obligation
  (let [offer (-> (synthetic-turn [] "🈸 Choose one:\n1. First\n2. Second")
                  (assoc :record-id "turn-offer")
                  (assoc-in [:record :turn_id] "agent-turn-offer"))
        accept (-> (synthetic-turn [{:intent "approve" :text "yes 1"}] "")
                   (assoc :record-id "turn-accept")
                   (assoc-in [:record :turn_id] "agent-turn-accept")
                   (assoc-in [:record :created_at] "2026-10-11T04:01:00Z"))
        acts (ta/session-acts [offer accept])
        accept-id (:id (some #(when (= :accept (:kind %)) %) acts))
        ports (ta/turn-ports acts "agent-turn-accept" "turn-accept")]
    (is (= [{:debtor "agent" :creditor "operator" :source accept-id}]
           (:obligations ports)))))

(deftest reused-turn-ids-get-record-qualified-act-ids
  (let [first-turn (assoc (synthetic-turn [{:intent "clarify" :text "First?"}] "")
                          :record-id "turn-first")
        second-turn (-> (synthetic-turn [{:intent "constrain" :text "Keep it."}] "")
                        (assoc :record-id "turn-second")
                        (assoc-in [:record :created_at] "2026-10-11T04:01:00Z"))
        acts (ta/session-acts [first-turn second-turn])
        ids (mapv :id acts)
        ports (ta/turn-ports acts "agent-turn-1" "turn-second")]
    (is (= ["agent-turn-1-f-s1-0"
            "agent-turn-1@turn-second-f-s1-0"]
           ids))
    (is (= (count ids) (count (distinct ids))))
    (is (= #{"turn-first" "turn-second"} (set (map :record acts))))
    (is (map? ports) "the second occurrence resolves by durable record id")
    (testing "the older clarify remains a port; the later constraint is only a standing"
      (is (= #{"agent-turn-1-f-s1-0"}
             (set (map :act (:still-open ports))))))))

(deftest distinct-turn-ids-preserve-the-established-act-ids
  (is (= ["claude-17-turn-391-f-s1-0"
          "claude-17-turn-391-f-s2-0"
          "claude-17-turn-391-r-1"
          "claude-17-turn-391-r-2"
          "claude-17-turn-391-r-3"
          "claude-17-turn-391-c-1ee5fea7"
          "claude-17-turn-392-f-s1-0"
          "claude-17-turn-392-r-1"
          "claude-17-turn-392-r-2"
          "claude-17-turn-392-r-3"
          "claude-17-turn-392-r-4"
          "claude-17-turn-393-f-s1-0"
          "claude-17-turn-393-r-1"
          "claude-17-turn-393-r-2"
          "claude-17-turn-393-r-3"
          "claude-17-turn-393-c-d9d30ead"
          "claude-17-turn-394-f-s1-0"
          "claude-17-turn-394-r-1"
          "claude-17-turn-394-r-2"
          "claude-17-turn-394-r-3"
          "claude-17-turn-394-r-4"]
         (mapv :id (ta/session-acts (fixture-turns))))))

(deftest verify-opens-a-port-only-when-the-operator-authored-it
  (testing "an agent's marked verification is a report, not a new request"
    (let [acts (ta/session-acts [(synthetic-turn [] "㊬ checked the result.")])
          verify (first acts)
          ports (ta/turn-ports acts "agent-turn-1")]
      (is (= :verify (:kind verify)))
      (is (false? (:port? verify)))
      (is (not (some #{(:id verify)} (map :act (:still-open ports)))))))
  (testing "an operator verify fragment still asks for a check"
    (let [acts (ta/session-acts
                [(synthetic-turn [{:intent "verify" :text "Check the result."}] "")])
          verify (first acts)
          ports (ta/turn-ports acts "agent-turn-1")]
      (is (true? (:port? verify)))
      (is (some #{(:id verify)} (map :act (:still-open ports)))))))

(deftest agent-verify-still-answers-an-operator-port
  (let [acts (ta/session-acts
              [(synthetic-turn
                [{:intent "report-problem" :text "The result differs."}]
                "㊬ (result comparison) The outputs now match.")])
        ports (ta/turn-ports acts "agent-turn-1")
        verify (first (filter #(= :verify (:kind %)) acts))]
    (is (false? (:port? verify)))
    (is (= [{:answer "agent-turn-1-r-0"
             :opener "agent-turn-1-f-s1-0"
             :rule :sole-port
             :effect :closes}]
           (:inferred ports)))
    (is (= ["agent-turn-1-f-s1-0"] (:closed-this-turn ports)))
    (is (empty? (:still-open ports)))))

(deftest agent-verify-still-closes-a-bell-port
  (let [record {:turn_id "agent-turn-bell" :origin "agent" :caller "caller"
                :agent_id "agent" :session_id "session"
                :created_at "2026-10-11T04:00:00Z"
                :source_text "Please verify the result."}
        acts (ta/turn->acts record {} "㊬ result verified." [])
        ports (ta/turn-ports acts "agent-turn-bell")
        verify (first (filter #(= :verify (:kind %)) acts))]
    (is (false? (:port? verify)))
    (is (= "agent-turn-bell-b-0" (:target verify)))
    (is (= ["agent-turn-bell-b-0"] (:closed-this-turn ports)))
    (is (empty? (:still-open ports)))))

(deftest sole-operator-port-infers-table-typed-reply-links
  (let [clarify {:intent "clarify" :text "Is that clarifying?"}
        explain "㊢ (where we are) Yes, that explains it."
        one (ta/session-acts [(synthetic-turn [clarify] explain)])
        one-ports (ta/turn-ports one "agent-turn-1")]
    (is (= [{:answer "agent-turn-1-r-0"
             :opener "agent-turn-1-f-s1-0"
             :rule :sole-port
             :effect :closes}]
           (:inferred one-ports)))
    (is (= ["agent-turn-1-f-s1-0"] (:closed-this-turn one-ports)))
    (testing "two opening fragments are ambiguous"
      (let [acts (ta/session-acts [(synthetic-turn
                                    [clarify {:intent "ask-action" :text "Do it?"}]
                                    explain)])]
        (is (empty? (:inferred (ta/turn-ports acts "agent-turn-1"))))))
    (testing "a quoted bracket creates an explicit target, so it is not inferred"
      (let [reply "㊢ (\"Is that clarifying?\") Yes."
            acts (ta/session-acts [(synthetic-turn [clarify] reply)])
            reply-act (first (filter #(= "agent-turn-1-r-0" (:id %)) acts))]
        (is (= "agent-turn-1-f-s1-0" (:target reply-act)))
        (is (empty? (:inferred (ta/turn-ports acts "agent-turn-1"))))))))

(deftest a-later-reply-time-still-closes-a-port-in-its-turn
  (let [turn (assoc-in (synthetic-turn [{:intent "clarify" :text "Is that clear?"}]
                                        "㊢ (clarification) Yes.")
                       [:record :reply_at] "2026-10-11T04:01:00Z")
        acts (ta/session-acts [turn])
        ports (ta/turn-ports acts "agent-turn-1")]
    (is (= "2026-10-11T04:00:00Z" (:at (first acts))))
    (is (= "2026-10-11T04:01:00Z" (:at (second acts))))
    (is (= ["agent-turn-1-f-s1-0"] (:closed-this-turn ports)))))

(deftest session-acts-acceptance-and-carry-out
  (let [acts (ta/session-acts (fixture-turns))
        by-id (into {} (map (juxt :id identity) acts))
        offer (first (filter #(= :offer (:kind %)) acts))
        offer-id (:id offer)]
    (testing "turns are ordered by created_at"
      (is (= turn-ids (distinct (map :turn acts)))))
    (testing "Joe's approve in 393 became an :accept targeting the offer"
      (let [accept (first (filter #(= :accept (:kind %)) acts))]
        (is (= "claude-17-turn-393" (:turn accept)))
        (is (= offer-id (:target accept)))
        (is (= 1 (:option accept)))))
    (testing "the commit in 393 carries the accepted offer out"
      (is (= offer-id (:carries-out (by-id "claude-17-turn-393-c-d9d30ead")))))
    (testing "391's commit, before any acceptance, carries nothing out"
      (is (nil? (:carries-out (by-id "claude-17-turn-391-c-1ee5fea7")))))
    (testing "the kernel closes the offer in turn 393"
      (let [ports (ta/turn-ports acts "claude-17-turn-393")]
        (is (some #{offer-id} (:closed-this-turn ports)))))
    (testing "the unanswered 🈸 ask-actions are still open at the end"
      (let [ports (ta/turn-ports acts "claude-17-turn-394")
            open (set (map :act (:still-open ports)))]
        (is (contains? open "claude-17-turn-391-r-3")
            "turn 391's \"shall I read how P11's records get written\"")
        (is (some (fn [{:keys [act kind]}]
                    (and (= "claude-17-turn-394" (subs act 0 (count "claude-17-turn-394")))
                         (= :ask-action kind)))
                  (:still-open ports))
            "turn 394's \"shall I do 1 now and look into 2 afterwards\"")))
    (testing "still-open entries carry act, kind and since"
      (let [ports (ta/turn-ports acts "claude-17-turn-394")]
        (is (every? #(and (:act %) (:kind %) (:since %)) (:still-open ports)))))))

;; ---------------------------------------------------------------------------
;; Stored pointers (:reply_to)
;;
;; turn-ArDfbO and turn-xm9Otx are claude-17 turns 27-28 of the same
;; session (2026-10-04T02:34/02:48Z), copied unmodified from the live store
;; with turn 27's reply from evidence emacs-06125058b144b04aa089afd28febd38a.
;; Turn 28 opens "㊟: So it should go into futon1b"; the turn service stored
;; a :reply_to naming turn 27's ㊟ paragraph (rule mark-match). That
;; paragraph is a qualify, which opens no port, so this pair pins the link,
;; not a closure.

(defn- pointer-session []
  [(fixture-turn "turn-ArDfbO")
   {:record (read-json "turn-xm9Otx.json")
    :reading (read-json "turn-xm9Otx.json.analysis.json")
    :reply ""}])

(deftest a-stored-pointer-links-the-paragraph-it-names
  (let [acts (ta/session-acts (pointer-session))
        linked (filter #(= "claude-17-turn-27-r-2" (:target %)) acts)]
    (is (= {:linked 1 :unlinked 0} (:pointers (meta acts))))
    (is (seq linked))
    (is (every? #(and (= "operator" (:author %)) (= "claude-17-turn-28" (:turn %))) linked)
        "only the operator's fragments in the pointer paragraph")
    (is (not-any? #(re-find #"小象" (:text % "")) linked)
        "fragments of the later ㊭ paragraph are not linked")
    (is (some #{["claude-17-turn-27-r-2"]} (map (comp vec rest) (lx/explicit-answers acts)))
        "the kernel sees an explicit answer")))

(deftest a-stored-pointer-closes-an-open-port
  (testing "turn 392 with the pointer the 1a resolver gives for its text
            (constructed in memory; the fixture predates the writer)"
    (let [[t391 t392 & more] (fixture-turns)
          stored (futon3c.xiang.reply-target/resolve-targets
                  (get-in t392 [:record :source_text])
                  [{:turn-id "stream-id" :origin "operator" :text (:reply t391)}])
          turns (into [t391 (assoc-in t392 [:record :reply_to] stored)] more)
          acts (ta/session-acts turns)]
      (is (= {:linked 1 :unlinked 0} (:pointers (meta acts))))
      (is (some #{"claude-17-turn-391-r-3"}
                (:closed-this-turn (ta/turn-ports acts "claude-17-turn-392")))))))

(deftest stored-pointers-that-link-nothing
  (testing "missing reply_to: 391's question stays open at 392"
    (let [acts (ta/session-acts (fixture-turns))]
      (is (= {:linked 0 :unlinked 0} (:pointers (meta acts))))
      (is (some #{"claude-17-turn-391-r-3"}
                (map :act (:still-open (ta/turn-ports acts "claude-17-turn-392")))))))
  (testing "empty :replies"
    (let [[a b] (pointer-session)
          acts (ta/session-acts [a (assoc-in b [:record :reply_to :replies] [])])]
      (is (= {:linked 0 :unlinked 0} (:pointers (meta acts))))
      (is (not-any? #(= "claude-17-turn-27-r-2" (:target %)) acts))))
  (testing "a reply naming a turn outside the session"
    (let [acts (ta/session-acts [(second (pointer-session))])]
      (is (= {:linked 0 :unlinked 1} (:pointers (meta acts))))
      (is (not-any? :target acts))))
  (testing "a stored fallback (rule newest) is not a link"
    (let [[a b] (pointer-session)
          acts (ta/session-acts [a (assoc-in b [:record :reply_to :replies 0 :rule] "newest")])]
      (is (= {:linked 0 :unlinked 1} (:pointers (meta acts)))))))

(deftest a-pointer-on-an-accepting-paragraph-keeps-the-agreement
  (testing "turn 393 (\"1\") accepts turn 392's offer; a stored pointer at
            that same offer (constructed in memory) leaves the acceptance
            and the obligation it makes as they were"
    (let [turns (fixture-turns)
          offer "claude-17-turn-392-r-4"
          [mark text] (some (fn [[idx {:keys [mark text]}]]
                              (when (= 4 idx) [mark text]))
                            (map-indexed vector (futon3c.xiang.turn-record/reply-marks (:reply (turns 1)))))
          pointed (assoc-in turns [2 :record :reply_to]
                            {:replies [{:index 0 :mark mark :rule "mark-match"
                                        :paragraph (futon3c.xiang.reply-target/excerpt text)}]})
          accept-target (fn [acts]
                          (some #(when (and (= "claude-17-turn-393" (:turn %)) (= :accept (:kind %)))
                                   (:target %))
                                acts))
          before (ta/session-acts turns)
          after (ta/session-acts pointed)]
      (is (= {:linked 1 :unlinked 0} (:pointers (meta after))))
      (is (= offer (accept-target before) (accept-target after)))
      (is (= [{:debtor "claude-17" :creditor "operator" :source "claude-17-turn-393-f-s1-0"}]
             (:obligations (ta/turn-ports before "claude-17-turn-393"))
             (:obligations (ta/turn-ports after "claude-17-turn-393")))))))

;; turn-uJNPcf and turn-WdLaYK are claude-17 turns 42-43 of the same
;; session (2026-10-04T05:51/05:56Z), copied unmodified; turn 42's reply is
;; evidence emacs-0b3b74bca37997e6f56b4b4357a62c5d. Turn 43 opens "🈯 (no
;; requisition line): …"; its stored :replies are empty (it predates the
;; bracket form), so the pointer is supplied in memory from the resolver.

(deftest a-bracket-pointer-joins-on-the-agent-paragraph-mark
  (let [t42 (fixture-turn "turn-uJNPcf")
        t43 {:record (read-json "turn-WdLaYK.json")
             :reading (read-json "turn-WdLaYK.json.analysis.json")
             :reply ""}
        bracket (->> (futon3c.xiang.reply-target/resolve-targets
                      (get-in t43 [:record :source_text])
                      [{:turn-id "stream-id" :origin "operator" :text (:reply t42)}])
                     :replies (filter :bracket) vec)
        acts (ta/session-acts [t42 (assoc-in t43 [:record :reply_to :replies] bracket)])]
    (is (= ["🈯" "㊟"] ((juxt :mark :paragraph-mark) (first bracket))))
    (is (= {:linked 1 :unlinked 0} (:pointers (meta acts))))
    (is (some #(= "claude-17-turn-42-r-2" (:target %)) acts)
        "the ㊟ paragraph, joined on its own mark, not the operator's 🈯")))

;; ---------------------------------------------------------------------------
;; Fragments assigned to pointers by position (1d)

(deftest two-pointers-in-one-paragraph-are-assigned-by-position
  (testing "turn 43 with both of its pointers, as the resolver gives them:
            the 🈯 bracket pointer at codepoint 0 and the inline 🈸 at 160
            (161 as a Java string index, after the 🈯 surrogate pair)"
    (let [t42 (fixture-turn "turn-uJNPcf")
          t43 {:record (read-json "turn-WdLaYK.json")
               :reading (read-json "turn-WdLaYK.json.analysis.json")
               :reply ""}
          stored (futon3c.xiang.reply-target/resolve-targets
                  (get-in t43 [:record :source_text])
                  [{:turn-id "stream-id" :origin "operator" :text (:reply t42)}])
          acts (ta/session-acts [t42 (assoc-in t43 [:record :reply_to] stored)])
          by-start (into (sorted-map)
                         (for [a acts :when (= "claude-17-turn-43" (:turn a))]
                           [(:start a) (:target a)]))]
      (is (= [0 160] (map :offset (:replies stored))))
      (is (= {:linked 2 :unlinked 0} (:pointers (meta acts))))
      (is (= {0 "claude-17-turn-42-r-2"
              160 "claude-17-turn-42-r-4" 247 "claude-17-turn-42-r-4" 280 "claude-17-turn-42-r-4"}
             by-start)
          "the clarify before the 🈸 answers the ㊟; the rest answer the 🈸"))))

(deftest a-short-fragment-of-a-later-paragraph-is-not-linked
  (testing "\"yes\" in paragraph 2 also occurs in the pointer paragraph 1;
            by text it would take paragraph 1's link, by position it does not"
    (let [asked {:record {:turn_id "t-1" :created_at "2026-10-04T10:00:00Z" :agent_id "a"
                          :session_id "s" :source_text "start"}
                 :reading {:sentences []}
                 :reply "🈸 (next) Shall I do X?"}
          src "🈸: yes, do it\n\nyes"
          answer {:record {:turn_id "t-2" :created_at "2026-10-04T10:01:00Z" :agent_id "a"
                           :session_id "s" :source_text src
                           :reply_to (futon3c.xiang.reply-target/resolve-targets
                                      src [{:turn-id "x" :origin "operator" :text "🈸 (next) Shall I do X?"}])}
                  :reading {:sentences [{:id "s1" :fragments [{:intent "qualify" :text "🈸: yes, do it" :start 0 :end 13}]}
                                        {:id "s2" :fragments [{:intent "qualify" :text "yes" :start 15 :end 18}]}]}
                  :reply ""}
          acts (ta/session-acts [asked answer])
          target-of (into {} (map (juxt :id :target)) acts)]
      (is (= "t-1-r-0" (target-of "t-2-f-s1-0")))
      (is (nil? (target-of "t-2-f-s2-0"))))))

(deftest a-fragment-after-an-unlinked-pointer-is-not-linked
  (testing "turn 43 again, but its second pointer (the inline 🈸 at 160)
            resolved to nothing, as a stored :newest fallback: the fragments
            after it answer that pointer, so they link nothing; they must
            not fall back to the 🈯 pointer before it"
    (let [t42 (fixture-turn "turn-uJNPcf")
          t43 {:record (read-json "turn-WdLaYK.json")
               :reading (read-json "turn-WdLaYK.json.analysis.json")
               :reply ""}
          stored (-> (futon3c.xiang.reply-target/resolve-targets
                      (get-in t43 [:record :source_text])
                      [{:turn-id "stream-id" :origin "operator" :text (:reply t42)}])
                     (assoc-in [:replies 1 :rule] :newest))
          acts (ta/session-acts [t42 (assoc-in t43 [:record :reply_to] stored)])
          by-start (into (sorted-map)
                         (for [a acts :when (= "claude-17-turn-43" (:turn a))]
                           [(:start a) (:target a)]))]
      (is (= {:linked 1 :unlinked 1} (:pointers (meta acts))))
      (is (= {0 "claude-17-turn-42-r-2" 160 nil 247 nil 280 nil} by-start)))))

;; ---------------------------------------------------------------------------
;; The pointer decides what an approve accepts (1e)
;;
;; Constructed: the live store (2026-10-04) holds no operator record whose
;; stored pointer names an offer. Turn t-1's reply offers Q (numbered
;; options); turn t-2's reply offers P, the preceding offer; turn t-3 is
;; the operator's "🈸: yes 1" with a stored pointer, and a commit.

(defn- offer-session [{:keys [pointer-at t2-reply t3-commits]}]
  (let [t1-reply "🈸 (Q) Shall I do one of these?\n1. Build the index\n2. Leave it"
        t2-reply (or t2-reply "🈸 (P) Shall I take one of these instead?\n1. Write the note\n2. Skip it")
        turn (fn [id at src reply & [extra]]
               {:record (merge {:turn_id id :created_at at :agent_id "a" :session_id "s"
                                :source_text src}
                               extra)
                :reading {:sentences [{:id "s1" :fragments [{:intent "approve" :text src
                                                             :start 0 :end (count src)}]}]}
                :reply reply
                :commits []})
        t3-src "🈸: yes 1"
        stored (futon3c.xiang.reply-target/resolve-targets
                t3-src [{:turn-id "x" :origin "operator" :text (pointer-at t1-reply t2-reply)}])]
    [(assoc-in (turn "t-1" "2026-10-04T10:00:00Z" "start" t1-reply) [:reading :sentences] [])
     (assoc-in (turn "t-2" "2026-10-04T10:01:00Z" "go on" t2-reply) [:reading :sentences] [])
     (assoc (turn "t-3" "2026-10-04T10:02:00Z" t3-src "Done."
                  {:reply_to stored})
            :commits (or t3-commits []))]))

(defn- accept-of [acts turn]
  (some #(when (and (= turn (:turn %)) (= :accept (:kind %))) %) acts))

(deftest a-pointer-at-an-older-offer-accepts-it
  (let [acts (ta/session-acts (offer-session {:pointer-at (fn [t1 _] t1)
                                              :t3-commits [{:repo "r" :sha "abc1234" :subject "build"}]}))
        accept (accept-of acts "t-3")
        ports (ta/turn-ports acts "t-3")]
    (is (= ["t-1-r-0" 1] ((juxt :target :option) accept)) "Q, not the preceding P (t-2-r-0)")
    (is (= [{:debtor "a" :creditor "operator" :source (:id accept)}] (:obligations ports))
        "the kernel finds the agreement on Q")
    (is (some #{"t-2-r-0"} (map :act (:still-open ports))) "P is still open")
    (is (= "t-1-r-0" (:carries-out (some #(when (= :commit (:kind %)) %) acts)))
        "the commit in that turn carries out Q")))

(deftest a-pointer-at-a-non-offer-answers-it-instead-of-accepting
  (testing "the pointer names t-2's ㊟ qualify paragraph, which is no offer:
            the approval answers the ㊟ and P is not accepted (reversed
            after the 2026-10-04 demo; see the-demo-pointer-at-a-question…)"
    (let [t2 (str "㊟ (a caveat) The index is stale.\n\n"
                  "🈸 (P) Shall I rebuild it?\n1. Now\n2. Later")
          ts (-> (offer-session {:pointer-at (fn [_ t2] t2) :t2-reply t2})
                 (assoc-in [2 :record :source_text] "㊟: yes 1")
                 (assoc-in [2 :reading :sentences 0 :fragments 0 :text] "㊟: yes 1")
                 (assoc-in [2 :record :reply_to]
                           (futon3c.xiang.reply-target/resolve-targets
                            "㊟: yes 1" [{:turn-id "x" :origin "operator" :text t2}])))
          acts (ta/session-acts ts)]
      (is (= {:linked 1 :unlinked 0} (:pointers (meta acts))))
      (is (nil? (accept-of acts "t-3")))
      (is (= "t-2-r-0" (:target (some #(when (= "t-3" (:turn %)) %) acts)))))))

(deftest a-pointer-at-an-offer-makes-an-approve-an-acceptance
  (testing "no preceding offer: t-2's reply offers nothing"
    (let [acts (ta/session-acts (offer-session {:pointer-at (fn [t1 _] t1)
                                                :t2-reply "㊢ (done) Nothing more to offer."}))]
      (is (= "t-1-r-0" (:target (accept-of acts "t-3")))))))

(deftest a-pointer-at-a-withdrawn-offer-accepts-nothing
  (testing "in t-2 the operator withdrew Q with a pointer (\"🈸: drop that\");
            t-3's pointer at Q accepts neither Q nor P"
    (let [t1 "🈸 (Q) Shall I do one of these?\n1. Build the index\n2. Leave it"
          ts (-> (offer-session {:pointer-at (fn [t1 _] t1)})
                 (assoc-in [1 :record :source_text] "🈸: drop that")
                 (assoc-in [1 :record :reply_to]
                           (futon3c.xiang.reply-target/resolve-targets
                            "🈸: drop that" [{:turn-id "x" :origin "operator" :text t1}]))
                 (assoc-in [1 :reading :sentences]
                           [{:id "s1" :fragments [{:intent "withdraw" :text "🈸: drop that" :start 0 :end 13}]}]))
          acts (ta/session-acts ts)]
      (is (= "t-1-r-0" (:target (some #(when (= :withdraw (:kind %)) %) acts)))
          "the withdrawal targets Q through its own pointer")
      (is (nil? (accept-of acts "t-3")) "neither the withdrawn Q nor P"))))

;; ---------------------------------------------------------------------------
;; The demo session (claude-5 turns 1-3, 2026-10-04T21:48-21:50Z), copied
;; unmodified; replies from evidence emacs-a38f2f58…, emacs-d6e04831…,
;; emacs-e9d51e6a…. Turn 1 asks for a 🈯 question and a 🈸 offer; turn 2
;; answers both with pointers ("🈯: yes, call it elephant.txt.  🈸: yes 1,
;; and do it…"); turn 3 asks for a 🈸 question left unanswered. Turn 1's
;; record was stored under the placeholder session "claude-5 (awaiting
;; session)"; the turn service now replaces it at reply end, so the tests
;; give turn 1 the session its later turns have.

(defn- demo-session []
  (let [sid "b52510f9-275c-44e1-a74f-243df3750115"]
    (mapv (fn [b] (-> (fixture-turn b)
                      (assoc-in [:record :session_id] sid)
                      (assoc :commits [])))
          ["turn-RHQbI4" "turn-v2AHXA" "turn-O8L7or"])))

(deftest the-demo-pointer-at-a-question-answers-the-question
  (let [acts (ta/session-acts (demo-session))
        by-id (into {} (map (juxt :id identity)) acts)
        ports (ta/turn-ports acts "claude-5-turn-2")]
    (is (= [:approve "claude-5-turn-1-r-0"]
           ((juxt :kind :target) (by-id "claude-5-turn-2-f-s1-0")))
        "🈯: yes … answers the 🈯 question, not the offer beside it")
    (is (= [:accept "claude-5-turn-1-r-1" 1]
           ((juxt :kind :target :option) (by-id "claude-5-turn-2-f-s2-0"))))
    (is (= 1 (count (filter #(= :accept (:kind %)) acts))) "one acceptance, not two")
    ;; f-s2-1 ("do it in a new git repo") was asked and reported in turn 2
    ;; itself; a port opened and closed within the turn counts (W1 review).
    (is (= #{"claude-5-turn-1-r-0" "claude-5-turn-1-r-1" "claude-5-turn-2-f-s2-1"}
           (set (:closed-this-turn ports))))
    (is (= [{:debtor "claude-5" :creditor "operator" :source "claude-5-turn-2-f-s2-0"}]
           (:obligations ports)))))

(deftest the-demo-quoted-brackets-answer-the-operator
  (let [acts (ta/session-acts (demo-session))
        by-id (into {} (map (juxt :id identity)) acts)
        open-at (fn [t] (set (map :act (:still-open (ta/turn-ports acts t)))))]
    (is (= "claude-5-turn-2-f-s2-1" (:target (by-id "claude-5-turn-2-r-0")))
        "㊢ (\"do it in a new git repo at /tmp/xiang-demo, with a commit\") answers that request")
    (is (not (contains? (open-at "claude-5-turn-2") "claude-5-turn-2-f-s2-1")))
    (is (= "claude-5-turn-1-f-s2-0" (:target (by-id "claude-5-turn-1-r-0")))
        "the 🈯 bracket quotes \"called elephant.txt\" from the request for questions")
    (is (not (contains? (open-at "claude-5-turn-1") "claude-5-turn-1-f-s2-0")))
    (testing "the control: the 🈸 question of turn 3 stays open"
      (is (contains? (open-at "claude-5-turn-3") "claude-5-turn-3-r-0")))))

(deftest quoted-targets-reads-only-quotes-in-the-leading-bracket
  (is (= ["do it in a new git repo"] (ta/quoted-targets "(\"do it in a new git repo\") Done.")))
  (is (= ["the labels line up"] (ta/quoted-targets "(“the labels line up”) They do")))
  (is (= [] (ta/quoted-targets "(\"yes\") too short")))
  (is (nil? (ta/quoted-targets "No bracket, but \"a quoted phrase here\".")))
  (is (= [] (ta/quoted-targets "(order of work) 1. \"a quoted phrase here\""))))

(deftest help-mark-paragraphs-declare-request-help-acts
  (let [operator-record {:origin "operator" :agent_id "claude-1" :session_id "s"
                         :turn_id "t-op" :created_at "2027-01-02T00:00:00Z"
                         :source_text "ordinary paragraph\n\n㊡ (missing pattern) nothing offered is about bug triage\nanother line of the same paragraph"}
        agent-record {:origin "agent" :agent_id "claude-2" :session_id "s"
                      :turn_id "t-ag" :created_at "2027-01-02T00:00:00Z"
                      :reply_at "2027-01-02T00:01:00Z"}
        no-reading {:sentences []}]
    (testing "an operator paragraph opening with ㊡ is a declared request-help act"
      (let [acts (ta/turn->acts operator-record no-reading "" [])
            help (filter #(= :request-help (:kind %)) acts)]
        (is (= 1 (count help)))
        (is (= "t-op-o-0" (:id (first help))) "operator help-act namespace")
        (is (= "operator" (:author (first help))))
        (is (= "㊡" (:mark (first help))))
        (is (= "claude-1" (:to (first help))))))
    (testing "an agent reply paragraph opening with ㊡ is a request-help act"
      (let [acts (ta/turn->acts agent-record no-reading
                                "㊡ (missing pattern) please source a bug-triage pattern" [])
            help (filter #(= :request-help (:kind %)) acts)]
        (is (= 1 (count help)))
        (is (= "claude-2" (:author (first help))))
        (is (= "㊡" (:mark (first help))))))
    (testing "other marks on operator text are still read from content only"
      (let [acts (ta/turn->acts (assoc operator-record
                                       :source_text "㊭ we could try this")
                                no-reading "" [])]
        (is (empty? (filter #(= :propose (:kind %)) acts))
            "no declared act without the labeller's reading")))
    (testing "request-help is a creating kind in the kernel"
      (is (= :creates (lx/kinds :request-help))))))
