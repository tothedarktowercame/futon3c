(ns futon3c.xiang.turn-acts
  "Settled 象 turns plus marked agent replies, as P24 acts.

   E-agency-work-orders' heads-up display needs the kernel
   (futon3c.logic.xiang) to answer, for one turn: which ports closed in it
   and which are still open. The kernel speaks in acts; this namespace is
   the pure adapter from the settled record, its reading, the agent's
   marked reply and the happened note's commits to the act maps
   `futon3c.logic.xiang/facts` accepts.

   Sources of acts, per turn:
   - the operator's turn: one act per reading fragment whose intent has a
     kernel kind (an intent with no kind is skipped and counted, never
     invented);
   - the agent's reply: one act per paragraph carrying a proforma mark
     (futon3c.xiang.turn-record/reply-marks), the mark declaring the kind.
     🈸 is :offer when the paragraph enumerates numbered options, else
     :ask-action;
   - the happened note's commits: one :commit act each;
   - the operator's own ㊡ paragraphs: declared, one :request-help act each
     (R4b-1). Every other operator mark is read from content by the
     labeller; ㊡ alone is declared so a helpdesk request never depends
     on the reading lottery.

   Links are stated only from explicit evidence: an approve fragment in
   the operator's turn becomes an :accept targeting the offer in the
   previous turn's reply (session-acts threads that context; turn->acts
   alone cannot see it, and leaves approve as :approve); a commit in a
   turn that accepted an offer, or in the turn right after the
   acceptance, carries that offer out; and an operator paragraph whose
   stored pointer (the record's :reply_to, written by the turn service)
   names an earlier reply paragraph of the session answers it. Everything
   inferred beyond that is left to the kernel's flow/posterior.

   Act ids are stable: <turn_id>-f-<sentence>-<n> for fragments,
   <turn_id>-r-<n> for reply paragraphs, <turn_id>-c-<sha> for commits."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [futon3c.logic.xiang :as lx]
            [futon3c.xiang.reply-target :as reply-target]
            [futon3c.xiang.turn-record :as turn-record]))

;; ---------------------------------------------------------------------------
;; Intent -> kind

(def rules-version
  "Version of the persisted act/port interpretation rules. Bump by hand on
   every change to linking, the kind tables, or the adjacency table."
  "2026-10-11.3")

(def intent-kinds
  "The reading/mark intents that name a kernel act kind, as keywords.
   Intents absent here (gist, unresolved, anything a reading invents) have
   no kind: the acts are skipped and counted."
  (into {} (keep (fn [[k _]] [(name k) k]) lx/kinds)))

(def intent-aliases
  "Reading intents whose names differ from the kernel kind they express."
  {"agree" :approve
   "challenge" :disagree})

(defn- intent-kind
  "The kernel kind for a reading intent string, or nil."
  [intent]
  (let [intent (some-> intent str/trim)]
    (or (get intent-aliases intent)
        (get intent-kinds intent))))

(defn- stamp-act
  "Carry the kind tables' two independent relations on ACT."
  [{:keys [kind author] :as act}]
  (assoc act
         :port? (and (contains? lx/port-kinds kind)
                     (not (and (= :verify kind) (not= "operator" author))))
         :standing? (= :creates (lx/kinds kind))))

;; ---------------------------------------------------------------------------
;; Offers and options

(defn- option-numbers
  "The option numbers a 🈸 paragraph states: a numbered list, or \"yes N\"
   spellings, in first-mentioned order."
  [text]
  (distinct (map #(Long/parseLong %)
                 (concat (map second (re-seq #"(?m)^\s*(\d+)\." text))
                         (map second (re-seq #"(?i)\byes\s+(\d+)\b" text))))))

(defn- mark-kind
  "The kernel kind a proforma mark's paragraph declares, or nil when the
   mark is annotator-only (gist, unresolved). 🈸 is :offer when the
   paragraph states options, else :ask-action."
  [intent text]
  (if (= intent "ask-action")
    (if (seq (option-numbers text)) :offer :ask-action)
    (intent-kind intent)))

;; ---------------------------------------------------------------------------
;; Happened-note commits

(defn happened-commits
  "The commits of a happened note's \"Commits during the turn\" section:
   [{:repo :sha :subject}], [] when the section says (none) or is absent."
  [happened-summary]
  (let [s (str (or happened-summary ""))]
    (if-let [section (second (str/split s #"Commits during the turn[^\n]*:\n" 2))]
      (vec (keep (fn [line]
                   (when-let [[_ repo sha subject] (re-matches #"- (\S+) ([0-9a-f]{7,40}) (.+)" (str/trim line))]
                     {:repo repo :sha sha :subject subject}))
                 (str/split-lines section)))
      [])))

;; ---------------------------------------------------------------------------
;; Turn -> acts

(defn- fragment-acts
  "One act per reading fragment with a kernel kind. Returns
   {:acts .. :skipped n} — fragments whose intent has no kind are skipped
   and counted, never invented."
  [record reading base]
  (let [turn-id (:turn_id record)
        at (:created_at record)
        seat {:agent (:agent_id record) :session (:session_id record)}]
    (reduce (fn [acc [sid idx {:keys [intent] :as frag}]]
              (if-let [kind (intent-kind intent)]
                (update acc :acts conj
                        (cond-> {:id (str base "-f-" sid "-" idx)
                                 :kind kind
                                 :author "operator"
                                 :at at
                                 :to (:agent_id record)
                                 :agent (:agent seat) :session (:session seat)
                                 :turn turn-id
                                 :text (:text frag)}
                          (:target frag) (assoc :about (:target frag))
                          (int? (:start frag)) (assoc :start (:start frag) :end (:end frag))))
                (update acc :skipped inc)))
            {:acts [] :skipped 0}
            (mapcat (fn [sentence]
                      (map-indexed (fn [i f] [(:id sentence) i f])
                                   (:fragments sentence)))
                    (:sentences reading)))))

(defn- marked-reply-paragraphs [record reply-text base]
  (mapv (fn [idx paragraph]
          (assoc paragraph :id (str (or base (:turn_id record)) "-r-" idx)))
        (range)
        (turn-record/reply-marks reply-text)))

(defn- operator-help-acts
  "Declared ㊡ paragraphs of the operator's own text (R4b-1). Every other
   operator mark is read from content by the labeller (fragment-acts);
   ㊡ alone is declared, as agents' marks are, because a helpdesk request
   must not depend on the reading lottery. Only operator-origin records
   and only ㊡ paragraphs become acts here."
  [record base]
  (when (= "operator" (:origin record))
    (vec (keep-indexed (fn [idx {:keys [intent mark text]}]
                         (when (= "request-help" intent)
                           {:id (str base "-o-" idx)
                            :kind :request-help
                            :mark (some-> mark name)
                            :author "operator"
                            :at (:created_at record)
                            :to (:agent_id record)
                            :agent (:agent_id record) :session (:session_id record)
                            :turn (:turn_id record)
                            :text text}))
                       (turn-record/reply-marks (:source_text record))))))

(defn reply-paragraphs
  "Every marked paragraph of REPLY-TEXT, including annotator-only gist and
   unresolved paragraphs that do not become kernel acts. IDs share reply-act
   numbering and BASE, so skipped paragraphs leave their index occupied."
  ([record reply-text]
   (reply-paragraphs record reply-text (:turn_id record)))
  ([record reply-text base]
   (mapv (fn [{:keys [id mark text]}]
           {:id id :mark (some-> mark name) :text (str text)})
         (marked-reply-paragraphs record reply-text base))))

(defn- reply-acts
  "One act per marked paragraph of the agent's reply, the mark declaring
   the kind. Marked paragraphs whose intent has no kernel kind (gist,
   unresolved) are skipped and counted."
  [record paragraphs]
  (let [turn-id (:turn_id record)
        at (or (:reply_at record) (:created_at record))]
    (reduce (fn [acc {:keys [id intent mark text]}]
              (if-let [kind (mark-kind intent text)]
                (update acc :acts conj
                        (cond-> {:id id
                                 :kind kind
                                 :mark (some-> mark name)
                                 :author (:agent_id record)
                                 :at at
                                 :to "operator"
                                 :agent (:agent_id record) :session (:session_id record)
                                 :turn turn-id
                                 :text text}
                          (= kind :offer) (assoc :option (vec (option-numbers text)))))
                (update acc :skipped inc)))
            {:acts [] :skipped 0}
            paragraphs)))

(defn- commit-acts
  "One :commit act per happened-note commit."
  [record commits base]
  (let [turn-id (:turn_id record)
        at (or (:reply_at record) (:created_at record))]
    (mapv (fn [{:keys [sha repo subject]}]
            {:id (str base "-c-" sha)
             :kind :commit
             :author (:agent_id record)
             :at at
             :agent (:agent_id record) :session (:session_id record)
             :turn turn-id
             :sha sha :repo repo :subject subject})
          commits)))

(defn- squash
  [s]
  (str/trim (str/replace (str/lower-case (str s)) #"\s+" " ")))

(defn quoted-targets
  "The phrases a reply paragraph TEXT quotes in its bracketed target, as in
   `㊢ (\"do it in a new git repo\") Done.`: each double-quoted span inside
   a leading bracket, squashed, at least 8 characters."
  [text]
  (when-let [[_ bracket] (re-find #"^\s*\(([^)]*)\)" (str text))]
    (vec (for [[_ q] (re-seq #"[\"“]([^\"”]+)[\"”]" bracket)
               :let [q (squash q)]
               :when (>= (count q) 8)]
           q))))

(defn- link-quoted-brackets
  "REPLY-ACTS with each paragraph that quotes the operator's words in its
   bracket targeting the operator fragment of FRAG-ACTS (the turn it
   answers) that holds them: the fragment whose text contains the quoted
   phrase, or whose whole text the phrase contains. Linked only when
   exactly one fragment qualifies; the kernel's adjacency table then says
   whether the fragment's port closes."
  [reply-acts frag-acts]
  (let [frags (mapv (juxt :id (comp squash :text)) frag-acts)]
    (mapv (fn [{:keys [text target] :as act}]
            (let [ids (distinct (for [q (quoted-targets text)
                                      [id ft] frags
                                      :when (and (not (str/blank? ft))
                                                 (or (str/includes? ft q) (str/includes? q ft)))]
                                  id))]
              (if (and (nil? target) (= 1 (count ids)))
                (assoc act :target (first ids))
                act)))
          reply-acts)))

(defn- accept-fragment?
  "An operator fragment that accepts: kind :approve, or :accept already."
  [act]
  (contains? #{:approve :accept} (:kind act)))

(defn- approve->accept
  "Rewrite an :approve act as an :accept of OFFER-ID, keeping any option
   the fragment's text names (\"1\", \"yes 1\")."
  [act offer-id]
  (let [n (some-> (or (re-find #"(?i)\byes\s+(\d+)\b" (:text act ""))
                      (re-find #"^\W*(\d+)\W*$" (:text act "")))
                  second Long/parseLong)]
    (cond-> (assoc act :kind :accept :target offer-id)
      n (assoc :option n))))

;; ---------------------------------------------------------------------------
;; Bells (E-agency-work-orders W1)

(defn bell-act
  "The one act a bell opens: an :ask-action of the whole prompt, authored by
   the caller and addressed to the recipient. RECORD is an origin \"agent\"
   record carrying :caller (the 象 turn a work bell between registered
   agents records); nil for any other record, so operator turns are
   untouched. The act id is <turn_id>-b-0; the text is the prompt's first
   300 characters."
  ([record] (bell-act record (:turn_id record)))
  ([record base]
   (when (and (= "agent" (:origin record)) (some-> (:caller record) str/trim not-empty))
     (let [text (str (:source_text record))]
       {:id (str base "-b-0")
        :kind :ask-action
        :author (:caller record)
        :at (:created_at record)
        :to (:agent_id record)
        :agent (:agent_id record) :session (:session_id record)
        :turn (:turn_id record)
        :text (subs text 0 (min 300 (count text)))}))))

(defn- answer-bell
  "REPLY-ACTS of a bell turn with each :report or :verify act that has no
   target yet targeting the bell act. The kernel then closes the port:
   :report via the adjacency table ([:ask-action :report] -> :closes), a
   :verify via answerso's default — a target link whose pair the table does
   not list closes the port (futon3c.logic.xiang/answerso)."
  [reply-acts bell-id]
  (mapv (fn [{:keys [kind target] :as act}]
          (if (and (contains? #{:report :verify} kind) (nil? target))
            (assoc act :target bell-id)
            act))
        reply-acts))

(defn turn->acts
  "The acts of one settled turn: the operator's reading fragments, the
   agent's marked reply paragraphs and the happened commits, in that
   order. RECORD and READING are the decoded record and analysis maps
   (keyword keys); REPLY-TEXT is the agent's reply as text; COMMITS is
   [{:repo :sha :subject}] as `happened-commits` parses the note.

   A bell turn (origin \"agent\" with a :caller) has no 象 reading: its
   request side is one :ask-action act for the bell as a whole
   (`bell-act`), and the recipient's marked :report/:verify reply acts
   answer it (`answer-bell`).

   OPTS:
   :preceding-offer  id of the offer in the previous turn's reply: this
                     turn's first approve fragment accepts it (explicit
                     evidence). Without it an approve stays :approve.
   :carries-out      offer id this turn's commits carry out (an offer the
                     previous turn accepted).
   :act-base         id prefix; session-acts supplies a collision-safe base.
   :record-id        durable store id carried by every resulting act.

   Returns the act vector, with ^{:skipped n} metadata counting fragments
   and marked paragraphs whose intent had no kernel kind."
  ([record reading reply-text commits]
   (turn->acts record reading reply-text commits {}))
  ([record reading reply-text commits {:keys [preceding-offer carries-out
                                               act-base record-id]}]
   (let [base (or act-base (:turn_id record))
         bell (bell-act record base)
         {frag-acts :acts frag-skipped :skipped} (if bell
                                                   {:acts [] :skipped 0}
                                                   (fragment-acts record reading base))
         frag-acts (cond-> frag-acts
                     preceding-offer
                     (->> (reduce (fn [[acts accepted?] act]
                                    (if (and (not accepted?) (accept-fragment? act))
                                      [(conj acts (approve->accept act preceding-offer)) true]
                                      [(conj acts act) accepted?]))
                                  [[] false])
                          first))
         paragraphs (marked-reply-paragraphs record reply-text base)
         {reply-acts :acts reply-skipped :skipped} (reply-acts record paragraphs)
         reply-acts (cond-> reply-acts
                      bell (answer-bell (:id bell))
                      (seq frag-acts) (link-quoted-brackets frag-acts))
         commit-acts (cond-> (commit-acts record commits base)
                       carries-out (->> (mapv #(assoc % :carries-out carries-out))))]
     (with-meta (mapv stamp-act
                      (map #(assoc % :record record-id)
                           (concat (when bell [bell]) frag-acts
                                   (operator-help-acts record base)
                                   reply-acts commit-acts)))
       {:skipped (+ frag-skipped reply-skipped)}))))

;; ---------------------------------------------------------------------------
;; Session

(defn- reply-act-pointers
  "[[mark excerpt] act-id] for each marked paragraph of a turn's reply that
   became an act, keyed as a stored pointer names it."
  [record reply acts base]
  (let [ids (set (map :id acts))
        base (or base (:turn_id record))]
    (for [{:keys [id mark text]} (marked-reply-paragraphs record reply base)
          :when (ids id)]
      [[mark (reply-target/excerpt text)] id])))

(defn pointer-targets
  "{operator-paragraph-index reply-act-id} for RECORD's stored pointers
   (:reply_to :replies with rule mark-match or bracket-match). A stored
   reply names the agent turn by the stream id the server saw, which
   session records do not carry, so it is matched on the paragraph's mark
   (:paragraph-mark, else :mark for records stored before it) and stored
   paragraph excerpt against SEEN, the {[mark excerpt] [act-id ..]} of
   the session's earlier replies. A pointer matching no paragraph, or more
   than one, links nothing. Returns {:targets {..} :positioned [{:offset
   :span :id} ..] :linked n :unlinked n}; :positioned holds every pointer
   that carries an :offset and :span (stored from 2026-10-04, 1d on),
   with :id nil when it linked nothing, so that a fragment after an
   unlinked pointer is not given to the pointer before it."
  [record seen]
  (reduce (fn [acc {:keys [index mark rule paragraph paragraph-mark offset span]}]
            (let [ids (when (#{"mark-match" "bracket-match"} (some-> rule name))
                        (get seen [(or paragraph-mark mark) paragraph]))
                  id (when (= 1 (count ids)) (first ids))
                  acc (cond-> acc
                        (and (int? offset) (= 2 (count span)))
                        (update :positioned conj {:offset offset :span (vec span) :id id}))]
              (if id
                (-> acc
                    (assoc-in [:targets index] id)
                    (update :linked inc))
                (update acc :unlinked inc))))
          {:targets {} :positioned [] :linked 0 :unlinked 0}
          (get-in record [:reply_to :replies])))

(defn- positioned-target
  "The reply act a fragment starting at START and ending at END answers:
   among POINTERS in the paragraph whose span contains START, the last one
   whose offset is before END (the nearest at or before START, or one
   inside the fragment, as in \"OK, I've tried the hydra, and 🈸:yes\").
   Nil when that pointer linked nothing."
  [pointers start end]
  (->> pointers
       (filter (fn [{[a b] :span}] (and (<= a start) (< start b))))
       (filter #(< (:offset %) (or end (inc start))))
       (sort-by :offset)
       last
       :id))

(defn- visible-offers
  "Ids of the offers and asks among ACTS (the session's acts so far) that
   no later act in ACTS cancels: what an operator pointer may accept."
  [acts]
  (let [cancelled (set (for [{:keys [kind target]} acts
                             :when (lx/cancelling-kinds kind)
                             t (if (sequential? target) target [target])]
                         t))]
    (set (for [{:keys [id kind author]} acts
               :when (and (#{:offer :ask-action} kind) (not= "operator" author))
               :when (not (cancelled id))]
           id))))

(defn- link-pointers
  "TURN-ACTS with each kinded operator fragment in a pointer paragraph
   targeting the reply act that paragraph answers. When the stored
   pointers carry positions and the fragment its :start, the fragment is
   assigned by position (`positioned-target`); otherwise by the first
   paragraph whose text contains the fragment's, as before positions were
   stored.

   An approve fragment (or the acceptance of the preceding offer) whose
   pointer names an offer in OFFERS (`visible-offers`) accepts that offer:
   the stored pointer is more specific evidence than adjacency. An
   acceptance of the preceding offer whose pointer names anything else
   becomes an approve of what the pointer names (the 2026-10-04 demo:
   \"🈯: yes, call it elephant.txt\" answers the 🈯 question, not the 🈸
   offer beside it). Only the
   first such fragment per offer becomes the acceptance. Any other
   fragment that already has a target keeps it unchanged: the kernel
   reads an acceptance's :target as the one offer accepted (`agreemento`),
   so :target stays a single value."
  [record turn-acts {:keys [targets positioned]} offers]
  (if (empty? targets)
    turn-acts
    (let [paras (reply-target/paragraphs (:source_text record))
          para-of (fn [text]
                    (let [t (str/trim (str text))]
                      (when-not (str/blank? t)
                        (first (keep-indexed (fn [i p] (when (str/includes? p t) i)) paras)))))
          pointed (fn [{:keys [author text start end]}]
                    (when (= "operator" author)
                      (if (and (seq positioned) (int? start))
                        (positioned-target positioned start end)
                        (some-> (para-of text) targets))))]
      (with-meta
        (first
         (reduce (fn [[out accepted] {:keys [target] :as act}]
                   (let [q (pointed act)]
                     (cond
                       (nil? q) [(conj out act) accepted]
                       (and (accept-fragment? act) (offers q) (not (accepted q)))
                       [(conj out (approve->accept act q)) (conj accepted q)]
                       ;; The pointer names something that is not an offer:
                       ;; the fragment answers that, not the offer just made.
                       (and (= :accept (:kind act)) (not (offers q)))
                       [(conj out (-> act (assoc :kind :approve :target q) (dissoc :option))) accepted]
                       (nil? target) [(conj out (assoc act :target q)) accepted]
                       :else [(conj out act) accepted])))
                 [[] #{}]
                 turn-acts))
        (meta turn-acts)))))

(defn session-acts
  "The acts of TURNS — seqs of {:record :record-id :reading :reply :commits} —
   ordered by the records' created_at, with the two cross-turn links
   stated from explicit evidence:

   - an approve fragment accepts the offer of the previous turn's reply
     (:preceding-offer);
   - a commit carries out the offer accepted in its own turn or in the
     turn before it (:carries-out);
   - an operator paragraph answers the reply paragraph its stored pointer
     names (`pointer-targets`): each kinded fragment of that paragraph
     that has no target yet targets the reply act, and the kernel's
     adjacency table decides whether the port closes. An approve whose
     pointer names a visible offer accepts that offer instead of the
     preceding one. The pointer is read, never recomputed.

   ^{:skipped n :pointers {:linked n :unlinked n}} metadata totals the
   skipped no-kind fragments and paragraphs over the session, and counts
   the stored pointers that did and did not resolve to a reply act."
  [turns]
  (let [ordered (sort-by #(get-in % [:record :created_at]) turns)]
    (loop [todo ordered
           acts []
           skipped 0
           preceding-offer nil
           accepted nil
           seen {}
           seen-turn-ids #{}
           pointers {:linked 0 :unlinked 0}]
      (if-let [{:keys [record reading reply commits record-id]} (first todo)]
        (let [turn-id (:turn_id record)
              act-base (if (contains? seen-turn-ids turn-id)
                         (str turn-id "@" record-id)
                         turn-id)
              {:keys [linked unlinked] :as pointers-here} (pointer-targets record seen)
              system? (= "system" (:origin record))
              turn-acts (if system?
                          (with-meta
                            (mapv #(update % :kind (fn [kind]
                                                    (if (keyword? kind) kind (keyword kind))))
                                  (:acts record))
                            {:skipped 0})
                          (link-pointers record
                                         (turn->acts record reading reply commits
                                                     {:preceding-offer preceding-offer
                                                      :carries-out accepted
                                                      :act-base act-base
                                                      :record-id record-id})
                                         pointers-here
                                         (visible-offers acts)))
              skipped-here (:skipped (meta turn-acts))
              accepted-here (some (fn [{:keys [kind target]}]
                                    (when (= kind :accept) target))
                                  turn-acts)
              ;; A commit carries out the offer accepted in its own turn
              ;; as well as one accepted the turn before.
              turn-acts (with-meta
                          (if accepted-here
                            (mapv (fn [act]
                                    (if (= :commit (:kind act))
                                      (assoc act :carries-out accepted-here)
                                      act))
                                  turn-acts)
                            turn-acts)
                          {:skipped skipped-here})
              offer-here (some (fn [{:keys [kind author id]}]
                                 (when (and (contains? #{:offer :ask-action} kind)
                                            (= author (:agent_id record)))
                                   id))
                               (reverse turn-acts))]
          (recur (rest todo)
                 (into acts turn-acts)
                 (+ skipped skipped-here)
                 offer-here
                 accepted-here
                 (reduce (fn [m [k id]] (update m k (fnil conj []) id))
                         seen (reply-act-pointers record reply turn-acts act-base))
                 (conj seen-turn-ids turn-id)
                 (-> pointers
                     (update :linked + linked)
                     (update :unlinked + unlinked))))
        (with-meta (mapv stamp-act acts)
          {:skipped skipped :pointers pointers})))))

;; ---------------------------------------------------------------------------
;; The kernel's answer for one turn

(defn- instant-minus-1s
  [iso]
  (str (.minusSeconds (java.time.Instant/parse iso) 1)))

(declare turn-ports-in)

(defn ports-context
  "What every per-turn question over ACTS shares: the sole-port inferred
   answers (a per-record matter, the same for every turn), the kernel db
   holding them, and the acts by id. Built once per session; turn-ports and
   scope-rules/close-pairs used to rebuild it on every call, and
   close-pairs asked twice per turn, so a 68-turn session cost 136 builds
   and about five seconds per scopes request (2026-10-15)."
  [acts]
  (let [inferred (->> (group-by (juxt :turn :record) acts)
                      vals
                      (mapcat (fn [turn-acts]
                                (let [openers (filterv #(and (= "operator" (:author %))
                                                             (lx/port-act? %))
                                                       turn-acts)]
                                  (when (= 1 (count openers))
                                    (let [opener (first openers)]
                                      (for [answer turn-acts
                                            :when (and (= "operator" (:to answer))
                                                       (nil? (:target answer)))]
                                        {:answer (:id answer)
                                         :opener (:id opener)
                                         :rule :sole-port
                                         :effect (lx/answer-effect (:kind opener)
                                                                   (:kind answer))}))))))
                      (sort-by (juxt :answer :opener))
                      vec)]
    {:acts (vec acts)
     :inferred inferred
     :db (lx/db acts (mapv (juxt :answer :opener) inferred))
     :by-id (into {} (map (juxt :id identity) acts))}))

(defn- turn-window
  "The before-anchor and through-instant of TURN-ID in CTX, with the chosen
   acts' predicate. RECORD-ID selects one occurrence when a process restart
   reused TURN-ID."
  [{:keys [acts]} turn-id record-id]
  (let [chosen? (fn [{:keys [turn record]}]
                  (and (= turn turn-id)
                       (or (nil? record-id) (= record record-id))))
        at (some (fn [{:keys [at] :as act}] (when (chosen? act) at)) acts)
        _ (when-not at
            (throw (ex-info (str "No acts for turn " turn-id)
                            {:reason :unknown-turn :turn turn-id})))
        through (reduce (fn [latest candidate]
                          (if (.isAfter (java.time.Instant/parse candidate)
                                        (java.time.Instant/parse latest))
                            candidate
                            latest))
                        at
                        (keep (fn [{act-at :at :as act}]
                                (when (chosen? act) act-at))
                              acts))]
    {:chosen? chosen? :at at :through through}))

(defn turn-closure
  "The ports open before TURN-ID and after it, in CTX: {:before #{id ..}
   :after #{id ..} :through iso}. A port the turn itself opened and closed
   counts too: a bell's request and its answer share one turn
   (E-agency-work-orders W1), and so does an operator request answered in
   the same reply."
  ([ctx turn-id] (turn-closure ctx turn-id nil))
  ([{:keys [acts db] :as ctx} turn-id record-id]
   (let [{:keys [chosen? at through]} (turn-window ctx turn-id record-id)]
     {:before (into (lx/open-ports db (instant-minus-1s at))
                    (keep (fn [{:keys [id] :as act}]
                            (when (and (chosen? act) (lx/port-act? act)) id)))
                    acts)
      :after (lx/open-ports db through)
      :through through})))

(defn turn-ports
  "Which ports closed in TURN-ID and which are still open after it, over
   ACTS (a session-acts vector): {:closed-this-turn [act-id ..]
   :still-open [{:act :kind :since}] :obligations [{:debtor :creditor
   :source}] :in-force [act-id ..] :promulgated [act-id ..]
   :inferred [{:answer :opener :rule :effect}]}. Per turn, an
   untargeted reply paragraph is inferred to answer the sole operator opening
   fragment, if there is exactly one. The adjacency table alone determines
   that inferred pair's effect. The before-anchor is the operator turn's own
   timestamp; the after-state runs through the latest act attributed to that
   turn, so its later reply/commit can close what it opened. RECORD-ID selects one occurrence when a
   process restart reused TURN-ID; the two-argument form remains compatible
   with histories whose turn ids are unique. A caller asking about several
   turns of one session builds the context once with ports-context and
   calls turn-ports-in."
  ([acts turn-id] (turn-ports acts turn-id nil))
  ([acts turn-id record-id] (turn-ports-in (ports-context acts) turn-id record-id)))

(defn turn-ports-in
  "turn-ports over a prebuilt ports-context CTX."
  [{:keys [db by-id inferred] :as ctx} turn-id record-id]
  (let [{:keys [before after through]} (turn-closure ctx turn-id record-id)]
    {:closed-this-turn (vec (sort (set/difference before after)))
     :still-open (vec (sort-by :act
                               (map (fn [id]
                                      {:act id
                                       :kind (:kind (by-id id))
                                       :since (:at (by-id id))})
                                    after)))
     :obligations (vec (lx/obligations db through))
     :in-force (vec (sort (lx/in-force db through)))
     :promulgated (vec (sort (lx/promulgated db through)))
     :inferred inferred}))
