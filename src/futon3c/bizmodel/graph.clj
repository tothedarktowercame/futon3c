(ns futon3c.bizmodel.graph
  "Business models as typed graphs, and the reusable shapes found in them.

  A model (futon3c.bizmodel.core) becomes a graph with three types of node
  and five types of wire:

    nodes   :agent, :process (a recipe), :resource (with a :kind, and
            :copyable? when every use of it leaves it in place)
    wires   :performs    agent -> process
            :input       resource -> process, :mode :used-up or :left-in-place
            :output      process -> resource
            :commitment  agent -> agent, for a resource, on one side of an agreement
            :rule        an Institutional Grammar statement, from its actor to
                         whoever it is owed to
    boundary  offers and requests still open: where another model can be glued on

  `glue` joins graphs along matching open ends; `typed-graph` of a composed
  model and `glue` of the parts' graphs give the same wiring (tested).

  `motifs` finds the reusable shapes: small typed patterns that mean the same
  thing in any organisation's graph. `signature` counts them, so that
  organisations built from the same forms (futon3c.bizmodel.orgs) can be set
  side by side."
  (:require [clojure.string :as str]
            [futon3c.bizmodel.core :as bm]
            [futon3c.bizmodel.federation :as fed]
            [futon3c.bizmodel.tc :as tc]))

;; --- resource kinds ---------------------------------------------------------------

(def kind-rules
  "[pattern kind], first match wins. A model may pass further {name kind}."
  [[#"^capability: " :capability]
   [#"^open-source " :open-code]
   [#"^(operating hours|contribution)$" :work]
   [#"^(money|the floor|capital)$" :money]
   [#"share|dividend|equity|lease income" :residual]
   [#"record|history|catalogue" :record]
   [#"service$|consulting days|help$|bookkeeping" :service]
   [#"^hosting$" :bought-in]])

(defn kind-of [extra resource]
  (or (get extra resource)
      (some (fn [[re k]] (when (re-find re resource) k)) kind-rules)
      (when (some #{resource} (fed/functions)) :service)
      :other))

;; --- model -> graph -----------------------------------------------------------------

(defn- rule-wire [s]
  {:type :rule :from (:A s) :to (:Bind s) :deontic (:D s) :aim (:I s) :object (:Bdir s)
   :condition (:Cac s) :or-else? (some? (:O s)) :months (get-in s [:O :months])})

(defn typed-graph
  "The model as nodes, wires and boundary. `:kinds` adds {resource kind}."
  [m & {:keys [kinds]}]
  (let [commitments (for [a (:agreements m) [side cs] [[:stipulates (:stipulates a)]
                                                       [:reciprocal (:stipulatesReciprocal a)]]
                          c cs]
                      {:type :commitment :from (:provider c) :to (:receiver c)
                       :resource (:resourceConformsTo c) :qty (:resourceQuantity c)
                       :action (:action c) :agreement (:name a) :side side})
        flows (for [r (:recipes m)
                    w (concat [{:type :performs :from (:by r) :to (:name r)}]
                              (for [f (:hasRecipeInput r)]
                                {:type :input :from (:resourceConformsTo f) :to (:name r)
                                 :qty (:resourceQuantity f)
                                 :mode (if (bm/left-in-place (:action f)) :left-in-place :used-up)})
                              (for [f (:hasRecipeOutput r)]
                                {:type :output :from (:name r) :to (:resourceConformsTo f)
                                 :qty (:resourceQuantity f)}))]
                w)
        rules (map rule-wire (filter :A (bm/all-statements m)))
        open (fn [k who] (vec (for [i (:intents m) :when (contains? i who)]
                                {:agent (who i) :action (:action i) :resource (:resourceConformsTo i)
                                 :qty (k i) :price (:price i)})))
        resources (distinct (concat (keep #(when (#{:input} (:type %)) (:from %)) flows)
                                    (keep #(when (#{:output} (:type %)) (:to %)) flows)
                                    (map :resource commitments)
                                    (map :resourceConformsTo (:intents m))))
        uses (group-by :from (filter #(= :input (:type %)) flows))
        agents (distinct (concat (:agents m) (map :by (:recipes m))
                                 (mapcat (juxt :from :to) commitments)))]
    {:name (:name m)
     :nodes (vec (concat
                  (for [a agents :when a] {:id a :type :agent})
                  (for [r (:recipes m)] {:id (:name r) :type :process})
                  (for [r resources]
                    {:id r :type :resource :kind (kind-of kinds r)
                     :copyable? (boolean (or (and (seq (uses r)) (every? #(= :left-in-place (:mode %)) (uses r)))
                                             (and (empty? (uses r))
                                                  (some #(and (= r (:resource %)) (bm/left-in-place (:action %)))
                                                        commitments))))})))
     :wires (vec (concat flows commitments rules))
     :boundary {:offers (open :availableQuantity :provider) :requests (open :resourceQuantity :receiver)}}))

;; --- gluing graphs ------------------------------------------------------------------

(defn glue
  "Join typed graphs along their open ends: a request meets offers of the
  same action and resource from another agent, as in core/compose but worked
  on the graphs. Returns the joined graph with a :commitment wire for each
  meeting and the requests still open. (Payments and the terms of the new
  agreements are not made here; this is the wiring only.)"
  [name & graphs]
  (let [nodes (vals (reduce (fn [m n] (update m [(:type n) (:id n)] #(if % (update % :copyable? (fn [c] (and c (:copyable? n true)))) n)))
                            (array-map) (mapcat :nodes graphs)))
        offers (vec (mapcat #(get-in % [:boundary :offers]) graphs))
        requests (mapcat #(get-in % [:boundary :requests]) graphs)
        eps 1e-9
        [made still _]
        (reduce
         (fn [[made still left] r]
           (let [in-place? (bm/left-in-place (:action r))
                 need (:qty r)
                 [got made left]
                 (reduce (fn [[got made left] [i o]]
                           (if (or (not= [(:action o) (:resource o)] [(:action r) (:resource r)])
                                   (= (:agent o) (:agent r)) (>= got (- need eps)))
                             [got made left]
                             (let [take (if in-place?
                                          (max 0.0 (- (min need (:qty o)) got))
                                          (min (- need got) (left i)))]
                               (if (<= take eps)
                                 [got made left]
                                 [(+ got take)
                                  (conj made {:type :commitment :from (:agent o) :to (:agent r)
                                              :resource (:resource r) :qty take :action (:action r)
                                              :side :stipulates})
                                  (if in-place? left (update left i - take))]))))
                         [0.0 made left] (map-indexed vector offers))]
             [made (cond-> still (< got (- need eps)) (conj (assoc r :qty (- need got)))) left]))
         [[] [] (into {} (map-indexed (fn [i o] [i (:qty o)])) offers)]
         requests)]
    {:name name :nodes (vec nodes)
     :wires (vec (concat (mapcat :wires graphs) made))
     :boundary {:offers offers :requests still}}))

(defn wiring
  "What a graph says is promised by whom to whom, ignoring payment: the set of
  [from to resource quantity] on the giving side of agreements, and the open
  requests. Two graphs with the same wiring join the same parties the same way."
  [g]
  (let [r6 (fn [x] (/ (Math/round (* 1e6 (double x))) 1e6))]
    {:gives (set (for [w (:wires g) :when (and (= :commitment (:type w)) (= :stipulates (:side w)))]
                   [(:from w) (:to w) (:resource w) (r6 (:qty w))]))
     :open (set (for [r (get-in g [:boundary :requests])] [(:agent r) (:resource r) (r6 (:qty r))]))}))

;; --- reusable shapes ------------------------------------------------------------------

(defn- kind-in [g resource] (:kind (first (filter #(and (= :resource (:type %)) (= resource (:id %))) (:nodes g)))))

(defn motifs
  "The reusable shapes present in model `m`, each with its instances.

    :lock-in            someone may withhold a record, or leaving carries a charge
    :exit-right         someone must hand a record over, or must not withhold it
    :commons            a copyable resource one agent keeps and two or more use;
                        :sum is what separate copies would take, :kept what is kept
    :unreturned         an agent gives another something under agreements that
                        promise nothing back
    :residual-for-work  an agent's residual (a share of what is left) goes to
                        those who give it work
    :residual-for-capital  ... to those who give it money
    :duty-without-consequence  an obligation or prohibition with no or-else
    :unappointed-role   an actor with a duty or power whom nobody appoints or defines"
  [m & {:keys [kinds]}]
  (let [g (typed-graph m :kinds kinds)
        rules (filter #(= :rule (:type %)) (:wires g))
        cs (filter #(= :commitment (:type %)) (:wires g))
        costs (:costs m)
        by-agreement (group-by :agreement cs)
        residual (for [[_ ws] by-agreement
                       out ws :when (= :residual (kind-in g (:resource out)))
                       back ws :when (and (= (:from back) (:to out)) (= (:to back) (:from out)))]
                   {:from (:from out) :to (:to out) :for (kind-in g (:resource back))})]
    {:lock-in (vec (concat
                    (for [r rules :when (and (= :may (:deontic r)) (= "withhold" (:aim r)))]
                      {:holder (:from r) :what (:object r) :months (get costs (:object r) 0.0)})
                    (for [r rules :when (and (= "terminate" (:aim r)) (pos? (or (:months r) 0.0)))]
                      {:bound (:from r) :what "leaving early" :months (:months r)})))
     :exit-right (vec (for [r rules :when (or (and (= :must-not (:deontic r)) (= "withhold" (:aim r)))
                                              (and (= :must (:deontic r)) (#{"export" "migrate" "delete"} (:aim r))))]
                        {:owed-by (:from r) :what (str (:aim r) " " (:object r))}))
     :commons (vec (for [[[from resource] ws] (group-by (juxt :from :resource)
                                                        (filter #(bm/left-in-place (:action %)) cs))
                         :let [users (distinct (map :to ws))]
                         :when (and (>= (count users) 2) (#{:capability :open-code :record} (kind-in g resource)))]
                     {:kept-by from :resource resource :users (count users)
                      :sum (reduce + (map :qty ws)) :kept (apply max (map :qty ws))}))
     :unreturned (vec (for [[[from to] ws] (group-by (juxt :from :to)
                                                     (for [[_ ws] by-agreement
                                                           :when (not-any? #(= :reciprocal (:side %)) ws)
                                                           w ws] w))]
                        {:from from :to to :agreements (count ws)}))
     :residual-for-work (vec (distinct (filter #(= :work (:for %)) residual)))
     :residual-for-capital (vec (distinct (filter #(= :money (:for %)) residual)))
     :duty-without-consequence (vec (for [r rules :when (and (not= :may (:deontic r)) (not (:or-else? r)))]
                                      {:on (:from r) :what (str (name (:deontic r)) " " (:aim r) " " (:object r))}))
     :unappointed-role (mapv (fn [r] {:role r}) (tc/unappointed m))}))

(defn signature
  "The shapes counted, with the figures that go with them, and the size of the graph."
  [m & {:keys [kinds]}]
  (let [g (typed-graph m :kinds kinds)
        ms (motifs m :kinds kinds)
        types (frequencies (map :type (:nodes g)))
        sum (fn [k xs] (reduce + 0.0 (map k xs)))]
    {:name (:name m)
     :agents (:agent types 0) :processes (:process types 0) :resources (:resource types 0)
     :copyable-resources (count (filter :copyable? (:nodes g)))
     :commitments (count (filter #(= :commitment (:type %)) (:wires g)))
     :rules (count (filter #(= :rule (:type %)) (:wires g)))
     :open-requests (count (get-in g [:boundary :requests]))
     :lock-in (count (:lock-in ms)) :lock-in-months (sum :months (:lock-in ms))
     :exit-rights (count (:exit-right ms))
     :commons (count (:commons ms))
     :commons-sum (sum :sum (:commons ms)) :commons-kept (sum :kept (:commons ms))
     :unreturned (count (:unreturned ms))
     :residual-for-work (count (:residual-for-work ms))
     :residual-for-capital (count (:residual-for-capital ms))
     :duties-without-consequence (count (:duty-without-consequence ms))
     :duties (count (filter #(and (= :rule (:type %)) (not= :may (:deontic %))) (:wires g)))
     :unappointed-roles (str/join ", " (map :role (:unappointed-role ms)))}))
