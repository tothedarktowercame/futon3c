(ns futon3c.diagramprover.causal.layered-health
  "Pure health evaluation for the aligned A0-A5 causal specification.
   Inputs are already materialised; this namespace performs no I/O.")

(def thresholds
  {:single-silent-minimum 1
   :trend-silent-minimum 5
   :dropped-minimum 20
   :dropped-margin 0.10
   :dropped-trailing-buckets 3})

(def statuses #{:known :not-retained :not-used-by-this-run})
(def no-retained-source-reasons
  #{:no-retained-source :source-not-retained :locator-source-absent})
(def explanatory-flag-kinds #{:silent :dropped :diverged})

(defn fail! [message data] (throw (ex-info message data)))
(defn kid [x] (if (keyword? x) x (keyword x)))

(defn validate-cell! [variable cell]
  (when-not (map? cell)
    (fail! (str "materialised value is not a map: " variable) {:variable variable :cell cell}))
  (when-not (statuses (:status cell))
    (fail! (str "unsupported materialised status: " variable " " (:status cell))
           {:variable variable :cell cell}))
  (case (:status cell)
    :known (when (or (not (contains? cell :value)) (nil? (:value cell)))
             (fail! (str "known value is nil or absent: " variable) {:variable variable :cell cell}))
    :not-retained (when-not (keyword? (:reason cell))
                    (fail! (str "not-retained has no keyword reason: " variable)
                           {:variable variable :cell cell}))
    :not-used-by-this-run nil)
  cell)

(defn profile-levels [profile]
  (when (= :known (:status profile))
    (let [v (:value profile) levels (if (map? v) (:levels v) v)]
      (when-not (and (sequential? levels) (every? keyword? levels))
        (fail! "known adoption profile has no keyword :levels" {:profile profile}))
      (set levels))))

(defn variable-level [variable] (kid (:level variable)))
(defn root? [variable] (= :ROOT (variable-level variable)))

(defn normalize-unit [variables {:keys [id adoption-profile values complete?] :as unit}]
  (validate-cell! "run-adoption-profile" adoption-profile)
  (doseq [[variable cell] values] (validate-cell! variable cell))
  (let [profile-absent? (= :not-retained (:status adoption-profile))
        _ (when (and profile-absent? (not= :adoption-profile-absent (:reason adoption-profile)))
            (fail! "absent adoption profile must use :adoption-profile-absent"
                   {:unit id :profile adoption-profile}))
        levels (profile-levels adoption-profile)
        cells
        (into {}
              (for [{:keys [id] :as variable} variables]
                (let [given (if (= id "run-adoption-profile") adoption-profile (get values id))
                      _ (when-not given
                          (fail! (str "materialised value missing: " id) {:unit (:id unit) :variable id}))
                      required? (or (root? variable) (contains? levels (variable-level variable)))
                      cell (cond
                             ;; DPS-1 s8: without a profile no level can be inferred
                             ;; unused, but a fact the source proves stays known.
                             profile-absent?
                             (if (= :not-used-by-this-run (:status given))
                               {:status :not-retained :reason :adoption-profile-absent}
                               given)

                             required?
                             (do (when (= :not-used-by-this-run (:status given))
                                   (fail! (str "required variable reported not-used: " id)
                                          {:unit (:id unit) :variable id}))
                                 given)

                             :else
                             (do (when-not (= :not-used-by-this-run (:status given))
                                   (fail! (str "unadopted variable must be not-used: " id)
                                          {:unit (:id unit) :variable id :cell given}))
                                 given))]
                  [id cell])))]
    (assoc unit :complete? (not (false? complete?)) :levels levels :cells cells
           :profile-absent? profile-absent?)))

(defn verdict-class [cell]
  (if-not (= :known (:status cell))
    :unverifiable
    (cond
      (contains? #{true :pass :passed :holds :valid :conforms} (:value cell)) :pass
      (contains? #{false :fail :failed :refused :invalid :does-not-conform} (:value cell)) :refuse
      :else :unverifiable)))

(defn level-summary [variables cells level]
  (let [vs (filter #(= level (variable-level %)) variables)
        rows (map (fn [v] [v (get cells (:id v))]) vs)
        by-status (frequencies (map (comp :status second) rows))
        required (+ (get by-status :known 0) (get by-status :not-retained 0))
        not-used (get by-status :not-used-by-this-run 0)
        reasons (frequencies (keep (fn [[_ c]] (when (= :not-retained (:status c)) (:reason c))) rows))
        verdicts (frequencies (for [[v c] rows :when (= "verdict" (:kind v))]
                                (verdict-class c)))]
    {:state (if (and (seq vs) (= (count vs) not-used)) :bypassed :reported)
     :required required :known (get by-status :known 0)
     :not-retained (get by-status :not-retained 0) :not-retained-reasons reasons
     :not-used not-used :verdicts (merge {:pass 0 :refuse 0 :unverifiable 0} verdicts)
     :flags []}))

(defn parents-by-variable [model]
  (reduce (fn [m {:keys [from to]}] (update m to (fnil conj []) from)) {} (:arrows model)))

(defn assert-acyclic! [model]
  (let [children (reduce (fn [m {:keys [from to]}]
                           (update m from (fnil conj []) to))
                         {} (:arrows model))
        state (atom {})
        stack (atom [])]
    (letfn [(visit! [variable]
              (case (get @state variable)
                :done nil
                :visiting
                (let [path @stack
                      start (.indexOf path variable)
                      cycle (conj (subvec path start) variable)]
                  (fail! (str "cycle in causal model: " (pr-str cycle))
                         {:cycle cycle :variables (vec (distinct cycle))}))
                (do (swap! state assoc variable :visiting)
                    (swap! stack conj variable)
                    (doseq [child (get children variable)] (visit! child))
                    (swap! stack pop)
                    (swap! state assoc variable :done))))]
      (doseq [variable (map :id (:variables model))] (visit! variable))
      model)))

(defn locator-by-variable [locators]
  (into {} (map (juxt :variable identity)) (:locators locators)))

(defn required-in-unit? [unit variable-id]
  (not= :not-used-by-this-run (get-in unit [:cells variable-id :status])))

(defn blind-flags [variables locators units]
  (let [by-locator (locator-by-variable locators)]
    (vec
     (for [unit units variable variables
           :let [id (:id variable) cell (get-in unit [:cells id]) locator (get by-locator id)
                 reason (cond (nil? locator) :no-locator
                              (and (= :not-retained (:status cell))
                                   (no-retained-source-reasons (:reason cell))) :no-retained-source)]
           :when (and (not= :not-used-by-this-run (:status cell)) reason)]
       {:kind :blind :variable id :level (variable-level variable) :unit (:id unit)
        :unit-ids [(:id unit)] :reason reason}))))

(defn buckets-for [units supplied]
  (if (seq supplied)
    (mapv (fn [b] (update b :unit-ids vec)) supplied)
    (mapv (fn [u] {:id (:id u) :unit-ids [(:id u)] :complete? (:complete? u) :mode :single}) units)))

(defn eligible-units [units-by-id bucket variable-id]
  (->> (:unit-ids bucket)
       (keep units-by-id)
       (filter :complete?)
       (filter #(required-in-unit? % variable-id))
       vec))

(defn parents-known? [unit required-parents]
  (and (seq required-parents)
       (every? #(= :known (get-in unit [:cells % :status])) required-parents)))

(defn silent-flags [model variables units buckets]
  (let [units-by-id (into {} (map (juxt :id identity)) units)
        parents (parents-by-variable model)]
    (vec
     (for [bucket buckets variable variables
           :let [id (:id variable)
                 eligible (eligible-units units-by-id bucket id)
                 parent-ids (get parents id [])
                 required-parents (fn [u] (filter #(required-in-unit? u %) parent-ids))
                 known (count (filter #(= :known (get-in % [:cells id :status])) eligible))
                 minimum (if (= :single (:mode bucket))
                           (:single-silent-minimum thresholds) (:trend-silent-minimum thresholds))]
           :when (and (true? (:complete? bucket)) (>= (count eligible) minimum)
                      (zero? known) (seq parent-ids)
                      (every? #(parents-known? % (required-parents %)) eligible))]
       {:kind :silent :variable id :level (variable-level variable) :bucket (:id bucket)
        :eligible (count eligible) :unit-ids (mapv :id eligible)}))))

(defn bucket-rate [units-by-id bucket variable-id]
  (let [eligible (eligible-units units-by-id bucket variable-id)
        known (count (filter #(= :known (get-in % [:cells variable-id :status])) eligible))]
    {:eligible (count eligible) :known known
     :rate (when (seq eligible) (/ (double known) (count eligible)))
     :unit-ids (mapv :id eligible)}))

(defn dropped-flags [variables units buckets]
  (let [units-by-id (into {} (map (juxt :id identity)) units)
        n (:dropped-trailing-buckets thresholds)]
    (vec
     (mapcat
      (fn [variable]
        (let [complete (vec (filter #(true? (:complete? %)) buckets))]
          (keep-indexed
           (fn [i bucket]
             (when (>= i n)
               (let [current (bucket-rate units-by-id bucket (:id variable))
                     previous (map #(bucket-rate units-by-id % (:id variable))
                                   (subvec complete (- i n) i))
                     pe (reduce + (map :eligible previous)) pp (reduce + (map :known previous))
                     baseline (when (pos? pe) (/ (double pp) pe))]
                 (when (and (>= (:eligible current) (:dropped-minimum thresholds))
                            (:rate current) (pos? (:rate current)) baseline
                            (>= (- baseline (:rate current)) (:dropped-margin thresholds)))
                   {:kind :dropped :variable (:id variable) :level (variable-level variable)
                    :bucket (:id bucket) :eligible (:eligible current) :rate (:rate current)
                    :trailing-rate baseline :unit-ids (:unit-ids current)}))))
           complete)))
      variables))))

(defn diverged-flags [variables units pairs]
  (let [by-id (into {} (map (juxt :id identity)) variables)]
    (vec
     (keep
      (fn [{:keys [id left right]}]
        (when-let [unit
                   (first (filter (fn [u]
                                    (let [l (get-in u [:cells left]) r (get-in u [:cells right])]
                                      (and (= :known (:status l)) (= :known (:status r))
                                           (not= (:value l) (:value r))))) units))]
          {:kind :diverged :pair id :variable right :paired-variable left
           :level (variable-level (get by-id right)) :unit (:id unit) :unit-ids [(:id unit)]
           :left-value (get-in unit [:cells left :value])
           :right-value (get-in unit [:cells right :value])}))
      pairs))))

(defn explanatory-faults [variables-by-id unit unit-flags variable-id]
  (let [cell (get-in unit [:cells variable-id])
        variable (get variables-by-id variable-id)
        flag-kinds (->> unit-flags
                        (filter #(and (= variable-id (:variable %))
                                      (explanatory-flag-kinds (:kind %))))
                        (map :kind)
                        distinct
                        vec)]
    (cond-> []
      (= :not-retained (:status cell))
      (conj {:kind :not-retained :reason (:reason cell)})

      (and (= "verdict" (:kind variable)) (= :refuse (verdict-class cell)))
      (conj {:kind :refused-verdict})

      (seq flag-kinds)
      (into (mapv (fn [kind] {:kind kind}) flag-kinds)))))

(defn explanation-paths [model unit unit-flags start]
  (let [variables-by-id (into {} (map (juxt :id identity)) (:variables model))
        parents (parents-by-variable model)]
    (letfn [(walk [variable path]
              (let [faulty-parents
                    (for [parent (get parents variable [])
                          :when (required-in-unit? unit parent)
                          :let [faults (explanatory-faults variables-by-id unit unit-flags parent)]
                          :when (seq faults)]
                      [parent faults])]
                (if (seq faulty-parents)
                  (mapcat (fn [[parent _]] (walk parent (conj path parent))) faulty-parents)
                  (let [faults (explanatory-faults variables-by-id unit unit-flags variable)
                        reason (if (and (= variable start) (empty? faults))
                                 [{:kind :locator-or-implementation}]
                                 faults)]
                    [{:variables path
                      :levels (mapv #(variable-level (get variables-by-id %)) path)
                      :frontier {:variable variable
                                 :level (variable-level (get variables-by-id variable))
                                 :faults reason}}]))))]
      (vec (walk start [start])))))

(defn unflagged-fault-sinks
  "Required variables that are faulty (not retained, refused) but carry no
   flag, and have no faulty required child. DPS-1 s4's example starts here: an
   A5 belief missing because the A0 tables are missing raises no flag
   (SILENT needs known parents), yet it is the diagnosis to report."
  [model unit unit-flags]
  (let [variables-by-id (into {} (map (juxt :id identity)) (:variables model))
        flagged (set (map :variable unit-flags))
        faulty? (fn [id] (and (required-in-unit? unit id)
                              (seq (explanatory-faults variables-by-id unit unit-flags id))))
        children (reduce (fn [m {:keys [from to]}] (update m from (fnil conj []) to))
                         {} (:arrows model))]
    (for [{:keys [id]} (:variables model)
          :when (and (faulty? id) (not (flagged id))
                     (not-any? faulty? (get children id [])))]
      id)))

(defn explanations-for-unit [model unit unit-flags]
  (let [level-of (fn [variable]
                   (variable-level (first (filter #(= variable (:id %)) (:variables model)))))]
    (vec
     (concat
      (for [[variable flags] (group-by :variable unit-flags)]
        {:variable variable
         :level (level-of variable)
         :flag-kinds (vec (distinct (map :kind flags)))
         :paths (explanation-paths model unit unit-flags variable)})
      (for [variable (unflagged-fault-sinks model unit unit-flags)]
        {:variable variable
         :level (level-of variable)
         :flag-kinds []
         :start :unflagged-fault
         :paths (explanation-paths model unit unit-flags variable)})))))

(defn attach-flags [unit variables flags]
  (let [levels (sort-by name (set (map variable-level variables)))
        unit-flags (filter #(some #{(:id unit)} (:unit-ids %)) flags)]
    (assoc unit
           :levels-report
           (into (sorted-map)
                 (for [level levels
                       :let [summary (level-summary variables (:cells unit) level)
                             fs (vec (filter #(= level (:level %)) unit-flags))]]
                   [level (assoc summary :flags fs)]))
           :flags (vec unit-flags))))

(defn attach-explanations [model unit]
  (assoc unit :explanations (explanations-for-unit model unit (:flags unit))))

(defn evaluate
  "MODEL + LOCATORS + materialised UNITS -> layered health report. Optional
   BUCKETS are ordered maps {:id :unit-ids :complete?}; PAIRS declare keyed
   equality checks. No source availability field is consulted."
  [{:keys [model locators units buckets pairs]}]
  (assert-acyclic! model)
  (let [variables (:variables model)
        normalized (mapv #(normalize-unit variables %) units)
        buckets (buckets-for normalized buckets)
        pairs (or pairs (:pairs model) [])
        flags (vec (concat (blind-flags variables locators normalized)
                           (silent-flags model variables normalized buckets)
                           (dropped-flags variables normalized buckets)
                           (diverged-flags variables normalized pairs)))]
    {:thresholds thresholds
     :units (mapv #(->> (attach-flags % variables flags)
                        (attach-explanations model))
                  normalized)
     :flags flags
     :flags-by-kind (frequencies (map :kind flags))}))
