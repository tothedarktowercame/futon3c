(ns ^{:clj-kondo/config
      '{:linters
        {:unresolved-symbol
         {:exclude [(clojure.core.logic.pldb/db-rel)
                    (clojure.core.logic/fresh)
                    (clojure.core.logic/run*)]}}}}
  futon3c.logic.cascade-live-admission-invariants
  "Offline VERIFY model for Cascade Live admission semantics.

  An abstract trace is asserted into a core.logic pldb.  The design is
  verified only when the conforming witness has zero violations and one
  isolated adversarial trace per invariant is caught.  This namespace does
  not read or mutate the live dispatcher."
  (:require [clojure.core.logic :as l]
            [clojure.core.logic.pldb :as pldb]))

(pldb/db-rel requesto aid mission author)
(pldb/db-rel hole-witnesso aid hole)
(pldb/db-rel benefit-witnesso aid benefit)
(pldb/db-rel source-pins-valido aid)
(pldb/db-rel reviewo aid reviewer step)
(pldb/db-rel admito aid mission step)
(pldb/db-rel surfaceo aid mission step)
(pldb/db-rel checkouto aid mission step mode)

(declare requesto hole-witnesso benefit-witnesso source-pins-valido
         reviewo admito surfaceo checkouto)

(defn build-db
  "Assert an abstract admission trace into a pldb fact database."
  [trace]
  (reduce
   (fn [db {:keys [kind admission mission author hole benefit reviewer step
                   source-pins-valid? mode]}]
     (case kind
       :request (pldb/db-fact db requesto admission mission author)
       :hole-witness (pldb/db-fact db hole-witnesso admission hole)
       :benefit-witness (pldb/db-fact db benefit-witnesso admission benefit)
       :source-pins (cond-> db source-pins-valid?
                      (pldb/db-fact source-pins-valido admission))
       :review (pldb/db-fact db reviewo admission reviewer step)
       :admit (pldb/db-fact db admito admission mission step)
       :surface (pldb/db-fact db surfaceo admission mission step)
       :checkout (pldb/db-fact db checkouto admission mission step mode)
       db))
   pldb/empty-db
   trace))

(defn- has-holeo [aid] (l/fresh [hole] (hole-witnesso aid hole)))
(defn- has-benefito [aid] (l/fresh [benefit] (benefit-witnesso aid benefit)))
(defn- has-valid-pinso [aid] (source-pins-valido aid))
(defn- surfacedo [aid mission] (l/fresh [step] (surfaceo aid mission step)))
(defn- matching-admissiono [aid mission]
  (l/fresh [step] (admito aid mission step)))

(defn q-admitted-without-hole [db]
  (pldb/with-db db
    (l/run* [q]
      (l/fresh [aid mission step]
        (admito aid mission step)
        (l/nafc has-holeo aid)
        (l/== q {:admission aid :mission mission :violation :missing-hole-witness})))))

(defn q-admitted-without-benefit [db]
  (pldb/with-db db
    (l/run* [q]
      (l/fresh [aid mission step]
        (admito aid mission step)
        (l/nafc has-benefito aid)
        (l/== q {:admission aid :mission mission :violation :missing-benefit-witness})))))

(defn q-admitted-without-valid-source-pins [db]
  (pldb/with-db db
    (l/run* [q]
      (l/fresh [aid mission step]
        (admito aid mission step)
        (l/nafc has-valid-pinso aid)
        (l/== q {:admission aid :mission mission :violation :source-pins-not-valid})))))

(defn- independent-review-before?
  [db aid admit-step]
  (let [authors (pldb/with-db db (l/run* [author] (l/fresh [mission]
                                                       (requesto aid mission author))))
        reviews (pldb/with-db db (l/run* [q] (l/fresh [reviewer review-step]
                                                (reviewo aid reviewer review-step)
                                                (l/== q [reviewer review-step]))))]
    (boolean
     (some (fn [[reviewer review-step]]
             (and (< review-step admit-step)
                  (every? #(not= reviewer %) authors)))
           reviews))))

(defn q-admitted-without-independent-review [db]
  (->> (pldb/with-db db
         (l/run* [q]
           (l/fresh [aid mission step]
             (admito aid mission step)
             (l/== q [aid mission step]))))
       (keep (fn [[aid mission step]]
               (when-not (independent-review-before? db aid step)
                 {:admission aid :mission mission
                  :violation :independent-review-not-before-admission})))
       vec))

(defn q-admission-not-on-surface [db]
  (pldb/with-db db
    (l/run* [q]
      (l/fresh [aid mission step]
        (admito aid mission step)
        (l/nafc surfacedo aid mission)
        (l/== q {:admission aid :mission mission :violation :admission-not-on-surface})))))

(defn q-mutating-checkout-without-admission [db]
  (pldb/with-db db
    (l/run* [q]
      (l/fresh [aid mission step]
        (checkouto aid mission step :mutating)
        (l/nafc matching-admissiono aid mission)
        (l/== q {:admission aid :mission mission
                 :violation :mutating-checkout-without-admission})))))

(defn query-violations
  "Return every invariant category; empty vectors mean that category holds."
  [db]
  {:hole-witness (q-admitted-without-hole db)
   :benefit-witness (q-admitted-without-benefit db)
   :source-pins (q-admitted-without-valid-source-pins db)
   :independent-review (q-admitted-without-independent-review db)
   :surface-projection (q-admission-not-on-surface db)
   :checkout-correspondence (q-mutating-checkout-without-admission db)})

(defn violations? [violations]
  (boolean (some (comp seq val) violations)))

(def witness-trace
  [{:kind :request :admission :admission/a1 :mission :mission/m1 :author :agent/alice}
   {:kind :hole-witness :admission :admission/a1 :hole :hole/h1}
   {:kind :benefit-witness :admission :admission/a1 :benefit :benefit/b1}
   {:kind :source-pins :admission :admission/a1 :source-pins-valid? true}
   {:kind :review :admission :admission/a1 :reviewer :agent/bob :step 4}
   {:kind :admit :admission :admission/a1 :mission :mission/m1 :step 5}
   {:kind :surface :admission :admission/a1 :mission :mission/m1 :step 6}
   {:kind :checkout :admission :admission/a1 :mission :mission/m1 :step 7 :mode :mutating}])

(defn- without-kind [kind]
  (vec (remove #(= kind (:kind %)) witness-trace)))

(def adversarial-traces
  {:hole-witness (without-kind :hole-witness)
   :benefit-witness (without-kind :benefit-witness)
   :source-pins (without-kind :source-pins)
   :independent-review (mapv #(if (= :review (:kind %))
                                (assoc % :reviewer :agent/alice)
                                %)
                             witness-trace)
   :surface-projection (without-kind :surface)
   :checkout-correspondence (mapv #(if (= :checkout (:kind %))
                                     (assoc % :admission :admission/unadmitted)
                                     %)
                                  witness-trace)})

(defn run-verify
  "Self-validating design report: clean witness and one caught plant per law."
  []
  (let [witness-violations (query-violations (build-db witness-trace))
        adversarial (into {}
                          (map (fn [[category trace]]
                                 (let [violations (query-violations (build-db trace))]
                                   [category {:caught? (boolean (seq (get violations category)))
                                              :hits (get violations category)
                                              :other-hits (into {} (filter (comp seq val)
                                                                           (dissoc violations category)))}]))
                               adversarial-traces))]
    {:verified? (and (not (violations? witness-violations))
                     (every? (fn [[_ {:keys [caught? other-hits]}]]
                               (and caught? (empty? other-hits)))
                             adversarial))
     :witness {:clean? (not (violations? witness-violations))
               :violations witness-violations}
     :adversarial adversarial
     :summary {:n-invariants (count adversarial-traces)
               :all-isolated-plants-caught?
               (every? (fn [[_ {:keys [caught? other-hits]}]]
                         (and caught? (empty? other-hits)))
                       adversarial)}}))
