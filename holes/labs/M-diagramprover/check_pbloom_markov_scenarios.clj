#!/usr/bin/env bb
(require '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.pprint :as pprint])

(def here (.getParentFile (io/file *file*)))
(def scenarios-file (io/file here "pbloom-markov-scenarios-v1.edn"))
(def receipt-file (io/file here "pbloom-markov-scenario-receipt-v1.edn"))

(defn fail! [message data]
  (throw (ex-info message data)))

(defn probability? [x]
  (and (number? x) (<= 0 x 1)))

(defn validate-kernel! [{:keys [from to p1-given] :as kernel}]
  (when-not (and from to (= 2 (count p1-given)) (every? probability? p1-given))
    (fail! "invalid binary stochastic kernel" {:kernel kernel}))
  kernel)

(defn push
  "Apply a binary stochastic kernel to p(input=1)."
  [p-input {:keys [p1-given] :as kernel}]
  (validate-kernel! kernel)
  (let [[p1-given-0 p1-given-1] p1-given]
    (+ (* (- 1 p-input) p1-given-0)
       (* p-input p1-given-1))))

(defn run-chain [intervention kernels]
  (reduce push intervention kernels))

(defn probability-at [intervention kernels node]
  (loop [p intervention
         remaining kernels]
    (if-let [kernel (first remaining)]
      (let [p-next (push p kernel)]
        (if (= node (:to kernel))
          p-next
          (recur p-next (rest remaining))))
      (fail! "node is not downstream in scenario chain" {:node node}))))

(defn decimal [x]
  (double x))

(defn scenario-result [[scenario {:keys [provenance kernels harm-kernel]}]]
  (when-not (= :illustrative-assumption provenance)
    (fail! "scenario input must not masquerade as an observation"
           {:scenario scenario :provenance provenance}))
  (doseq [kernel (conj (vec kernels) harm-kernel)]
    (validate-kernel! kernel))
  (let [benefit-0 (run-chain 0 kernels)
        benefit-1 (run-chain 1 kernels)
        downstream-0 (probability-at 0 kernels :C5)
        downstream-1 (probability-at 1 kernels :C5)
        harm-0 (push downstream-0 harm-kernel)
        harm-1 (push downstream-1 harm-kernel)]
    [scenario
     {:benefit {:do-collaboration-0 (decimal benefit-0)
                :do-collaboration-1 (decimal benefit-1)
                :delta-p-bloom (decimal (- benefit-1 benefit-0))}
      :harm {:do-collaboration-0 (decimal harm-0)
             :do-collaboration-1 (decimal harm-1)
             :delta (decimal (- harm-1 harm-0))}}]))

(defn assert-planted-controls! []
  (try
    (validate-kernel! {:from :X :to :Y :p1-given [0 6/5]})
    (fail! "invalid-kernel plant was accepted" {})
    (catch clojure.lang.ExceptionInfo e
      (when-not (= "invalid binary stochastic kernel" (.getMessage e))
        (throw e))))
  (when-not (= 3/8 (push 1/2 {:from :X :to :Y :p1-given [1/4 1/2]}))
    (fail! "finite-kernel composition control failed" {})))

(let [spec (edn/read-string (slurp scenarios-file))
      _ (assert-planted-controls!)
      results (into (sorted-map) (map scenario-result (:scenarios spec)))
      deltas (map #(get-in results [% :benefit :delta-p-bloom])
                  [:conservative :central :optimistic])
      receipt
      {:schema :futon.diagramprover/pbloom-markov-scenario-receipt-v1
       :generated-by "bb holes/labs/M-diagramprover/check_pbloom_markov_scenarios.clj"
       :inputs "holes/labs/M-diagramprover/pbloom-markov-scenarios-v1.edn"
       :standing :scenario-calculated-not-empirically-estimated
       :semantics {:category "finite stochastic kernels (FinStoch instance)"
                   :composition "matrix multiplication, specialised to binary states"
                   :copy "C5 is copied into separate benefit and harm continuations"
                   :discard "unreported intermediate states are marginalised"
                   :intervention "C1 is deterministically fixed to 0 or 1"}
       :results results
       :range {:delta-p-bloom [(apply min deltas) (apply max deltas)]}
       :checks {:all-kernels-normalised true
                :planted-invalid-probability-rejected true
                :binary-composition-control true
                :benefit-deltas-ordered (= deltas (sort deltas))
                :benefit-and-harm-not-collapsed true}
       :interpretation "The numbers are consequences of published illustrative assumptions. They are neither observations nor forecasts."}
      pinned (edn/read-string (slurp receipt-file))]
  (when-not (get-in receipt [:checks :benefit-deltas-ordered])
    (fail! "scenario benefit deltas are not ordered" {:deltas deltas}))
  (when-not (= receipt pinned)
    (fail! "pinned Markov scenario receipt is stale"
           {:computed receipt :pinned pinned}))
  (pprint/pprint receipt))
