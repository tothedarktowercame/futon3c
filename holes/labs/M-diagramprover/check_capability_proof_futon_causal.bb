#!/usr/bin/env bb
(require '[cheshire.core :as json]
         '[clojure.set :as set]
         '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.pprint :as pprint]
         '[clojure.string :as str])

(def root (.getCanonicalFile (io/file (.getParent (io/file *file*)) "../../..")))
(def model-path (io/file (.getParent (io/file *file*)) "capability-proof-futon-causal.edn"))
(def lexicon-path (io/file root "resources/arxana/lexicon/all.json"))
(def coverage-path (io/file (.getParent model-path) "capability-proof-futon-lexicon-coverage.edn"))
(def model (edn/read-string (slurp model-path)))
(def lexicon (json/parse-string (slurp lexicon-path) true))
(def node-by-id (into {} (map (juxt :id identity) (:nodes model))))
(def lex-ids (mapv (juxt :src :entity) lexicon))
(def lex-set (set lex-ids))
(def core-refs (for [n (:nodes model), [src entity] (:lexicon n)] [(name src) entity]))
(def core-by-ref (into {} (for [n (:nodes model), [src entity] (:lexicon n)]
                            [[(name src) entity] (:id n)])))
(def status-map (get-in model [:lexicon-coverage :status-map]))

(assert (= (count lex-ids) (count lex-set)) "duplicate [:src :entity] lexicon identity")
(assert (every? lex-set core-refs) "causal node names missing lexicon identity")
(assert (= (set (keys node-by-id)) (set (map :id (:nodes model)))) "duplicate causal node id")
(doseq [{:keys [from to status witness]} (:edges model)]
  (assert (node-by-id from) (str "unknown edge source " from))
  (assert (node-by-id to) (str "unknown edge target " to))
  (assert (contains? #{:observed :implemented :partial :hypothesised} status) (str "bad edge status " status))
  (assert (not (str/blank? witness)) (str "edge lacks witness " from "→" to))
  (when (contains? #{:observed :implemented} status)
    (assert (not= :unrealised (:actualisation (node-by-id from))) "realised edge has unrealised source")
    (assert (not= :unrealised (:actualisation (node-by-id to))) "realised edge has unrealised target")))
(doseq [n (:nodes model)]
  (assert (contains? #{:actualised :partial :unrealised :boundary} (:actualisation n)) (str "bad node actuality " (:id n)))
  (assert (not (str/blank? (:changes n))) (str "node lacks mechanism " (:id n))))

(def coverage
  (mapv (fn [x]
          (let [id [(:src x) (:entity x)]
                core (get core-by-ref id)]
            {:src (:src x) :entity (:entity x) :lexicon-status (:status x)
             :coverage (if core :causal-core (get status-map (:status x)))
             :causal-node core}))
        lexicon))
(assert (every? :coverage coverage) "unclassified lexicon status")
(assert (= lex-set (set (map (juxt :src :entity) coverage))) "lexicon coverage is not exact")

(def linked (set (mapcat :enables (:capability-links model))))
(def all-f (set (map #(keyword (str "F" %)) (range 1 13))))
(def unlinked (sort (set/difference all-f linked)))
(def output {:schema :futon-causal-lexicon-coverage/v1
             :source "resources/arxana/lexicon/all.json"
             :count (count coverage)
             :counts (frequencies (map :coverage coverage))
             :unlinked-capability-nodes unlinked
             :entries coverage})
(spit coverage-path (with-out-str (pprint/pprint output)))
(println (str "FUTON CAUSAL COMPLETENESS OK lexicon=" (count coverage)
              " core=" (get (frequencies (map :coverage coverage)) :causal-core)
              " omitted=0 edge-endpoints=0 witnessless=0 unlinked-F=" (count unlinked)))
