#!/usr/bin/env bb
(require '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.string :as str])

(def here (.getParent (io/file *file*)))
(def model (edn/read-string (slurp (io/file here "capability-proof-futon-causal.edn"))))
(def coverage (edn/read-string (slurp (io/file here "capability-proof-futon-lexicon-coverage.edn"))))
(def out (or (first *command-line-args*)
             (str (System/getProperty "user.home") "/code/futon3/holes/capability-proof-futon-causal.md")))
(def by-id (into {} (map (juxt :id identity) (:nodes model))))
(defn esc [x] (str/replace (str x) "|" "\\|"))
(defn ids [xs] (str/join ", " (map name xs)))
(def lines
  (concat
   ["# FUTON causal capability model — lexicon-first projection" ""
    "> GENERATED from `capability-proof-futon-causal.edn`; do not edit this projection."
    "> This mechanism layer complements, and does not replace, `capability-proof-futon.edn`." ""
    "## Reading" ""
    "The capability proof says **what FUTON can warrant**. This model says **what changes what**, by which mechanism, and whether that mechanism is actualised, partial, unrealised, or deliberately outside the machine boundary." ""
    "## Causal spine" "" "```mermaid" "flowchart LR"
    "  OW[Operator world] --> OT[Operator turn]"
    "  EV[Evidence] --> LU[驴] --> XI[象] --> GO[狗] --> MA[馬] --> AG[Agency] --> EV"
    "  EV --> GI[Giraffe] --> WM[War Machine] --> GO"
    "  EV --> CL[Cascade Live] --> WM"
    "  EV -. proposed .-> X2[象-2000] -.-> CL"
    "  CL --> DP[DiagramProver] --> CP[Capability proof]"
    "  EV --> CP" "```" ""
    "## Mechanism-bearing terms" ""
    "| Term | Actualisation | What it changes | Lexicon identity |"
    "|---|---|---|---|"]
   (for [n (:nodes model)]
     (str "| **" (esc (:label n)) "** | " (name (:actualisation n)) " | "
          (esc (:changes n)) " | "
          (if (seq (:lexicon n))
            (str/join ", " (map (fn [[s e]] (str (name s) "/" e)) (:lexicon n)))
            (str "—" (when (:lexicon-gap n) (str " **gap:** " (:lexicon-gap n))))) " |"))
   ["" "## Causal mechanisms" ""
    "| Cause | Mechanism | Effect | Status | Witness |"
    "|---|---|---|---|---|"]
   (for [e (:edges model)]
     (str "| " (esc (:label (by-id (:from e)))) " | `" (name (:mechanism e)) "` | "
          (esc (:label (by-id (:to e)))) " | " (name (:status e)) " | " (esc (:witness e)) " |"))
   ["" "## Capability links" ""
    "| Mechanism node | Enables capability claims | Current status |"
    "|---|---|---|"]
   (for [x (:capability-links model)]
     (str "| " (:label (by-id (:node x))) " | " (ids (:enables x)) " | " (name (:status x)) " |"))
   ["" "## Lexicon completeness" ""
    (str "The canonical lexicon contains **" (:count coverage) "** identities. The generated inventory classifies all of them exactly once: **"
         (get-in coverage [:counts :causal-core] 0) " causal-core**, **"
         (get-in coverage [:counts :actualised-support] 0) " actualised-support**, **"
         (get-in coverage [:counts :partial-support] 0) " partial-support**, **"
         (get-in coverage [:counts :unrealised-support] 0) " unrealised-support**, and **"
         (get-in coverage [:counts :retired-context] 0) " retired-context**.")
    ""
    (str "Capability nodes without a direct mechanism link: **"
         (if (seq (:unlinked-capability-nodes coverage))
           (ids (:unlinked-capability-nodes coverage)) "none")
         "**. This is deliberately reported rather than silently treated as complete.")
    ""
    "The check fails on an omitted or duplicate lexicon identity, an unknown edge endpoint, a witnessless edge, an actualised edge through an unrealised node, or an unrecognised actuality/status class."
    "" "## Proof-path receipt" ""]
   (for [[k v] (:proof-path model)]
     (str "- **" (name k)":** " (if (sequential? v) (str/join "; " v) v)))
   [""]))
(spit out (str/join "\n" lines))
(println "rendered ->" out)
