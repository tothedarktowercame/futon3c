(ns futon3c.diagramprover.causal.check-wm-causal-deprecation-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]))

(load-file "scripts/check_wm_causal_deprecation.clj")

(def checker (the-ns 'scripts.check-wm-causal-deprecation))
(def audit! (ns-resolve checker 'audit!))
(def require-marker! (ns-resolve checker 'require-marker!))
(def marker (var-get (ns-resolve checker 'marker)))

(deftest inventory-is-marked-and-circus-is-not
  (let [result (audit!)]
    (is (pos? (:commented result)))
    (is (pos? (:sibling-artefacts result)))
    (is (pos? (:circus-protected result)))))

(deftest missing-header-bad-case-is-refused
  (let [source "/home/joe/code/futon3c/scripts/wm_chart.clj"
        dir (.toFile (java.nio.file.Files/createTempDirectory
                      "wm-deprecation" (make-array java.nio.file.attribute.FileAttribute 0)))
        copy (io/file dir "wm_chart.clj")]
    (try
      (spit copy (str/replace (slurp source) marker ""))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo
                            #"deprecated artefact lacks marker"
                            (require-marker! (.getPath copy))))
      (finally
        (io/delete-file copy true)
        (io/delete-file dir true)))))
