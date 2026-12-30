(ns futon3c.wm.run4-report-service-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [futon2.aif.c-fold-config :as digest]
            [futon3c.wm.run4-report-service :as sut]))

(deftest missing-durable-evidence-is-incomplete-not-success
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "run4-report" (make-array java.nio.file.attribute.FileAttribute 0)))
        casting {:author "zai-2" :reviewer "codex-12" :repair-reviewer "codex-17"}
        pin-text "{:pin true}"
        pin-sha (digest/sha256 pin-text)
        manifest {:schema :wm/run4-series-pin-v1 :series-id "s" :casting casting
                  :trials [{:ordinal 1 :trial-id "t" :attempt-id "a"
                            :pin-sha256 pin-sha :packet {:path "pin"}}]}
        mf (java.io.File. root "series.edn")]
    (try
      (spit mf (pr-str manifest))
      (spit (io/file root "pin") pin-text)
      (let [text (slurp mf)
            token (apply str (repeat 64 "b"))
            config {:run4 {:enabled? true :operator "Joe" :bearer-token token
                           :source-root (.getPath root) :source-allowlist #{"pin"}
                           :admission-root (.getPath root)
                           :resolve-mission identity :action-admissible? identity
                           :casting casting :pin-root (.getPath root) :pin-allowlist #{"pin"}
                                   :acceptance {:control-map-root (.getPath root)
                                                :control-map-ref "missing.edn"}
                                   :series {:manifest-root (.getPath root)
                                            :manifest-ref "series.edn"
                                            :manifest-sha256 (digest/sha256 text)
                                            :manifest-allowlist #{"series.edn"}
                                            :controller-root (.getPath root)
                                            :visibility-root (.getPath root)}}}
            r (sut/report! config {"authorization" (str "Bearer " token)})]
        (is (= :incomplete-durable-evidence (:decision r)))
        (is (false? (:accepted? r))))
      (finally (doseq [f (reverse (file-seq root))] (io/delete-file f true))))))

(deftest authentication-precedes-filesystem-authority-reads
  (is (= :run4-disabled
         (:reason (try (sut/report! {} {}) nil
                       (catch clojure.lang.ExceptionInfo e (ex-data e)))))))
