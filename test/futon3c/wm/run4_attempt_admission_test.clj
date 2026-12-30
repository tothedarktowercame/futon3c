(ns futon3c.wm.run4-attempt-admission-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [futon2.aif.c-fold-config :as digest]
            [futon3c.wm.run4-attempt-admission :as sut]))

(def attempt-identity
  {:series-id "RUN4-2026-09-10" :trial-id :outer-loop-successor
   :pin-sha256 (apply str (repeat 64 "a"))
   :casting {:author "codex-10" :reviewer "codex-17"
             :repair-reviewer "codex-1"}})

(def request {:attempt-id "attempt-1" :identity attempt-identity})

(defn delete-tree! [root]
  (doseq [f (reverse (file-seq root))] (io/delete-file f true)))

(defn with-store [f]
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "run4-admission"
                       (make-array java.nio.file.attribute.FileAttribute 0)))]
    (try (f (.getPath root)) (finally (delete-tree! root)))))


(defn- write-history! [root click]
  (let [dir (doto (io/file root (:attempt-id request)) .mkdir)
        {:keys [series-id trial-id pin-sha256 casting]} attempt-identity
        reservation (assoc request :schema :wm/run4-attempt-reservation-v1
                           :content-sha256
                           (digest/sha256 (pr-str [series-id trial-id pin-sha256 casting])))]
    (spit (io/file dir "reservation.edn") (pr-str reservation))
    (when click
      (spit (io/file dir "click-result.edn")
            (pr-str {:schema :wm/run4-attempt-click-result-v1
                     :attempt-id (:attempt-id request) :click click})))
    dir))

(deftest historical-admission-is-read-only
  (doseq [[click state] [[nil :reconciliation-required]
                         [{:click-id "click-1" :started-at "2026-09-10T00:00:00Z"} :click-recorded]
                         [{:rejected :already-running :click-id "other"} :busy-rejected]]]
    (with-store
      (fn [root]
        (write-history! root click)
        (let [result (sut/read-existing! root request)]
          (is (:ok result))
          (is (false? (:new? result)))
          (is (= state (get-in result [:admission :state])))
          (is (= click (get-in result [:admission :result :click])))
          (is (not (.exists (io/file root ".admission.lock")))))))))

(deftest missing-conflicting-or-corrupt-history-cannot-create-an-admission
  (with-store
    (fn [root]
      (is (thrown? clojure.lang.ExceptionInfo (sut/read-existing! root request)))
      (is (empty? (.listFiles (io/file root))))
      (let [dir (write-history! root nil)
            file (io/file dir "reservation.edn")]
        (is (= :run4-attempt-content-conflict
               (:error (sut/read-existing! root (assoc-in request [:identity :trial-id] :other)))))
        (spit file "broken")
        (is (thrown? clojure.lang.ExceptionInfo (sut/read-existing! root request)))
        (is (= "broken" (slurp file)))
        (is (not (.exists (io/file root ".admission.lock"))))))))
