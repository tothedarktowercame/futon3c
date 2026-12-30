(ns futon3c.wm.run4-trusted-entry-test
  (:require [clojure.test :refer [deftest is]]
            [futon3c.wm.run4-trusted-entry :as sut]))

(def token (apply str (repeat 64 "a")))
(def casting {:author "codex-10" :reviewer "codex-17"
              :repair-reviewer "codex-1"})
(def auth {"authorization" (str "Bearer " token)})

(defn- with-fixture [f]
  (let [root (System/getProperty "java.io.tmpdir")]
    (f {:config {:run4 {:enabled? true :operator "Joe" :bearer-token token
                        :casting casting :pin-root root :source-root root
                        :admission-root root :pin-allowlist #{"pin.edn"}
                        :source-allowlist #{"source.md"}
                        :resolve-mission identity :action-admissible? identity}}})))

(deftest authentication-is-a-read-only-principal-check
  (with-fixture
    (fn [{:keys [config]}]
      (is (= {:ok true :principal "Joe" :boundary :trusted-serving-context}
             (sut/authenticate config auth)))
      (is (= :run4-disabled (:error (sut/authenticate {} auth))))
      (is (= :run4-file-authority-invalid
             (:error (sut/authenticate (assoc-in config [:run4 :source-allowlist] []) auth)))))))

(deftest credential-configuration-and-header-are-strict
  (with-fixture
    (fn [{:keys [config]}]
      (doseq [bad [(assoc-in config [:run4 :enabled?] :yes)
                   (assoc-in config [:run4 :bearer-token] (apply str (repeat 64 " ")))
                   (assoc-in config [:run4 :bearer-token] "change-me")
                   (assoc-in config [:run4 :bearer-token] (apply str (repeat 64 "A")))]]
        (is (= :run4-credential-configuration-invalid
               (:error (sut/authenticate bad auth)))))
      (doseq [headers [{} {"authorization" token}
                       {"authorization" (str "bearer " token)}
                       {"authorization" 42}]]
        (is (= :run4-authentication-failed
               (:error (sut/authenticate config headers))))))))
