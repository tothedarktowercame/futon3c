(ns futon3c.wm.run4-http-boundary-test
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [futon3c.transport.http :as http]
            [futon3c.test-support.wm-click :refer [fixture-authority]]
            [futon3c.agency.registry :as registry]
            [futon3c.wm.r10-click-adapter :as r10]
            [futon3c.wm.ordinary-click-budget :as budget]
            [futon3c.wm.runner-service :as service]))

(defn delete-tree! [root]
  (doseq [f (reverse (file-seq root))] (io/delete-file f true)))

(defn request [payload headers]
  {:request-method :post :uri "/api/alpha/wm/click"
   :headers headers
   :body (java.io.ByteArrayInputStream.
          (.getBytes (json/generate-string payload) "UTF-8"))})


(def pin-ref "holes/labs/wm-contract/runs/RUN4-U88-codex20-v2-2026-09-11/task-pin.edn")

(deftest pinned-requests-refuse-before-any-admission
  (let [handler (http/make-handler {})
        calls (atom [])
        entered (fn [& _]
                  (swap! calls conj :entered)
                  (throw (ex-info "Unexpected admission" {})))]
    (with-redefs [service/admit-ordinary-click-trigger! entered
                  service/admit-run-id! entered
                  service/prepare-ordinary-click-opts entered
                  service/cast-preflight-refusal entered
                  registry/reset-session! entered
                  budget/consume! entered
                  service/click! entered
                  r10/commissioned-click! entered]
      (doseq [commissioned? [false true]
              ref [pin-ref "" nil "../invalid.edn" 42]]
        ;; The pin is the only RUN4 marker. Stripping it would admit an
        ;; otherwise ordinary request or pass it to the commissioned adapter.
        (let [payload (cond-> {:run4-pin-ref ref}
                        commissioned? (assoc :r10-commissioned true))
              response (handler (request payload {}))
              body (json/parse-string (:body response) true)]
          (is (= 400 (:status response)))
          (is (= "wm-click-run4-pin-refused" (:error body)))
          (is (= ["run4-pin-ref"] (get-in body [:details :fields])))
          (is (empty? @calls)))))))

(deftest legacy-and-single-flight-responses-are-preserved
  (let [handler (http/make-handler {})
        calls (atom [])]
    (with-redefs [service/click! (fn [opts]
                                   (swap! calls conj opts)
                                   {:started true})
                  service/prepare-ordinary-click-opts identity
                  service/cast-preflight-refusal (constantly nil)
                  registry/reset-session! (constantly {:ok true})]
      (is (= 200 (:status (handler (request {:author "legacy"
                                             :aligned-authority fixture-authority} {})))))
      (is (= [{:author "legacy"
                :trigger :duree-click-on-demand
                :wm/aligned-authority fixture-authority
                :acceptance-payload {:author "legacy" :aligned-authority fixture-authority}
                :issuer-provenance {:status :present :identity :caller-unknown
                                    :source :wm-click-http-boundary}}] (mapv #(dissoc % :ordinary-click/issue! :cast-refresh) @calls)))
      (is (fn? (:ordinary-click/issue! (first @calls)))))
    (with-redefs [service/click! (constantly {:rejected :already-running})
                  service/prepare-ordinary-click-opts identity
                  service/cast-preflight-refusal (constantly nil)
                  registry/reset-session! (constantly {:ok true})]
      (is (= 409 (:status (handler (request {:aligned-authority fixture-authority} {}))))))))

(deftest unsupported-ordinary-trigger-refuses-before-click-or-ration-side-effects
  (let [handler (http/make-handler {})
        clicks (atom 0)
        rations (atom 0)
        before @service/!status
        run-root (.toFile (java.nio.file.Files/createTempDirectory
                           "unsupported-ordinary-trigger-http-"
                           (make-array java.nio.file.attribute.FileAttribute 0)))]
    (try
      (with-redefs [service/click! (fn [_] (swap! clicks inc))
                    budget/consume!
                    (fn [& _] (swap! rations inc))]
        (let [response (handler
                        (request {:aligned-authority fixture-authority
                                  :trigger "custom-operator-trigger"
                                  :run-id (.getPath (io/file run-root "must-not-exist"))}
                                 {}))
              body (json/parse-string (:body response) true)]
          (is (= 400 (:status response)) (pr-str body))
          (is (= "wm-click-trigger-unsupported" (:error body)))
          (is (= "custom-operator-trigger" (:trigger (:details body))))
          (is (zero? @clicks) "click! was never reached, so no id can exist")
          (is (zero? @rations) "the ration ledger callback was never reached")
          (is (= before @service/!status) "running state was not published")
          (is (empty? (seq (.listFiles run-root))) "no run record was created")))
      (finally (delete-tree! run-root)))))
