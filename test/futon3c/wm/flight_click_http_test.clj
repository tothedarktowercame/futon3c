(ns futon3c.wm.flight-click-http-test
  "Exercise the HTTP boundary without starting a worker or spending a ration."
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is testing]]
            [futon3c.agency.registry :as registry]
            [futon3c.transport.http :as http]
            [futon3c.wm.ordinary-click-budget :as budget]
            [futon3c.wm.r10-click-adapter :as r10]
            [futon3c.wm.runner-service :as service]))

(defn- request [payload]
  {:request-method :post :uri "/api/alpha/wm/click" :headers {}
   :body (java.io.ByteArrayInputStream. (.getBytes (json/generate-string payload) "UTF-8"))})

(defn- observe-http [payload]
  (let [root (System/getProperty "java.io.tmpdir")
        handler (http/make-handler
                 {:run4 {:enabled? true :operator "Joe" :bearer-token (apply str (repeat 64 "b"))
                         :casting {:author "a" :reviewer "b" :repair-reviewer "c"}
                         :pin-root root :source-root root :admission-root root
                         :pin-allowlist #{"pin.edn"} :source-allowlist #{"source.md"}
                         :resolve-mission identity :action-admissible? identity}})
        calls (atom [])
        record (fn [key value] (fn [& _] (swap! calls conj key) value))
        admit service/admit-ordinary-click-trigger!
        response
        (with-redefs [service/admit-ordinary-click-trigger!
                      (fn [opts] (swap! calls conj :trigger) (admit opts))
                      service/prepare-ordinary-click-opts
                      (fn [opts] (swap! calls conj :cast)
                        (assoc opts :author "a" :reviewer "b" :repair-reviewer "c"))
                      service/cast-preflight-refusal (record :preflight nil)
                      registry/reset-session! (record :reset {:ok true})
                      budget/consume! (record :ration nil)
                      service/click! (fn [opts]
                                       (swap! calls conj :click)
                                       ((:ordinary-click/issue! opts) "fixture" "fixture-time")
                                       {:started true})
                      r10/commissioned-click! (record :commissioned {:started true})]
          (handler (request payload)))]
    {:status (:status response) :body (json/parse-string (:body response) true)
     :calls @calls}))

(defn- check-refused [payload fields]
  (let [{:keys [status body calls]} (observe-http payload)]
    (is (= 400 status))
    (is (= "wm-click-hand-target-refused" (:error body)))
    (is (= fields (get-in body [:details :fields])))
    (is (empty? calls) (pr-str calls))))

(deftest supplied-task-refused-before-admission
  (check-refused {:task "M-x"} ["task"])
  (check-refused {:task nil :trigger "unsupported"} ["task"]))

(deftest flight-refused-before-decoding
  (doseq [text [(pr-str {:target "M-x" :wants [:exit/a]}) "{" ""]]
    (check-refused {:flight-edn text} ["flight-edn"]))
  (check-refused {:flight {:target "M-x"}} ["flight"])
  (check-refused {:flight-edn "{" :flight {} :task "M-x"} ["task" "flight-edn" "flight"]))

(deftest ordinary-payload-still-reaches-trigger-admission
  (let [{:keys [status calls]} (observe-http {:trigger "duree-click-on-demand"})]
    (is (= 200 status))
    (is (= [:trigger :cast :preflight :reset :reset :reset :click :ration] calls))))

(deftest separate-admission-contracts-retained
  (testing "R10 dispatch receives only commissioned inputs"
    (let [{:keys [status calls]} (observe-http {:r10-commissioned true :task "M-x"
                                               :flight-edn "{:target \"M-x\" :wants []}"})]
      (is (= 200 status))
      (is (= [:commissioned] calls))))
  (testing "RUN4 rejects unlisted request keys under its own contract"
    (doseq [extra [{:task "M-x"} {:flight-edn "{"} {:flight {}}]]
      (let [{:keys [status body calls]} (observe-http (assoc extra :run4-pin-ref "pin.edn"))]
        (is (= 403 status))
        (is (= "run4-request-key-forbidden" (:error body)))
        (is (empty? calls))))))

(defn- refusal-data [f]
  (try (f) nil
       (catch clojure.lang.ExceptionInfo e (ex-data e))))

(deftest stored-target-refused-before-retry-or-idempotency
  (let [calls (atom [])
        entered (fn [& _] (swap! calls conj :entered)
                  (throw (ex-info "Unexpected downstream call" {})))
        parent {:ordinary-click/issue! entered :idempotency-key "old"}
        retry {:retry-click "child" :repair-id "repair" :attempt 1}
        expected {:status 400 :error :wm-click-hand-target-refused :fields [:task]}]
    (with-redefs-fn
      {#'service/admit-ordinary-click-trigger! entered
       #'service/admit-run-id! entered
       #'service/prepare-ordinary-click-opts entered
       #'service/cast-preflight-refusal entered
       #'registry/reset-session! entered
       #'budget/consume! entered}
      (fn []
        (is (= expected (refusal-data #(service/click! (assoc parent :acceptance-payload
                                                             {:task "M-x"})))))
        (is (= expected (refusal-data #(#'service/retry-child-opts
                                         (assoc parent :acceptance-payload {:task "M-x"}) retry))))
        (is (= expected (refusal-data #(#'service/retry-child-opts parent
                                         (assoc retry :task "M-x")))))
        ;; The child has no ration callback. Replaying a retained payload
        ;; must still fail at click!, before the idempotency lookup.
        (let [child (#'service/retry-child-opts parent retry)]
          (is (not (contains? child :ordinary-click/issue!)))
          (is (= expected (refusal-data #(service/click! (assoc-in child
                                                                   [:acceptance-payload :task] "M-x")))))
          (is (= (assoc expected :fields [:flight-edn :flight])
                 (refusal-data #(service/click! (assoc child :flight {}
                                                        :acceptance-payload {:flight-edn "{"}))))))
        (is (empty? @calls))))))
