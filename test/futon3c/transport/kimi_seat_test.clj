(ns futon3c.transport.kimi-seat-test
  "The :kimi agent type as the Agency sees it: capabilities, session file,
   timeout policy, bellback membership, and that a kimi seat is built by the
   Kimi provider rather than by Z.AI's."
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is use-fixtures]]
            [futon3c.agency.federation :as federation]
            [futon3c.agency.registry :as reg]
            [futon3c.agents.kimi-api :as kimi-api]
            [futon3c.agents.zai-api :as zai-api]
            [futon3c.transport.http :as http]))

(def ^:private session-file-for
  #'http/default-session-file-for-agent)

(def ^:private timeout-policy
  #'http/frame-seat-timeout-policy)

(def ^:private make-local-invoke-fn
  #'http/make-local-agent-invoke-fn)

(deftest kimi-seats-have-their-own-session-file-namespace
  (is (= "/tmp/futon-kimi-session-id-kimi-1" (session-file-for :kimi "kimi-1")))
  ;; Colliding with the zai path would let a kimi seat inherit a zai session.
  (is (not= (session-file-for :zai "kimi-1") (session-file-for :kimi "kimi-1"))))

(deftest kimi-seats-advertise-the-harness-capabilities
  (is (= [:explore :edit :test :coordination/execute]
         (get @#'http/default-capabilities :kimi))))

(deftest kimi-completions-bell-the-caller-back
  ;; Same harness as zai, so the same silent-completion hazard.
  (is (contains? http/auto-bellback-recipient-types :kimi)))

(deftest kimi-frame-seats-carry-the-harness-request-envelope
  (let [policy (timeout-policy "f1-guide" :kimi)]
    (is (= zai-api/default-request-timeout-ms (:request-timeout-ms policy)))
    (is (= :zai-api/default-request-timeout-ms (:request/source policy)))
    (is (= zai-api/default-turn-timeout-ms (:turn-timeout-ms policy)))))

(deftest a-kimi-seat-is-built-by-the-kimi-provider
  (let [captured (atom nil)]
    (with-redefs [kimi-api/make-invoke-fn (fn [opts]
                                            (reset! captured opts)
                                            (fn [_ _] {:result "ok"}))
                  zai-api/make-invoke-fn (fn [_]
                                           (throw (ex-info "zai must not build a kimi seat" {})))]
      (let [invoke-fn (make-local-invoke-fn
                       :kimi
                       {:agent-id "kimi-1"
                        :session-file (session-file-for :kimi "kimi-1")
                        :evidence-store (atom {:entries {} :order []})
                        :model "kimi-for-coding"})]
        (is (fn? invoke-fn))
        (is (= "kimi-1" (:agent-id @captured)))
        (is (= "kimi-for-coding" (:model @captured)))
        (is (= "/tmp/futon-kimi-session-id-kimi-1" (:session-file @captured)))
        (is (= zai-api/default-request-timeout-ms (:request-timeout-ms @captured)))
        (is (= zai-api/default-turn-timeout-ms (:turn-timeout-ms @captured)))))))

(use-fixtures :each
  (fn [test]
    (reg/reset-registry!)
    (try (test)
         (finally (reg/reset-registry!)))))

(defn- post! [uri body]
  (let [handler (http/make-handler {})
        response (handler {:request-method :post :uri uri
                           :body (json/generate-string body)})]
    (assoc (json/parse-string (:body response) true) :status (:status response))))

(defn- register! [body]
  (post! "/api/alpha/agents" body))

(def ^:private kimi {:agent-id "kimi-plain-test" :type "kimi"})

(deftest plain-registration-builds-a-local-kimi-seat
  (let [captured (atom nil)
        handler (fn [_ _] {:result "provider answer"})
        path (session-file-for :kimi (:agent-id kimi))]
    (with-redefs [kimi-api/make-invoke-fn (fn [opts] (reset! captured opts) handler)]
      (is (= {:status 201 :ok true :agent-id "kimi-plain-test" :type "kimi"
              :delivery-mode "push" :proxy false :ws-bridge false}
             (register! (assoc kimi :cwd "/home/joe/code" :metadata {:label "reader"})))))
    (let [agent (reg/get-agent (:agent-id kimi))]
      (is (= "kimi-plain-test" (:agent-id @captured)))
      (is (= path (:session-file @captured)))
      (is (= "/home/joe/code" (:cwd @captured)))
      (is (= {:session-file path :cwd "/home/joe/code" :label "reader"}
             (select-keys (:agent/metadata agent) [:session-file :cwd :label])))
      (is (fn? (:agent/session-reset-fn agent)))
      (is (= "provider answer" (:result ((:agent/invoke-fn agent) "prompt" nil)))))))

(deftest duplicate-registration-keeps-the-original-factory-function
  (let [calls (atom 0)
        handler (fn [_ _] {:result "first"})
        id (:agent-id kimi)]
    (with-redefs [http/make-local-agent-invoke-fn (fn [_ _] (swap! calls inc) handler)]
      (is (= 201 (:status (register! kimi))))
      (let [before (:agent/invoke-fn (reg/get-agent id))
            duplicate (register! (assoc kimi :cwd "/other"))]
        (is (= 409 (:status duplicate)))
        (is (= "duplicate-registration" (:err duplicate)))
        (is (= "duplicate-registration" (get-in duplicate [:detail :error :error/code])))
        (is (identical? before (:agent/invoke-fn (reg/get-agent id))))
        (is (identical? handler before))
        (is (= 1 @calls))))))

(deftest tickle-keeps-the-placeholder-while-kimi-uses-its-factory
  (let [calls (atom [])]
    (with-redefs [http/make-local-agent-invoke-fn
                  (fn [type _] (swap! calls conj type) (fn [_ _] {:result "provider"}))]
      (is (= 201 (:status (register! {:agent-id "tickle-test" :type "tickle"}))))
      (is (= {:result "registered-via-http" :session-id nil}
             ((:agent/invoke-fn (reg/get-agent "tickle-test")) "prompt" nil)))
      (is (= 201 (:status (register! kimi))))
      (is (= [:kimi] @calls)))))

(deftest factory-failure-leaves-no-registration
  (doseq [factory [(constantly nil) (fn [& _] (throw (ex-info "builder failed" {})))]]
    (with-redefs [http/make-local-agent-invoke-fn factory]
      (let [response (register! kimi)]
        (is (= 500 (:status response)))
        (is (= "restore-failed" (:err response)))
        (is (= "kimi" (:type response)))
        (is (re-find #"builder failed|factory returned nil" (str (:message response))))
        (is (nil? (reg/get-agent (:agent-id kimi))))))))

(deftest a-competing-insert-wins-without-a-refresh
  (let [winner (fn [_ _] {:result "winner"})
        id (:agent-id kimi)]
    (with-redefs [http/make-local-agent-invoke-fn
                  (fn [type _]
                    (reg/register-agent! {:agent-id id :type type :invoke-fn winner})
                    (fn [_ _] {:result "loser"}))]
      (is (= 409 (:status (register! kimi))))
      (is (identical? winner (:agent/invoke-fn (reg/get-agent id)))))))

(deftest bridge-and-proxy-bypass-the-local-factory
  (let [calls (atom [])]
    (with-redefs [http/make-local-agent-invoke-fn
                  (fn [type _] (swap! calls conj type) nil)
                  federation/register-proxy-agent!
                  (fn [_ id _] {:ok true :agent-id id :action :registered})
                  reg/publish-agents-status! (constantly nil)]
      (is (true? (:ws-bridge (register! (assoc kimi :ws-bridge true)))))
      (is (nil? (:agent/invoke-fn (reg/get-agent (:agent-id kimi)))))
      (is (true? (:proxy (register! (assoc kimi :origin-url "http://example.invalid")))))
      (is (empty? @calls)))))

(deftest explicit-restore-can-still-refresh-a-registered-seat
  (let [file (java.io.File/createTempFile "kimi-seat-test" ".session")
        request (assoc kimi :session-id "initial" :session-file (.getPath file))
        id (:agent-id kimi)]
    (try
      (with-redefs [http/make-local-agent-invoke-fn
                    (fn [_ {:keys [requested-cwd]}] (fn [_ _] {:result requested-cwd}))]
        (is (= 201 (:status (register! (assoc request :cwd "/first")))))
        (is (= "initial" (slurp file)))
        (is (= 409 (:status (register! (assoc request :session-id "duplicate")))))
        (is (= "initial" (slurp file)))
        (let [response (post! "/api/alpha/agents/restore"
                              (assoc (dissoc request :session-id) :cwd "/second"))
              agent (reg/get-agent id)]
          (is (= 200 (:status response)))
          (is (= "updated" (:action response)))
          (is (= "initial" (:agent/session-id agent)))
          (is (= "/second" (:result ((:agent/invoke-fn agent) "prompt" nil))))))
      (finally (.delete file)))))
