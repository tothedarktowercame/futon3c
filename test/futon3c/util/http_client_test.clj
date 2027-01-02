(ns futon3c.util.http-client-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [futon3c.arxana.store-http :as store-http]
            [futon3c.util.http-client :as http-client]
            [futon3c.xiang.lu-memory :as lum])
  (:import [com.sun.net.httpserver HttpHandler HttpServer]
           [java.net InetSocketAddress]))

(defn- selector-threads []
  (count (filter #(re-matches #"HttpClient-\d+-SelectorManager" (.getName ^Thread %))
                 (keys (Thread/getAllStackTraces)))))

(deftest repeated-requests-do-not-add-selector-threads
  (let [server (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)
        served (atom 0)]
    (.createContext server "/"
                    (reify HttpHandler
                      (handle [_ exchange]
                        (swap! served inc)
                        (let [body (.getBytes "{:ok true}")]
                          (.sendResponseHeaders exchange 200 (count body))
                          (with-open [out (.getResponseBody exchange)]
                            (.write out body))))))
    (.start server)
    (try
      (http-client/shared)
      (let [before (selector-threads)
            base (str "http://127.0.0.1:" (.getPort (.getAddress server)))]
        (dotimes [_ 20]
          (is (= 200 (:status (lum/http-request {:base base :method "GET" :path "/x"})))))
        (is (= 20 @served))
        (is (= before (selector-threads))))
      (finally (.stop server 0)))))

(deftest default-stores-share-one-client
  (let [stores (repeatedly 5 #(store-http/http-store "http://localhost:1" "p"))]
    (is (= 1 (count (distinct (map #(System/identityHashCode (:client %)) stores)))))
    (is (str/starts-with? (:base-url (first stores)) "http"))))
