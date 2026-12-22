(ns substrate2-observe
  "Read two bounded observations from substrate-2 and print a Hazel model.

  This adapter is intentionally read-only.  The positive query names the
  Cascade Live mission; the negative query is a namespaced demo sentinel that
  must not be present.  Both travel through the same substrate endpoint."
  (:require [clojure.edn :as edn]
            [clojure.string :as str])
  (:import [java.net URI URLEncoder]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]))

(defn- encode [value]
  (URLEncoder/encode (str value) "UTF-8"))

(defn- base-url []
  (str/replace (or (System/getenv "FUTON_SUBSTRATE_URL")
                   (System/getenv "FUTON1A_URL")
                   "http://127.0.0.1:7073")
               #"/+$" ""))

(defn- text-observation [query]
  (let [url (str (base-url) "/api/alpha/evidence/text-search?q="
                 (encode query) "&limit=1")
        request (-> (HttpRequest/newBuilder (URI/create url))
                    (.header "Accept" "application/edn")
                    (.GET)
                    (.build))
        response (.send (HttpClient/newHttpClient)
                        request
                        (HttpResponse$BodyHandlers/ofString))]
    (when-not (= 200 (.statusCode response))
      (throw (ex-info "substrate-2 observation failed"
                      {:url url :status (.statusCode response)})))
    (let [body (edn/read-string (.body response))]
      (when-not (and (true? (:ok body))
                     (integer? (:count body))
                     (string? (:index-as-of body)))
        (throw (ex-info "substrate-2 observation was not certificate-shaped"
                        {:url url :keys (keys body)})))
      {:query query
       :count (:count body)
       :index-as-of (:index-as-of body)
       :index-basis (:index-basis body)})))

(defn- hazel-string [value]
  (str "\"" (str/escape (str value) {\\ "\\\\" \" "\\\"" \newline "\\n"}) "\""))

(let [positive (text-observation "M-cascade-live-causal")
      negative (text-observation "hazel-demo/definitely-absent-observation-v1")]
  (when-not (= (:index-as-of positive) (:index-as-of negative))
    (throw (ex-info "substrate-2 observations do not share one index basis"
                    {:positive-index-as-of (:index-as-of positive)
                     :negative-index-as-of (:index-as-of negative)})))
  (binding [*out* *err*]
    (println (pr-str {:certificate/type :substrate-2-observations
                      :positive positive
                      :negative negative})))
  (println (str "let substrate_positive_count = " (:count positive) " in"))
  (println (str "let substrate_negative_count = " (:count negative) " in"))
  (println (str "let substrate_index_as_of = "
                (hazel-string (:index-as-of positive)) " in"))
  (println "let candidates_from_observation = fun observation_count -> if observation_count > 0 then 1 else 0 in")
  (println "let surveyed_agreement = candidates_from_observation(substrate_positive_count) == 1 in")
  (println "let negative_control = candidates_from_observation(substrate_negative_count) == 0 in")
  (println "let prediction_error = fun expected -> fun observed -> ¿ in")
  (println "(surveyed_agreement, negative_control, prediction_error(true)(false))"))
