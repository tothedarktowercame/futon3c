(ns account-room-observe
  "Project the published Cascade Live Keep-an-Account map into a Hazel room."
  (:require [clojure.string :as str])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]
           [java.security MessageDigest]
           [java.time Instant]))

(def page-url "https://zone.hyperreal.enterprises/wip/cascade-live.html")
(def expected
  [{:id "part-R3" :name "Belief update" :expected :unmarked}
   {:id "part-R7" :name "Evidence-channel precision" :expected :unmarked}
   {:id "cap-K10" :name "Learning from past attempts" :expected :unmarked}
   {:id "cap-K11" :name "Designs and unfinished work as typed objects" :expected :unmarked}
   {:id "cap-K7" :name "One connected store with stable IDs" :expected :unmarked}
   {:id "part-R1" :name "Belief state" :expected :gap}
   {:id "part-R3a" :name "Prediction-error projection" :expected :gap}])

(defn- fetch-page []
  (let [request (-> (HttpRequest/newBuilder (URI/create page-url)) (.GET) (.build))
        response (.send (HttpClient/newHttpClient) request
                        (HttpResponse$BodyHandlers/ofString))]
    (when-not (= 200 (.statusCode response))
      (throw (ex-info "Cascade Live page read failed" {:status (.statusCode response)})))
    (.body response)))

(defn- sha256 [text]
  (let [digest (.digest (MessageDigest/getInstance "SHA-256")
                        (.getBytes text StandardCharsets/UTF_8))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) digest))))

(defn- room-fragment [page]
  (second (re-find
           #"(?s)(<div class=\"mroom\"><a class=\"mr\" href=\"#step-BELIEVE\".*?</div></div>)"
           page)))

(defn- classify [fragment {:keys [id name] :as area}]
  (let [pattern (re-pattern
                 (str "class=\\\"mc([^\\\"]*)\\\" href=\\\"#"
                      (java.util.regex.Pattern/quote id)
                      "\\\" title=\\\""
                      (java.util.regex.Pattern/quote name)))
        match (re-find pattern fragment)]
    (when-not match
      (throw (ex-info "Expected Keep-an-Account area missing" area)))
    (assoc area :state (if (str/includes? (second match) "hasgap") :gap :unmarked))))

(let [page (fetch-page)
      fragment (or (room-fragment page)
                   (throw (ex-info "Keep-an-Account map fragment missing" {})))
      areas (mapv #(classify fragment %) expected)
      mismatches (filterv #(not= (:expected %) (:state %)) areas)
      certificate {:certificate/type :hazel/account-room-map
                   :source page-url
                   :page-sha256 (sha256 page)
                   :checked-at (str (Instant/now))
                   :reduction :published-map-marker-only
                   :r1-cascade-live-relation :observable-projection-not-identity
                   :areas areas}]
  (when (seq mismatches)
    (throw (ex-info "Keep-an-Account map classification changed"
                    {:mismatches mismatches :areas areas})))
  (binding [*out* *err*] (println (pr-str certificate)))
  (println "let r3_belief_update = true in")
  (println "let r7_evidence_channel_precision = true in")
  (println "let k10_learning_from_attempts = true in")
  (println "let k11_typed_work_objects = true in")
  (println "let k7_connected_store = true in")
  (println "let r1_runtime_belief_used = ¿ in")
  (println "let r3a_prediction_error_projection = ¿ in")
  (println "let r1_cascade_live_relation = \"observable-projection-not-identity\" in")
  (println "(r3_belief_update, r7_evidence_channel_precision,")
  (println " k10_learning_from_attempts, k11_typed_work_objects, k7_connected_store,")
  (println " r1_runtime_belief_used, r3a_prediction_error_projection,")
  (println " r1_cascade_live_relation)"))
