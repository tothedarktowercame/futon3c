(ns notice-room-observe
  "Project the published Cascade Live Notice map into a Hazel room.

  This observer only certifies the page's seven-way published classification.
  An unmarked FUTON area is not a claim that the corresponding War Machine
  theory join is closed."
  (:require [clojure.string :as str])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]
           [java.security MessageDigest]
           [java.time Instant]))

(def page-url "https://zone.hyperreal.enterprises/wip/cascade-live.html")
(def expected
  [{:id "cap-K12" :name "Measuring the store itself"}
   {:id "cap-K2" :name "Capability map built from history"}
   {:id "cap-K8" :name "Shared view of drift and open disagreement"}
   {:id "cap-K9" :name "Operator-facing reports and surfaces"}
   {:id "part-R2" :name "Structured observation"}
   {:id "part-R8" :name "Present-fit mismatch"}
   {:id "part-R19" :name "Mission preference (C read at click time)"}])

(defn- fetch-page []
  (let [request (-> (HttpRequest/newBuilder (URI/create page-url))
                    (.GET) (.build))
        response (.send (HttpClient/newHttpClient) request
                        (HttpResponse$BodyHandlers/ofString))]
    (when-not (= 200 (.statusCode response))
      (throw (ex-info "Cascade Live page read failed"
                      {:status (.statusCode response)})))
    (.body response)))

(defn- sha256 [text]
  (let [digest (.digest (MessageDigest/getInstance "SHA-256")
                        (.getBytes text StandardCharsets/UTF_8))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) digest))))

(defn- notice-map-fragment [page]
  (second
   (re-find
    #"(?s)(<div class=\"mroom\"><a class=\"mr\" href=\"#step-PERCEIVE\".*?</div></div>)"
    page)))

(defn- classify [fragment {:keys [id name] :as area}]
  (let [pattern (re-pattern
                 (str "class=\\\"mc([^\\\"]*)\\\" href=\\\"#"
                      (java.util.regex.Pattern/quote id)
                      "\\\" title=\\\""
                      (java.util.regex.Pattern/quote name)))
        match (re-find pattern fragment)]
    (when-not match
      (throw (ex-info "Expected Notice area missing from published map" area)))
    (assoc area :state (if (str/includes? (second match) "hasgap")
                         :gap :unmarked))))

(let [page (fetch-page)
      fragment (or (notice-map-fragment page)
                   (throw (ex-info "Notice map fragment missing" {})))
      areas (mapv #(classify fragment %) expected)
      completed (filterv #(= :unmarked (:state %)) areas)
      gaps (filterv #(= :gap (:state %)) areas)
      checked-at (str (Instant/now))
      certificate {:certificate/type :hazel/notice-room-map
                   :source page-url
                   :page-sha256 (sha256 page)
                   :checked-at checked-at
                   :reduction :published-map-marker-only
                   :areas areas}]
  (when-not (and (= 7 (count completed)) (empty? gaps))
    (throw (ex-info "Notice map is no longer seven unmarked FUTON areas"
                    {:areas areas})))
  (binding [*out* *err*] (println (pr-str certificate)))
  (println "let k12_measuring_store = true in")
  (println "let k2_capability_map = true in")
  (println "let k8_drift_and_disagreement = true in")
  (println "let k9_operator_surfaces = true in")
  (println "let r2_structured_observation = true in")
  (println "let r8_present_fit_mismatch = true in")
  (println "let r19_mission_preference = true in")
  (println "(k12_measuring_store, k2_capability_map,")
  (println " k8_drift_and_disagreement, k9_operator_surfaces,")
  (println " r2_structured_observation, r8_present_fit_mismatch,")
  (println " r19_mission_preference)"))
