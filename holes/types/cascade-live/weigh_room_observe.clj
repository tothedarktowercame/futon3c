(ns weigh-room-observe
  "Project the published Cascade Live Weigh map into a Hazel parent room."
  (:require [clojure.string :as str])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.nio.charset StandardCharsets]
           [java.security MessageDigest]
           [java.time Instant]))

(def page-url "https://zone.hyperreal.enterprises/wip/cascade-live.html")
(def expected
  [{:id "step-EVALUATE" :name "Weigh" :gap-count 1}
   {:id "part-R4" :name "Forward model" :gap-count 3}
   {:id "part-R5" :name "Expected free energy core" :gap-count 2}
   {:id "part-CTAU-TOKEN" :name "Token C_tau (per-problem lane + constructor)" :gap-count 2}
   {:id "part-CTAU-CLASS" :name "Class C_tau (the tick's joint decision)" :gap-count 2}])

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
           #"(?s)(<div class=\"mroom\"><a class=\"mr[^\"]*\" href=\"#step-EVALUATE\".*?</div></div>)"
           page)))

(defn- classify [fragment {:keys [id name] :as area}]
  (let [pattern (re-pattern
                 (str "class=\\\"m[cr]([^\\\"]*)\\\" href=\\\"#"
                      (java.util.regex.Pattern/quote id)
                      "\\\" title=\\\"([^\\\"]*)"))
        match (re-find pattern fragment)
        title (nth match 2 nil)
        n (some->> title (re-find #"— (\d+) thing") second parse-long)]
    (when-not match
      (throw (ex-info "Expected Weigh area missing" area)))
    (assoc area :state (if (str/includes? (second match) "hasgap") :gap :unmarked)
                :observed-gap-count n
                :title title)))

(let [page (fetch-page)
      fragment (or (room-fragment page)
                   (throw (ex-info "Weigh map fragment missing" {})))
      areas (mapv #(classify fragment %) expected)
      mismatches (filterv #(or (not= :gap (:state %))
                               (not= (:gap-count %) (:observed-gap-count %))) areas)
      certificate {:certificate/type :hazel/weigh-room-map
                   :source page-url
                   :page-sha256 (sha256 page)
                   :checked-at (str (Instant/now))
                   :reduction :published-map-marker-only
                   :layer-rule :futon-process-gaps-not-wm-joins
                   :areas areas}]
  (when (seq mismatches)
    (throw (ex-info "Weigh map classification changed"
                    {:mismatches mismatches :areas areas})))
  (binding [*out* *err*] (println (pr-str certificate)))
  (println "let weigh_step_output = ¿ in")
  (println "let r4_forward_model = ¿ in")
  (println "let r5_expected_free_energy = ¿ in")
  (println "let ctau_token = ¿ in")
  (println "let ctau_class = ¿ in")
  (println "let weigh_step_gap_count = 1 in")
  (println "let r4_gap_count = 3 in")
  (println "let r5_gap_count = 2 in")
  (println "let ctau_token_gap_count = 2 in")
  (println "let ctau_class_gap_count = 2 in")
  (println "let layer_rule = \"futon-process-gaps-not-wm-joins\" in")
  (println "(weigh_step_output, r4_forward_model, r5_expected_free_energy, ctau_token, ctau_class,")
  (println " weigh_step_gap_count, r4_gap_count, r5_gap_count, ctau_token_gap_count, ctau_class_gap_count,")
  (println " layer_rule)"))
