(ns futon3c.giraffe.reread-cli-test
  (:require [clojure.java.io :as io]
            [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [futon3c.agency.registry :as registry]
            [futon3c.agency.atomic-file :as atomic-file]
            [futon3c.giraffe.corpus-generation :as generation]
            [futon3c.giraffe.excursions :as excursions]
            [futon3c.giraffe.readings :as readings]
            [futon3c.giraffe.reread-cli :as cli]
            [futon3c.giraffe.reread-queue :as queue]
            [futon3c.giraffe.reread-worker :as worker]
            [futon3c.giraffe.run :as giraffe-run])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- temp-dir []
  (.toFile (Files/createTempDirectory "reread-cli-"
                                      (make-array FileAttribute 0))))

(deftest tick-exit-code-reflects-final-publication-state
  (is (zero? (cli/tick-exit-code {:status :current :step :already-published})))
  (is (zero? (cli/tick-exit-code {:status :published :step :party-refreshed})))
  (is (pos? (cli/tick-exit-code {:status :failed :step :party-refresh})))
  (is (pos? (cli/tick-exit-code {:status :refresh-failed :step :field})))
  (is (pos? (cli/tick-exit-code {:step :party-refreshed}))))

(def receipt-facts
  {:at "2026-12-22T01:02:03Z" :needs-run "run-2" :party-run "run-2"
   :newest-verified-run "run-2" :computed-sha256 "sha-2"
   :newest-input-sha256 "sha-2"})

(deftest tick-receipts-agree-with-exit-decision
  (let [successes [{:status :current :step :already-published :run-id "run-2"}
                   {:status :published :step :party-refreshed :run-id "run-2"}]
        failures [{:status :failed :step :party-refresh :run-id "run-2"
                   :refresh {:error "party refused"}}
                  {:status :refresh-failed :step :field :run-id "run-1"
                   :field {:mint {:reason :giraffe-mint-failed :err "mint refused"}}}
                  {:step :party-refreshed :run-id "run-2"}]]
    (doseq [result successes]
      (let [receipt (cli/tick-receipt result receipt-facts)]
        (is (:agree? receipt))
        (is (= (:agree? receipt) (zero? (cli/tick-exit-code result))))
        (is (= {:status :not-retained :reason :loaded-revision-not-recorded}
               (:code-sha receipt)))
        (is (nil? (:error receipt)))))
    (doseq [[result category] (map vector failures
                                   [:party-refresh :giraffe-mint-failed
                                    :tick-result-invalid])]
      (let [receipt (cli/tick-receipt result receipt-facts)]
        (is (false? (:agree? receipt)))
        (is (= (:agree? receipt) (zero? (cli/tick-exit-code result))))
        (is (= category (get-in receipt [:error :category])))
        (is (string? (get-in receipt [:error :message])))))))

(deftest tick-receipt-and-latest-pointer-are-atomic
  (let [root (temp-dir)
        latest (io/file root "latest.edn")
        before "{:receipt \"old.edn\"}\n"
        observed (atom nil)]
    (spit latest before)
    (binding [atomic-file/*before-move*
              (fn [{:keys [target temp]}]
                (when (= (.getAbsolutePath latest) (str target))
                  (reset! observed {:old (slurp latest)
                                    :temp-parent (str (.getParent temp))
                                    :target-parent (str (.getParent target))})))]
      (let [receipt (cli/write-tick-receipt!
                     {:status :current :step :already-published :run-id "run-2"
                      :field {:freshness {:computed-sha256 "sha-2"}}}
                     {:receipt-dir (.getPath root) :at "2026-12-22T01:02:03Z"
                      :needs-run-fn (constantly "run-2")
                      :party-run-fn (constantly "run-2")
                      :newest-run-fn (constantly {:run-id "run-2"
                                                  :input-sha256 "sha-2"})})]
        (is (:agree? receipt))
        (is (= before (:old @observed)))
        (is (= (:temp-parent @observed) (:target-parent @observed)))
        (is (= {:receipt "2026-12-22T01-02-03Z.edn"
                :at "2026-12-22T01:02:03Z"}
               (edn/read-string (slurp latest))))))))

(deftest health-lists-actionable-rows-generation-and-last-mint
  (let [root (temp-dir)
        generation-dir (doto (io/file root "generation") .mkdirs)
        pointer (io/file root "corpus")
        runs (doto (io/file root "runs") .mkdirs)
        run-dir (doto (io/file runs "run-17") .mkdirs)
        store (queue/open-store (io/file root "queue.sqlite"))]
    (spit (io/file generation-dir "members.json") "[]")
    (Files/createSymbolicLink (.toPath pointer)
                              (.toPath (.getAbsoluteFile generation-dir))
                              (make-array FileAttribute 0))
    (queue/reconcile! store
                      [{:id :M-one :source-pin {:path "/M-one" :sha256 "new"}}]
                      {:members [{:id "M-one" :status :read
                                  :source {:path "/M-one" :sha256 "old"}}]}
                      100)
    (.setLastModified run-dir 900)
    (with-redefs [giraffe-run/newest-field-run
                  (fn [_] {:run-id "run-17" :input-sha256 "sha"})]
      (let [health (cli/health {:store store :pointer pointer
                                :giraffe-root runs :now-ms 1100})]
        (is (= :attention (:status health)))
        (is (= [1000] (mapv :age_ms (:requests health))))
        (is (= (generation/generation-digest generation-dir)
               (get-in health [:generation :digest])))
        (is (= {:run-id "run-17" :at-ms 900} (:last-mint health)))))))

(deftest cli-cycle-refuses-without-explicit-reader-seat
  (testing "refusal precedes authority reads or writes"
    (let [error (try (cli/run-once! {:reader-seat nil}) nil
                     (catch clojure.lang.ExceptionInfo exc exc))]
      (is (= :giraffe-reread/reader-seat-required
             (:kind (ex-data error)))))))

(deftest oneshot-field-backstop-refreshes-only-stale-input
  (let [mints (atom 0)
        mint! #(do (swap! mints inc) {:status :minted :run-id "field-2"})]
    (is (= :current
           (:status (:field (cli/ensure-current-field!
                     {:field-freshness-fn (constantly {:fresh? true :run-id "field-1"})
                      :published-run-fn (constantly "field-1")
                      :party-run-fn (constantly "field-1")
                      :mint-fn mint!})))))
    (is (zero? @mints))
    (let [result (cli/ensure-current-field!
                  {:field-freshness-fn (constantly {:fresh? false
                                                    :newest-run-id "field-1"})
                   :published-run-fn (constantly "field-2")
                   :party-run-fn (constantly "field-2")
                   :mint-fn mint!})]
      (is (= :refreshed (get-in result [:field :status])))
      (is (= "field-1" (get-in result [:field :before :newest-run-id])))
      (is (= "field-2" (get-in result [:field :mint :run-id])))
      (is (= 1 @mints)))))

(deftest oneshot-publication-stops-before-party-on-needs-failure
  (let [root (temp-dir)
        party (io/file root "party.json")
        before "old-party-bytes\n"
        refreshes (atom 0)]
    (spit party before)
    (let [result (cli/complete-run-publication!
                  "run-2" {:published-run-fn (constantly "run-1")
                           :party-run-fn (constantly "run-1")
                           :needs-writer! (constantly {:run "run-2" :failed :refused})
                           :refresh-fn (fn [& _] (swap! refreshes inc) {:ok? true})})]
      (is (= {:status :failed :step :needs-publication :run-id "run-2"}
             (select-keys result [:status :step :run-id])))
      (is (zero? @refreshes))
      (is (= before (slurp party))))))

(deftest per-reading-needs-failure-refuses-publication
  (is (false? (cli/needs-result-complete?
               {:run "run-2" :readings [{:member "M-a" :failed :needs-write-refused}]}))))

(deftest successful-oneshot-orders-mint-publish-refresh-and-is-idempotent
  (let [calls (atom [])
        published (atom "run-1")
        party (atom "run-1")
        opts {:field-freshness-fn (constantly {:fresh? false :newest-run-id "run-1"})
              :mint-fn #(do (swap! calls conj :mint) {:status :minted :run-id "run-2"})
              :published-run-fn #(deref published)
              :party-run-fn #(deref party)
              :needs-writer! (fn [run]
                               (swap! calls conj [:publish run])
                               (reset! published run)
                               {:run run :readings [] :written 0})
              :refresh-fn (fn [_ _ _]
                            (swap! calls conj :refresh)
                            (reset! party "run-2")
                            {:ok? true})}]
    (is (= :published (:status (cli/ensure-current-field! opts))))
    (is (= [:mint [:publish "run-2"] :refresh] @calls))
    (reset! calls [])
    (is (= :current (:status (cli/complete-run-publication! "run-2" opts))))
    (is (empty? @calls))))

(deftest current-and-published-oneshot-does-no-publication-or-refresh
  (let [calls (atom [])
        result (cli/ensure-current-field!
                {:field-freshness-fn (constantly {:fresh? true :run-id "run-2"})
                 :published-run-fn (constantly "run-2")
                 :party-run-fn (constantly "run-2")
                 :needs-writer! (fn [_] (swap! calls conj :publish))
                 :refresh-fn (fn [& _] (swap! calls conj :refresh))})]
    (is (= :already-published (:step result)))
    (is (empty? @calls))))

(deftest published-needs-with-stale-party-retries-only-party
  (let [calls (atom [])
        result (cli/complete-run-publication!
                "run-2" {:published-run-fn (constantly "run-2")
                         :party-run-fn (constantly "run-1")
                         :needs-writer! (fn [_] (swap! calls conj :publish))
                         :refresh-fn (fn [& _] (swap! calls conj :refresh) {:ok? true})})]
    (is (= :published (:status result)))
    (is (= [:refresh] @calls))))

(deftest landed-worker-result-requests-and-awaits-mint
  (let [calls (atom 0)]
    (with-redefs [queue/reconcile! (fn [& _] {:requests []})
                  queue/requests (constantly [])
                  worker/run-once! (fn [_] {:status :landed})]
      (let [result (cli/run-once!
                    {:reader-seat "reader-1" :store {}
                     :snapshot-fn (fn [_] {:open-items [] :coverage {:members []}})
                     :contact-fn (fn [& _] (throw (Exception. "unused")))
                     :mint-fn (fn [] (swap! calls inc)
                                {:status :minted :run-id "rerated-1"})
                     :mint-state-path (io/file (temp-dir) "mint.edn")
                     :mint-window-ms 1000 :now-ms 100 :new-item-cap 0})]
        (is (= 1 @calls))
        (is (= :minted (get-in result [:mint :status])))))))

(deftest cli-cycle-refuses-without-new-item-cap
  (let [error (try (cli/run-once! {:reader-seat "reader-1"}) nil
                   (catch clojure.lang.ExceptionInfo exc exc))]
    (is (= :giraffe-reread/new-item-cap-required
           (:kind (ex-data error))))))

(deftest custom-named-kimi-reader-keeps-requisition-dispatch
  (let [root (temp-dir)
        store (queue/open-store (io/file root "queue.sqlite"))
        seen (atom nil)]
    (queue/reconcile! store [{:id "M-toy" :source-pin {:path "/invented" :sha256 "new"}}]
                      {:members []} 1)
    (with-redefs [registry/get-agent (fn [seat] (when (= "颈-1" seat) {:agent/type :kimi}))
                  worker/reading-prompt (constantly "invented prompt")
                  worker/agency-contact (fn [& _] (throw (ex-info "Bypassed requisition" {})))
                  worker/kimi-contact (fn [opts request _]
                                        (reset! seen [opts (:target_id request)])
                                        {:ok false :reason :fixture})]
      (cli/drain-once! {:store store :pointer root :reader-seats ["颈-1"]
                        :kimi-task-repo "/test/ledger" :parallel? false
                        :new-item-cap 1 :now-ms 100 :mint-window-ms 1000
                        :mint-state-path (io/file root "mint.edn")})
      (is (= [{:reader-seat "颈-1" :kimi-task-repo "/test/ledger"} "M-toy"] @seen)))))

(deftest usage-pause-skips-only-that-seat-and-expires
  (let [root (temp-dir)
        store (queue/open-store (io/file root "queue.sqlite"))
        pauses (atom {})
        calls (atom [])
        opts {:store store :pointer root :reader-seats ["reader-a"]
              :seat-pauses pauses :parallel? false :new-item-cap 1
              :mint-window-ms 1000 :mint-state-path (io/file root "mint.edn")
              :mint-fn (fn [] (throw (Exception. "no landed reading")))
              :contact-fns {"reader-a" (fn [& _] (swap! calls conj :a)
                                         {:ok false :reason :reader-usage-exhausted :retry-at-ms 200})
                            "reader-b" (fn [& _] (swap! calls conj :b)
                                         {:ok false :reason :agency-job-failed})}}]
    (queue/reconcile! store [{:id "M-toy" :source-pin {:path "/invented" :sha256 "new"}}]
                      {:members []} 1)
    (with-redefs [worker/reading-prompt (fn [& _] "invented prompt")]
      (let [result (cli/drain-once! (assoc opts :now-ms 100))]
        (is (= :reader-usage-exhausted (get-in result [:reader-health "reader-a" :reason])))
        (is (= 200 (get-in result [:reader-health "reader-a" :retry-at-ms]))))
      (cli/drain-once! (assoc opts :now-ms 150))
      (is (= [:a] @calls) "all paused: no claims")
      (cli/drain-once! (assoc opts :now-ms 150 :reader-seats ["reader-a" "reader-b"]))
      (is (= [:a :b] @calls) "other seat still claims")
      (is (= 1 (:attempts (first (queue/requests store)))))
      (cli/drain-once! (assoc opts :now-ms 200))
      (is (= [:a :b :a] @calls) "claimable at retry deadline")
      (is (= 1 (:attempts (first (queue/requests store))))))))

(deftest every-snapshot-checks-fresh
  ;; codex-7 review finding 4: a cache keyed by generation hid changed cited
  ;; evidence. With one checker process per pass, every snapshot rechecks.
  (let [root (doto (io/file (System/getProperty "java.io.tmpdir")
                            (str "c13-cov-" (System/nanoTime))) .mkdirs)
        gen (doto (io/file root "gen") .mkdirs)
        pointer (io/file root "corpus")
        calls (atom 0)]
    (java.nio.file.Files/createSymbolicLink
     (.toPath pointer) (.toPath gen) (make-array java.nio.file.attribute.FileAttribute 0))
    (with-redefs [readings/consume (fn [_] (swap! calls inc) {:coverage {:members [] :n @calls}})
                  excursions/missions-and-excursions->input (fn [_] {:input {:items []}})]
      (let [a (cli/authority-snapshot {:pointer (str pointer) :edges "unused"})
            b (cli/authority-snapshot {:pointer (str pointer) :edges "unused"})]
        (is (= 2 @calls) "same generation, still checked each time")
        (is (not= (:coverage a) (:coverage b)))))))
