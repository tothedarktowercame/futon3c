(ns futon3c.agency.expensive-grant
  "Gate for expensive models (E-expensive-model-grant).

   A job whose effective model is expensive (matches \"astra\", or starts
   \"claude-fable-\") is refused unless the dispatching session holds a live
   grant. One grant per dispatcher session: agent id + session id must both
   match, and a revoked grant is not live. Joe grants and revokes; the HTTP
   endpoints and Emacs command are a later packet.

   The grant store is an atom backed by an EDN file under *grants-dir*
   (default ~/storage/expensive-grants/); every grant, revoke, refusal and
   allowed expensive job is appended to audit.jsonl in the same directory.
   Tests rebind *grants-dir* and call reset-grant-store! to stay hermetic."
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.time Instant]))

(def ^:dynamic *grants-dir*
  "Directory holding grants.edn and audit.jsonl. Rebind in tests."
  (str (System/getProperty "user.home") "/storage/expensive-grants"))

(def ^:dynamic *codex-config-path*
  "Codex CLI config consulted when a :codex seat pins no model. Rebind in
   tests."
  (str (System/getProperty "user.home") "/.codex/config.toml"))

(def default-claude-model
  "dev/futon3c/dev.clj default-claude-model: the registration fallback for
   Claude CLI seats that pin no model."
  "claude-opus-5-5")

(def default-claude-platform-model
  "futon3c.agents.claude-platform/make-invoke-fn's default model."
  "claude-sonnet-5-5")

(def codex-cli-default
  "Stands for the Codex CLI's built-in default when config.toml names no model.
   Treated as expensive: that default has been astra."
  "codex-cli-default")

(defn expensive-model?
  "True when MODEL names an expensive model: anything matching \"astra\"
   (e.g. gpt-6.2-astra) or starting \"claude-fable-\". False for nil."
  [model]
  (let [m (some-> model str str/trim str/lower-case not-empty)]
    (boolean
     (and m
          (or (str/includes? m "astra")
              (str/starts-with? m "claude-fable-")
              (= m codex-cli-default))))))

(defn- codex-config-model
  "The `model = \"...\"` line of a Codex CLI config.toml, else nil."
  [config-path]
  (try
    (let [f (io/file (str config-path))]
      (when (.isFile f)
        (some (fn [line]
                (second (re-matches #"\s*model\s*=\s*\"([^\"]+)\".*" line)))
              (str/split-lines (slurp f)))))
    (catch Throwable _ nil)))

(defn effective-model
  "The model a job will actually run on. Precedence: payload :model, then the
   target seat's registration metadata :model, then the seat type's fallback
   (:codex reads the CLI config.toml; :claude falls back to the registration
   default via FUTON3C_CLAUDE_MODEL then default-claude-model). Nil when
   nothing decides it."
  [{:keys [model agent-type metadata-model codex-config-path]}]
  (let [type (some-> agent-type name keyword)]
    ;; Claude CLI seats pin their model at registration; their invoke-fn drops a
    ;; per-call :model (registry.clj 1265-1271), so a payload model must not
    ;; mask the seat's real (possibly expensive) model.
    (or (when-not (= :claude type) (some-> model str str/trim not-empty))
        (some-> metadata-model str str/trim not-empty)
        (case type
          ;; No config model means the Codex CLI's built-in default, which has
          ;; been astra (2026-09-09 upgrade): fail closed.
          :codex (or (codex-config-model (or codex-config-path *codex-config-path*))
                     codex-cli-default)
          :claude (or (some-> (System/getenv "FUTON3C_CLAUDE_MODEL") str/trim not-empty)
                      default-claude-model)
          :claude-platform default-claude-platform-model
          nil))))

;; ---------------------------------------------------------------------------
;; Grant store
;; ---------------------------------------------------------------------------

(defonce ^:private !grants
  ;; nil = not yet loaded from disk; otherwise a vector of
  ;; {:agent-id :session-id :granted-at :revoked-at}.
  (atom nil))

(defn reset-grant-store!
  "Test helper: forget the loaded grants so the next access reloads from the
   (rebound) *grants-dir*."
  []
  (reset! !grants nil))

(defn- grants-file ^java.io.File []
  (io/file *grants-dir* "grants.edn"))

(defn- audit-file ^java.io.File []
  (io/file *grants-dir* "audit.jsonl"))

(defn- audit!
  "Append one event to audit.jsonl. Auditing never breaks the hot path."
  [event]
  (try
    (let [f (audit-file)]
      (.mkdirs (.getParentFile f))
      (spit f (str (json/generate-string (assoc event :at (str (Instant/now))))
                   "\n")
            :append true))
    (catch Throwable _ nil)))

(defn- load-grants []
  (try
    (let [f (grants-file)]
      (if (.isFile f)
        (edn/read-string (slurp f))
        []))
    (catch Throwable _ [])))

(defn- ensure-loaded! []
  (when (nil? @!grants)
    (reset! !grants (load-grants))))

(defn- persist! [grants]
  (let [f (grants-file)]
    (.mkdirs (.getParentFile f))
    (spit f (pr-str grants))))

(defn- matches? [agent-id session-id grant]
  (and (= (str agent-id) (:agent-id grant))
       (= (str session-id) (:session-id grant))))

(defn grant!
  "Grant AGENT-ID's session SESSION-ID permission to dispatch expensive-model
   jobs. Returns the grant."
  [agent-id session-id]
  (ensure-loaded!)
  (let [grant {:agent-id (str agent-id)
               :session-id (str session-id)
               :granted-at (str (Instant/now))
               :revoked-at nil}
        grants (swap! !grants conj grant)]
    (persist! grants)
    (audit! (assoc grant :event "grant"))
    grant))

(defn revoke!
  "Revoke the live grant for AGENT-ID's session SESSION-ID. Returns true when
   a live grant was revoked, false when none matched."
  [agent-id session-id]
  (ensure-loaded!)
  (let [revoked (atom nil)
        grants (swap! !grants
                      (fn [gs]
                        (mapv (fn [g]
                                (if (and (nil? (:revoked-at g))
                                         (matches? agent-id session-id g))
                                  (let [g' (assoc g :revoked-at (str (Instant/now)))]
                                    (reset! revoked g')
                                    g')
                                  g))
                              gs)))]
    (when @revoked
      (persist! grants)
      (audit! (assoc @revoked :event "revoke")))
    (some? @revoked)))

(defn live-grant?
  "True when AGENT-ID + SESSION-ID hold a grant that has not been revoked."
  [agent-id session-id]
  (ensure-loaded!)
  (boolean
   (some (fn [g] (and (nil? (:revoked-at g))
                      (matches? agent-id session-id g)))
         @!grants)))

;; ---------------------------------------------------------------------------
;; The gate
;; ---------------------------------------------------------------------------

(defn- registry-get-agent [agent-id]
  (try
    ((requiring-resolve 'futon3c.agency.registry/get-agent) (str agent-id))
    (catch Throwable _ nil)))

(defn- anonymous-caller?
  "A caller with no resolvable registry identity never holds a grant."
  [caller caller-agent]
  (or (nil? caller)
      (= "http-caller" caller)
      (nil? caller-agent)))

(defn check-job
  "Admit or refuse one job on the expensive-model grant gate.

   JOB is {:caller :agent-id :model} where :model is the payload model (may
   be nil). OPTS may supply :get-agent (registry lookup, defaults to
   futon3c.agency.registry/get-agent) and :codex-config-path for tests.

   Returns nil when the job may run. When the effective model is expensive
   and the caller's current session holds no live grant, returns
   {:error/code :grant/required :error/message \"...\"} — the shape
   classify-terminal (transport/http.clj) maps to terminal-code
   \"grant/required\"."
  ([job] (check-job job {}))
  ([{:keys [caller agent-id model]}
    {:keys [get-agent codex-config-path]
     :or {get-agent registry-get-agent}}]
   (let [target (some-> agent-id get-agent)
         effective (effective-model
                    {:model model
                     :agent-type (:agent/type target)
                     :metadata-model (get-in target [:agent/metadata :model])
                     :codex-config-path codex-config-path})]
     (when (expensive-model? effective)
       (let [caller-id (some-> caller str str/trim not-empty)
             caller-agent (when caller-id (get-agent caller-id))
             session (some-> caller-agent :agent/session-id str)
             granted? (and (not (anonymous-caller? caller-id caller-agent))
                           (some? session)
                           (live-grant? caller-id session))]
         (if granted?
           (do (audit! {:event "allowed"
                        :agent-id (str agent-id)
                        :caller caller-id
                        :session-id session
                        :model effective})
               nil)
           (let [message (str effective " needs Joe's grant for session "
                              (or caller-id "anonymous") "/" (or session "none")
                              "; ask Joe (E-expensive-model-grant)")]
             (audit! {:event "refusal"
                      :agent-id (some-> agent-id str)
                      :caller caller-id
                      :session-id session
                      :model effective})
             {:error/code :grant/required
              :error/message message})))))))
