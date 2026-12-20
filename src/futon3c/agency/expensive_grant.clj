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
  (:import [java.security MessageDigest SecureRandom]
           [java.time Instant]
           [java.util Base64]
           [javax.crypto SecretKeyFactory]
           [javax.crypto.spec PBEKeySpec]))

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
   jobs. Returns the grant. With USES (a positive integer) the grant admits
   that many jobs and then revokes itself (:revoked-by \"used\"), so a
   one-off query does not leave the session open (Joe, 2026-12-13)."
  ([agent-id session-id] (grant! agent-id session-id nil))
  ([agent-id session-id uses]
  (ensure-loaded!)
  (let [grant (cond-> {:agent-id (str agent-id)
                       :session-id (str session-id)
                       :granted-at (str (Instant/now))
                       :revoked-at nil}
                (pos-int? uses) (assoc :uses-left uses))
        grants (swap! !grants conj grant)]
    (persist! grants)
    (audit! (assoc grant :event "grant"))
    grant)))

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

(defn- use-grant!
  "Admit one job on the live grant for AGENT-ID + SESSION-ID. True when a
   live grant matched. A grant with :uses-left is decremented in the same
   swap, and revoked (:revoked-by \"used\") when that reaches zero, so two
   jobs racing for the last use cannot both be admitted."
  [agent-id session-id]
  (ensure-loaded!)
  (let [used (atom nil)
        grants (swap! !grants
                      (fn [gs]
                        (reset! used nil)
                        (if-let [i (first (keep-indexed
                                           (fn [i g] (when (and (nil? (:revoked-at g))
                                                                (matches? agent-id session-id g))
                                                       i))
                                           gs))]
                          (let [g (nth gs i)
                                g' (if-let [n (:uses-left g)]
                                     (cond-> (assoc g :uses-left (dec n))
                                       (<= n 1) (assoc :revoked-at (str (Instant/now))
                                                       :revoked-by "used"))
                                     g)]
                            (reset! used [g g'])
                            (assoc gs i g'))
                          gs)))]
    (when-let [[g g'] @used]
      (when (not= g g')
        (persist! grants)
        (when (:revoked-at g') (audit! (assoc g' :event "used-up")))))
    (some? @used)))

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

   JOB is {:caller :agent-id :model :bellback-of} where :model is the payload
   model (may be nil). OPTS may supply :get-agent (registry lookup, defaults
   to futon3c.agency.registry/get-agent), :get-job (invoke-ledger lookup), and
   :codex-config-path for tests.

   Returns nil when the job may run. When the effective model is expensive
   and the caller's current session holds no live grant, returns
   {:error/code :grant/required :error/message \"...\"} — the shape
   classify-terminal (transport/http.clj) maps to terminal-code
   \"grant/required\"."
  ([job] (check-job job {}))
  ([{:keys [caller agent-id model bellback-of]}
    {:keys [get-agent get-job codex-config-path]
     :or {get-agent registry-get-agent}}]
   (let [target (some-> agent-id get-agent)
         effective (effective-model
                    {:model model
                     :agent-type (:agent/type target)
                     :metadata-model (get-in target [:agent/metadata :model])
                     :codex-config-path codex-config-path})
         original-job (when (and (= "auto-bellback" (some-> caller str str/trim))
                                 (some? bellback-of)
                                 get-job)
                        (get-job (str bellback-of)))
         reply-to-own-dispatch?
         (and original-job
              (= (str agent-id) (some-> (:caller original-job) str str/trim)))]
     (when (expensive-model? effective)
       (if reply-to-own-dispatch?
         (do (audit! {:event "allowed"
                      :reason :reply-to-own-dispatch
                      :agent-id (str agent-id)
                      :caller "auto-bellback"
                      :model effective
                      :original-job-id (str bellback-of)})
             nil)
       (let [caller-id (some-> caller str str/trim not-empty)
             caller-agent (when caller-id (get-agent caller-id))
             session (some-> caller-agent :agent/session-id str)
             granted? (and (not (anonymous-caller? caller-id caller-agent))
                           (some? session)
                           (use-grant! caller-id session))]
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
              :error/message message}))))))))

;; ---------------------------------------------------------------------------
;; Password (Joe's sign-off): PBKDF2WithHmacSHA256, one EDN record on disk
;; ---------------------------------------------------------------------------

(def ^:private pbkdf2-alg "PBKDF2WithHmacSHA256")

(def pbkdf2-iterations
  "OWASP's 2023 floor for PBKDF2-HMAC-SHA256."
  210000)

(def ^:dynamic *password-path*
  "Where the grant gate reads Joe's password hash. Outside ~/storage on
   purpose: agents run as the same Unix user as the JVM, so a hash in a
   directory that user can write could simply be replaced with the hash of a
   password an agent chose. /etc/futon3c is root-owned; the JVM only reads.
   Rebind in tests."
  "/etc/futon3c/expensive-grant/password.edn")

(defn- password-file ^java.io.File []
  (io/file *password-path*))

(defn- staged-password-file ^java.io.File []
  (io/file *grants-dir* "password.edn.staged"))

(defn- b64-encode [^bytes bs]
  (.encodeToString (Base64/getEncoder) bs))

(defn- b64-decode [^String s]
  (.decode (Base64/getDecoder) s))

(defn- pbkdf2 [^String password ^bytes salt iterations key-length-bits]
  (let [spec (PBEKeySpec. (.toCharArray password) salt (int iterations) (int key-length-bits))]
    (.getEncoded (.generateSecret (SecretKeyFactory/getInstance pbkdf2-alg) spec))))

(defn hash-password
  "Hash PASSWORD with PBKDF2WithHmacSHA256 and a random 16-byte salt. Returns
   the storable record {:alg :iterations :salt :hash} (salt/hash base64)."
  [password]
  (let [salt (byte-array 16)]
    (.nextBytes (SecureRandom.) salt)
    {:alg pbkdf2-alg
     :iterations pbkdf2-iterations
     :salt (b64-encode salt)
     :hash (b64-encode (pbkdf2 password salt pbkdf2-iterations 256))}))

(defn verify-password
  "Constant-time check of PASSWORD against a stored record. False for a
   missing, unreadable or malformed record: no hash file means no grant is
   ever accepted."
  [record password]
  (boolean
   (and (map? record)
        (string? password)
        (try
          (let [salt (b64-decode (str (:salt record)))
                expected (b64-decode (str (:hash record)))
                actual (pbkdf2 password salt (long (:iterations record))
                               (* 8 (alength expected)))]
            (MessageDigest/isEqual expected actual))
          (catch Throwable _ false)))))

(defn- read-password-record []
  (try
    (let [f (password-file)]
      (when (.isFile f)
        (edn/read-string (slurp f))))
    (catch Throwable _ nil)))

(defn write-password-file!
  "Write RECORD to FILE (default *password-path*), mode 0600 (best-effort
   POSIX). Returns the file."
  (^java.io.File [record] (write-password-file! record (password-file)))
  (^java.io.File [record ^java.io.File f]
   (.mkdirs (.getParentFile f))
   (spit f (pr-str record))
   (try
     (java.nio.file.Files/setPosixFilePermissions
      (.toPath f)
      (java.nio.file.attribute.PosixFilePermissions/fromString "rw-------"))
     (catch Throwable _ nil))
   f))

(defn -main
  "set-password: read Joe's new grant password twice from the console and
   write password.edn (mode 0600). Refuses to run without a console; the
   password is never taken from argv or the environment."
  [& [cmd]]
  (case cmd
    "set-password"
    (let [console (System/console)]
      (if (nil? console)
        (do (binding [*out* *err*]
              (println "set-password needs an interactive console; run it from a terminal."))
            (System/exit 2))
        (let [p1 (String. (.readPassword console "New grant password: " (make-array Object 0)))
              p2 (String. (.readPassword console "Repeat the password: " (make-array Object 0)))]
          (if (or (str/blank? p1) (not= p1 p2))
            (do (binding [*out* *err*]
                  (println "Passwords are blank or do not match; nothing written."))
                (System/exit 1))
            (let [staged (write-password-file! (hash-password p1)
                                               (staged-password-file))]
              (println (str "Wrote the hash (not the password) to " (.getPath staged) "."))
              (println "Install it where agents cannot replace it, then remove the staged copy:")
              (println (str "  sudo install -D -o root -g root -m 0644 " (.getPath staged)
                            " " (.getPath (password-file))))
              (println (str "  rm " (.getPath staged)))
              (println "Check: /etc/futon3c and /etc/futon3c/expensive-grant must be root-owned, not writable by you."))))))
    (do (binding [*out* *err*]
          (println "usage: clojure -M -m futon3c.agency.expensive-grant set-password"))
        (System/exit 2))))

;; ---------------------------------------------------------------------------
;; Revoking every live grant of one agent (any session)
;; ---------------------------------------------------------------------------

(defn revoke-agent!
  "Revoke every live grant of AGENT-ID, any session. Returns the count
   revoked."
  [agent-id]
  (ensure-loaded!)
  (let [revoked (atom [])
        grants (swap! !grants
                      (fn [gs]
                        (mapv (fn [g]
                                (if (and (nil? (:revoked-at g))
                                         (= (str agent-id) (:agent-id g)))
                                  (let [g' (assoc g :revoked-at (str (Instant/now)))]
                                    (swap! revoked conj g')
                                    g')
                                  g))
                              gs)))]
    (when (seq @revoked)
      (persist! grants)
      (doseq [g @revoked]
        (audit! (assoc g :event "revoke"))))
    (count @revoked)))

;; ---------------------------------------------------------------------------
;; HTTP handlers (wired into transport/http.clj's router)
;; ---------------------------------------------------------------------------

(defn- read-json-body [request]
  (try
    (let [body (:body request)
          text (cond (string? body) body
                     (some? body) (slurp body)
                     :else "")
          parsed (json/parse-string text true)]
      (when (map? parsed) parsed))
    (catch Throwable _ nil)))

(defn- json-response [status body]
  {:status status
   :headers {"Content-Type" "application/json"
             "Access-Control-Allow-Origin" "*"}
   :body (json/generate-string body)})

(defn handle-grant
  "POST /api/alpha/expensive-grants {\"agent-id\" \"password\" [\"uses\"]} —
   grant the agent's CURRENT registry session; with \"uses\" n the grant
   admits n jobs and then revokes itself. Wrong or unset password -> 403 (audited
   as grant-denied, without the password); unknown agent -> 404. OPTS:
   :get-agent for tests."
  ([request] (handle-grant request {}))
  ([request {:keys [get-agent] :or {get-agent registry-get-agent}}]
   (let [payload (read-json-body request)
         agent-id (some-> (:agent-id payload) str str/trim not-empty)]
     (cond
       (or (nil? payload) (nil? agent-id))
       (json-response 400 {:ok false :err "missing-agent-id"
                           :message "agent-id is required"})

       :else
       (let [agent (get-agent agent-id)]
         (cond
           (nil? agent)
           (json-response 404 {:ok false :err "agent-not-found"
                               :message (str "Agent not registered: " agent-id)})

           :else
           (let [record (read-password-record)]
             (cond
               (nil? record)
               (do (audit! {:event "grant-denied" :agent-id agent-id
                            :reason "no-password-set"})
                   (json-response 403 {:ok false :err "no-password-set"
                                       :message "no password set; ask Joe to run set-password"}))

               (not (verify-password record (:password payload)))
               (do (audit! {:event "grant-denied" :agent-id agent-id
                            :reason "bad-password"})
                   (json-response 403 {:ok false :err "bad-password"
                                       :message "wrong password"}))

               :else
               (let [session (some-> agent :agent/session-id str)]
                 (if (nil? session)
                   (json-response 409 {:ok false :err "no-session"
                                       :message (str agent-id " has no current session to grant")})
                   (let [uses (:uses payload)
                         grant (grant! agent-id session (when (pos-int? uses) uses))]
                     (json-response 200 {:ok true :grant grant}))))))))))))

(defn handle-revoke
  "POST /api/alpha/expensive-grants/revoke {\"agent-id\"} — revoke that
   agent's live grants, any session. No password: revoking only closes."
  [request]
  (let [payload (read-json-body request)
        agent-id (some-> (:agent-id payload) str str/trim not-empty)]
    (if (or (nil? payload) (nil? agent-id))
      (json-response 400 {:ok false :err "missing-agent-id"
                          :message "agent-id is required"})
      (json-response 200 {:ok true :revoked (revoke-agent! agent-id)}))))

(defn handle-list
  "GET /api/alpha/expensive-grants — the grants. The store holds no password
   material, so nothing here can leak a hash."
  [_request]
  (ensure-loaded!)
  (json-response 200 {:ok true :grants @!grants}))
