(ns futon3c.peripheral.real-backend-test
  "Tests for RealBackend — actual tool execution through peripheral constraints.

   These tests use real file I/O in a temp directory. The key validation:
   tools execute against the real filesystem, but the peripheral spec's
   structural enforcement still governs what's allowed."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [futon.pattern-index :as pidx]
            [futon3b.query.relations :as relations]
            [futon3c.peripheral.real-backend :as rb]
            [futon3c.peripheral.tools :as tools]
            [futon3c.peripheral.explore :as explore]
            [futon3c.peripheral.edit :as edit]
            [futon3c.peripheral.reflect :as reflect]
            [futon3c.peripheral.test-runner :as test-runner]
            [futon3c.peripheral.runner :as runner]
            [futon3c.peripheral.common :as common]
            [futon3c.evidence.store :as estore])
  (:import [java.io File]
           [java.sql DriverManager]
           [java.util UUID]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- temp-dir! []
  (let [d (File. "/tmp" (str "futon3c-rb-test-" (UUID/randomUUID)))]
    (.mkdirs d)
    d))

(defn- cleanup! [^File dir]
  (doseq [f (reverse (file-seq dir))]
    (.delete ^File f)))

(defn- write-test-file! [^File dir path content]
  (let [f (io/file dir path)]
    (.mkdirs (.getParentFile f))
    (spit f content)
    (.getPath f)))

(defmacro with-temp-dir [sym & body]
  `(let [~sym (temp-dir!)]
     (try ~@body
       (finally (cleanup! ~sym)))))

(defn- rebuild-pattern-sidecar! [path seq rows]
  (with-open [conn (DriverManager/getConnection (str "jdbc:sqlite:" path))
              st (.createStatement conn)]
    (.execute st "CREATE TABLE IF NOT EXISTS pattern_sigil (ordinal INTEGER PRIMARY KEY,id TEXT,tokipona TEXT,truth TEXT,rationale TEXT,hotwords TEXT,kind TEXT,source_path TEXT)")
    (.execute st "CREATE TABLE IF NOT EXISTS sigil_checkpoint (seq INTEGER PRIMARY KEY,library_head TEXT,embedding_seq INTEGER,rows_indexed INTEGER,finished_at TEXT)")
    (.execute st "CREATE TABLE IF NOT EXISTS checkpoint (model TEXT,library_head TEXT,patterns_indexed INTEGER,library_ids TEXT,drift TEXT,finished_at TEXT,seq INTEGER)")
    (.executeUpdate st "DELETE FROM pattern_sigil")
    (doseq [[ordinal id word] (map vector (range) rows (repeat "mandatory"))]
      (.executeUpdate st (format (str "INSERT INTO pattern_sigil VALUES "
                                      "(%d,'%s','','','%s','[\"%s\"]','library','fixture')")
                                 ordinal id word word)))
    (.executeUpdate st (format "INSERT INTO sigil_checkpoint VALUES (%d,'head',%d,%d,'now')"
                               seq seq (count rows)))
    (.executeUpdate st (format "INSERT INTO checkpoint VALUES ('mini','head',%d,'[]','{}','now',%d)"
                               (count rows) seq))))

(deftest bash-detached-returns-without-waiting-for-process
  (testing ":bash detached owns process detachment instead of relying on shell &"
    #_{:clj-kondo/ignore [:unresolved-symbol]}
    (with-temp-dir dir
      (let [backend (rb/make-real-backend {:cwd (.getPath dir)})
            started (System/nanoTime)
            result (tools/execute-tool backend :bash
                                       ["sleep 2" {:detached? true}])
            elapsed-ms (/ (- (System/nanoTime) started) 1000000.0)]
        (is (true? (:ok result)))
        (is (true? (get-in result [:result :detached])))
        (is (pos-int? (get-in result [:result :pid])))
        (is (< elapsed-ms 1000.0))))))

(deftest bash-refuses-unsupervised-background-operator
  (with-temp-dir dir
    (let [backend (rb/make-real-backend {:cwd (.getPath dir)})
          result (tools/execute-tool backend :bash
                                     ["mkdir -p demo && sleep 20 >log 2>&1 & echo $!"])]
      (is (false? (:ok result)))
      (is (str/includes? (:error result) "detached=true"))
      (is (str/includes? (:error result) "omit '&'")))))

;; =============================================================================
;; 1. Read tool — real file contents
;; =============================================================================

(deftest read-tool-reads-real-file
  (testing ":read tool returns actual file contents"
    (with-temp-dir dir
      (let [path (write-test-file! dir "hello.txt" "line one\nline two\nline three")
            backend (rb/make-real-backend {:cwd (.getPath dir)})
            result (tools/execute-tool backend :read [path])]
        (is (true? (:ok result)))
        (is (str/includes? (:result result) "line one"))
        (is (str/includes? (:result result) "line three"))))))

(deftest read-tool-with-offset-and-limit
  (testing ":read tool respects offset and limit"
    (with-temp-dir dir
      (let [path (write-test-file! dir "lines.txt" "a\nb\nc\nd\ne")
            backend (rb/make-real-backend {:cwd (.getPath dir)})
            result (tools/execute-tool backend :read [path {:offset 1 :limit 2}])]
        (is (true? (:ok result)))
        (is (= "b\nc" (:result result)))))))

(deftest read-tool-missing-file-returns-error
  (testing ":read tool returns error for missing file"
    (with-temp-dir dir
      (let [backend (rb/make-real-backend {:cwd (.getPath dir)})
            result (tools/execute-tool backend :read ["/nonexistent/file.txt"])]
        (is (false? (:ok result)))
        (is (str/includes? (:error result) "not found"))))))

;; =============================================================================
;; 2. Glob tool — real file matching
;; =============================================================================

(deftest glob-tool-finds-matching-files
  (testing ":glob tool finds files by pattern"
    (with-temp-dir dir
      (write-test-file! dir "src/foo.clj" "(ns foo)")
      (write-test-file! dir "src/bar.clj" "(ns bar)")
      (write-test-file! dir "test/baz.txt" "test")
      (let [backend (rb/make-real-backend {:cwd (.getPath dir)})
            result (tools/execute-tool backend :glob ["**/*.clj" (.getPath dir)])]
        (is (true? (:ok result)))
        (is (= 2 (count (:result result))))
        (is (every? #(str/ends-with? % ".clj") (:result result)))))))

(deftest broad-glob-prunes-generated-and-vendored-trees
  ;; Exact class that wedged openai-12: a ** glob rooted above many projects.
  ;; The real walker must not descend into known generated/vendor trees.
  (with-temp-dir dir
    (write-test-file! dir "repo/paperprinter.clj" "(ns paperprinter)")
    (write-test-file! dir "repo/node_modules/deep/paperprinter.js" "generated")
    (write-test-file! dir "repo/.git/objects/paperprinter" "object")
    (let [backend (rb/make-real-backend {:cwd (.getPath dir)})
          result (tools/execute-tool backend :glob ["**/*paperprinter*" (.getPath dir)])]
      (is (true? (:ok result)))
      (is (= 1 (count (:result result))))
      (is (str/ends-with? (first (:result result)) "repo/paperprinter.clj")))))

(deftest interrupted-glob-terminates-before-walking
  (with-temp-dir dir
    (write-test-file! dir "repo/paperprinter.clj" "(ns paperprinter)")
    (let [backend (rb/make-real-backend {:cwd (.getPath dir)})]
      (.interrupt (Thread/currentThread))
      (try
        (let [result (tools/execute-tool backend :glob
                                         ["**/*paperprinter*" (.getPath dir)])]
          (is (true? (:ok result)))
          (is (true? (:truncated result)))
          (is (empty? (:result result))))
        (finally
          ;; Clear the test runner thread's flag for subsequent tests.
          (Thread/interrupted))))))

;; =============================================================================
;; 3. Grep tool — real content search
;; =============================================================================

(deftest grep-tool-finds-matches
  (testing ":grep tool searches file contents"
    (with-temp-dir dir
      (write-test-file! dir "a.clj" "(ns a)\n(defn greet [] \"hello\")")
      (write-test-file! dir "b.clj" "(ns b)\n(defn farewell [] \"goodbye\")")
      (let [backend (rb/make-real-backend {:cwd (.getPath dir)})
            result (tools/execute-tool backend :grep ["defn" (.getPath dir)])]
        (is (true? (:ok result)))
        (is (= 2 (count (:result result))))
        (is (every? #(str/includes? (:content %) "defn") (:result result)))))))

;; =============================================================================
;; 4. Edit tool — real file modification
;; =============================================================================

(deftest edit-tool-replaces-in-file
  (testing ":edit tool performs find/replace on real file"
    (with-temp-dir dir
      (let [path (write-test-file! dir "src/code.clj" "(defn old-name [] :ok)")
            backend (rb/make-real-backend {:cwd (.getPath dir)})
            result (tools/execute-tool backend :edit [path "old-name" "new-name"])]
        (is (true? (:ok result)))
        (is (= "(defn new-name [] :ok)" (slurp path)))))))

(deftest edit-tool-missing-string-returns-error
  (testing ":edit tool returns error when old-string not found"
    (with-temp-dir dir
      (let [path (write-test-file! dir "src/code.clj" "(defn foo [] :ok)")
            backend (rb/make-real-backend {:cwd (.getPath dir)})
            result (tools/execute-tool backend :edit [path "nonexistent" "replacement"])]
        (is (false? (:ok result)))
        (is (str/includes? (:error result) "not found"))))))

;; =============================================================================
;; 5. Write tool — real file creation
;; =============================================================================

(deftest write-tool-creates-file
  (testing ":write tool creates a new file with content"
    (with-temp-dir dir
      (let [path (str (.getPath dir) "/new-file.txt")
            backend (rb/make-real-backend {:cwd (.getPath dir)})
            result (tools/execute-tool backend :write [path "hello world"])]
        (is (true? (:ok result)))
        (is (= "hello world" (slurp path)))))))

(deftest write-tool-creates-parent-dirs
  (testing ":write tool creates parent directories"
    (with-temp-dir dir
      (let [path (str (.getPath dir) "/deep/nested/dir/file.txt")
            backend (rb/make-real-backend {:cwd (.getPath dir)})
            result (tools/execute-tool backend :write [path "nested content"])]
        (is (true? (:ok result)))
        (is (= "nested content" (slurp path)))))))

;; =============================================================================
;; 6. Bash tools — real command execution
;; =============================================================================

(deftest bash-tool-executes-command
  (testing ":bash tool runs a real command"
    (with-temp-dir dir
      (let [backend (rb/make-real-backend {:cwd (.getPath dir)})
            result (tools/execute-tool backend :bash ["echo hello"])]
        (is (true? (:ok result)))
        (is (= "hello\n" (get-in result [:result :out])))
        (is (zero? (get-in result [:result :exit])))))))

(deftest bash-readonly-rejects-destructive-commands
  (testing ":bash-readonly rejects rm, mv, etc."
    (with-temp-dir dir
      (let [backend (rb/make-real-backend {:cwd (.getPath dir)})]
        (doseq [cmd ["rm -rf /" "mv foo bar" "kill -9 1"]]
          (let [result (tools/execute-tool backend :bash-readonly [cmd])]
            (is (false? (:ok result))
                (str "Should reject: " cmd))
            (is (str/includes? (:error result) "readonly peripheral"))))))))

(deftest bash-readonly-allows-read-commands
  (testing ":bash-readonly allows ls, cat, wc, etc."
    (with-temp-dir dir
      (write-test-file! dir "test.txt" "hello")
      (let [backend (rb/make-real-backend {:cwd (.getPath dir)})
            result (tools/execute-tool backend :bash-readonly ["ls"])]
        (is (true? (:ok result)))
        (is (str/includes? (get-in result [:result :out]) "test.txt"))))))

(deftest bash-readonly-rejects-laundered-and-redirecting-commands
  (testing ":bash-readonly rejects mutation hidden behind xargs, find and redirects"
    (with-temp-dir dir
      (let [backend (rb/make-real-backend {:cwd (.getPath dir)})]
        (doseq [cmd ["find . -name '*.log' -delete"
                     "ls | xargs rm -f"
                     "git log --oneline > /home/joe/notes.txt"
                     "echo hi >> report.txt"
                     "sed -i 's/a/b/' file.txt"
                     "cat a.txt | tee /home/joe/b.txt"]]
          (let [result (tools/execute-tool backend :bash-readonly [cmd])]
            (is (false? (:ok result)) (str "Should reject: " cmd))
            (is (str/includes? (:error result) "readonly peripheral"))))))))

(deftest bash-readonly-allows-real-inspection-commands
  ;; Regression for 2026-09-16: the guard matched `>\s*/`, so every command
  ;; carrying `2>/dev/null` was rejected as destructive. Zai seats wasted turns
  ;; guessing at the cause (see zai-13, zai-1, zai-18 buffers). These are the
  ;; actual rejected commands, reduced to a temp dir.
  (testing ":bash-readonly allows 2>/dev/null, 2>&1, and mutating words in strings"
    (with-temp-dir dir
      (write-test-file! dir "test.txt" "hello")
      (let [backend (rb/make-real-backend {:cwd (.getPath dir)})]
        (doseq [cmd ["ls 2>/dev/null; grep -rn \"hello\" . 2>/dev/null | head"
                     "git log --oneline -3 2>/dev/null; ls ."
                     "ls missing.el 2>/dev/null || ls test.txt"
                     "grep -c hello test.txt 2>&1"
                     "grep -n \"rm -rf\" test.txt; echo done"
                     "echo 'a > /etc/passwd'"]]
          (let [result (tools/execute-tool backend :bash-readonly [cmd])]
            (is (true? (:ok result))
                (str "Should allow: " cmd " — " (:error result)))))))))

;; =============================================================================
;; 7. Musn-log tool — evidence store access
;; =============================================================================

(deftest musn-log-reads-evidence-by-session
  (testing ":musn-log tool queries evidence store by session-id"
    (let [store (atom {:entries {} :order []})
          _ (estore/append* store {:evidence/id "e-1"
                                   :evidence/subject {:ref/type :session :ref/id "sess-1"}
                                   :evidence/type :coordination
                                   :evidence/claim-type :goal
                                   :evidence/author "test"
                                   :evidence/at (str (java.time.Instant/now))
                                   :evidence/body {:test true}
                                   :evidence/tags [:test]
                                   :evidence/session-id "sess-1"})
          _ (estore/append* store {:evidence/id "e-2"
                                   :evidence/subject {:ref/type :session :ref/id "sess-2"}
                                   :evidence/type :coordination
                                   :evidence/claim-type :goal
                                   :evidence/author "test"
                                   :evidence/at (str (java.time.Instant/now))
                                   :evidence/body {:test true}
                                   :evidence/tags [:test]
                                   :evidence/session-id "sess-2"})
          backend (rb/make-real-backend {:evidence-store store})
          result (tools/execute-tool backend :musn-log ["sess-1"])]
      (is (true? (:ok result)))
      (is (= 1 (count (:result result))))
      (is (= "e-1" (:evidence/id (first (:result result))))))))

;; =============================================================================
;; 8. Discipline tools — futon3a/futon3b adapters
;; =============================================================================

(deftest discipline-psr-search-queries-futon3a-index
  (testing ":psr-search returns scored candidates from futon3a notions index"
    (with-temp-dir dir
      (let [idx (str (io/file dir "pattern-index.sqlite"))
            backend (rb/make-real-backend {:cwd "/home/joe/code/futon3c"
                                           :notions-index-path idx})]
        (binding [pidx/*checkpoint-ttl-ms* 0]
          (rebuild-pattern-sidecar! idx 1 ["coordination/mandatory-psr"])
          (let [result (tools/execute-tool backend :psr-search
                                           ["mandatory psr" {:top-k 5}])]
            (is (true? (:ok result)) (pr-str result))
            (is (= ["coordination/mandatory-psr"]
                   (mapv :pattern-id (get-in result [:result :candidates])))))
          (rebuild-pattern-sidecar! idx 2 ["coordination/mandatory-psr"
                                           "coordination/mandatory-psr-new"])
          (let [result (tools/execute-tool backend :psr-search
                                           ["mandatory psr" {:top-k 5}])]
            (is (= #{"coordination/mandatory-psr"
                     "coordination/mandatory-psr-new"}
                   (set (map :pattern-id (get-in result [:result :candidates])))))
            (is (every? #(= :futon3a/notions-index (:source %))
                        (get-in result [:result :candidates])))))))))

(deftest discipline-psr-select-and-pur-update-persist-proof-path
  (testing ":psr-select followed by :pur-update emits typed futon3b records and persists proof-path"
    (with-temp-dir dir
      (with-redefs [relations/proof-path-dir (fn [] (.getPath dir))]
        (let [backend (rb/make-real-backend {:cwd "/home/joe/code/futon3c"})
              select-result (tools/execute-tool backend :psr-select
                                                ["coordination/mandatory-psr"
                                                 {:task-id "task-discipline-1"
                                                  :rationale "integration test"}])
              pur-result (tools/execute-tool backend :pur-update
                                             ["coordination/mandatory-psr"
                                              :ok
                                              {:criteria-eval {:tests-pass? true}}])
              proof-file (get-in pur-result [:result :proof :proof-path/file])
              persisted (edn/read-string (slurp proof-file))
              gate-ids (mapv :gate/id (get-in persisted [:proof-path :events]))]
          (is (true? (:ok select-result)))
          (is (true? (:ok pur-result)))
          (is (= :pass (get-in pur-result [:result :outcome])))
          (is (.exists (io/file proof-file)))
          (is (= [:g3 :g1] gate-ids)))))))

(deftest discipline-par-punctuate-persists-g0-event
  (testing ":par-punctuate writes a PAR-shaped g0 proof-path event"
    (with-temp-dir dir
      (with-redefs [relations/proof-path-dir (fn [] (.getPath dir))]
        (let [backend (rb/make-real-backend {:cwd "/home/joe/code/futon3c"})
              result (tools/execute-tool backend :par-punctuate
                                         ["handoff summary"
                                          {:session-id "sess-discipline-9"
                                           :suggestions ["next hop: reflect"]}])
              proof-file (get-in result [:result :proof :proof-path/file])
              persisted (edn/read-string (slurp proof-file))]
          (is (true? (:ok result)))
          (is (= "sess-discipline-9"
                 (get-in result [:result :par :par/session-ref])))
          (is (= :g0 (get-in persisted [:proof-path :events 0 :gate/id]))))))))

(deftest discipline-pur-update-requires-prior-psr
  (testing ":pur-update returns explicit error when no prior :psr-select exists"
    (let [backend (rb/make-real-backend {:cwd "/home/joe/code/futon3c"})
          result (tools/execute-tool backend :pur-update
                                     ["coordination/mandatory-psr" :ok])]
      (is (false? (:ok result)))
      (is (str/includes? (:error result) "missing psr-ref")))))

(deftest discipline-pur-update-exact-replay-is-idempotent
  (testing "an exact PUR retry returns the first result without another proof"
    (with-temp-dir dir
      (with-redefs [relations/proof-path-dir (fn [] (.getPath dir))]
        (let [discipline-state (atom {:psr/by-pattern {}
                                      :pur/history []
                                      :pivot/history []
                                      :par/history []})
              backend
              (rb/make-real-backend
               {:cwd "/home/joe/code/futon3c"
                :discipline-state discipline-state})
              _ (tools/execute-tool
                 backend :psr-select
                 ["coordination/mandatory-psr"
                  {:task-id "task-pur-replay"}])
              request
              ["coordination/mandatory-psr"
               {:status :ok
                :criteria-eval {:tests-pass? true}
                :prediction-error "none"
                :memory-ids ["e-used"]
                :memory-rejections
                [{:memory-id "e-unused" :reason "not relevant"}]}]
              first-result
              (tools/execute-tool backend :pur-update request)
              replay-result
              (tools/execute-tool backend :pur-update request)]
          (is (true? (:ok first-result)))
          (is (true? (:ok replay-result)))
          (is (true? (get-in replay-result
                             [:result :idempotent-replay?])))
          (is (= (get-in first-result [:result :pur :pur/id])
                 (get-in replay-result [:result :pur :pur/id])))
          (is (= 1 (count (:pur/history @discipline-state))))
          (is (= 1 (count (filter #(.isFile ^File %)
                                  (file-seq dir))))))))))

;; =============================================================================
;; 9. Explore peripheral with RealBackend — full lifecycle
;; =============================================================================

(deftest explore-peripheral-with-real-backend
  (testing "explore peripheral lifecycle with real file I/O"
    (with-temp-dir dir
      (write-test-file! dir "src/core.clj" "(ns core)\n(defn main [] :ok)")
      (write-test-file! dir "src/util.clj" "(ns util)\n(defn helper [] :help)")
      (write-test-file! dir "README.md" "# Project\nA test project")
      (let [evidence-store (atom {:entries {} :order []})
            backend (rb/make-real-backend {:cwd (.getPath dir)})
            spec (common/load-spec :explore)
            peripheral (explore/make-explore spec backend)
            ;; Start
            start-result (runner/start peripheral {:session-id "sess-explore"
                                                   :evidence-store evidence-store})
            _ (is (true? (:ok start-result)))
            state (:state start-result)

            ;; Step 1: glob for clj files
            step1 (runner/step peripheral state {:tool :glob
                                                 :args ["**/*.clj" (.getPath dir)]})
            _ (is (true? (:ok step1)))
            _ (is (= 2 (count (get-in step1 [:result]))))

            ;; Step 2: grep for defn
            step2 (runner/step peripheral (:state step1) {:tool :grep
                                                          :args ["defn" (.getPath dir)]})
            _ (is (true? (:ok step2)))
            _ (is (= 2 (count (:result step2))))

            ;; Step 3: read a specific file
            step3 (runner/step peripheral (:state step2)
                    {:tool :read
                     :args [(str (.getPath dir) "/src/core.clj")]})
            _ (is (true? (:ok step3)))
            _ (is (str/includes? (:result step3) "(defn main"))

            ;; Stop
            stop-result (runner/stop peripheral (:state step3) "found-target")]
        (is (true? (:ok stop-result)))
        ;; Fruit should report found files
        (is (seq (get-in stop-result [:fruit :found])))
        ;; Evidence store has entries
        (is (>= (count (:order @evidence-store)) 5)
            (str "Expected 5+ evidence entries (start + 3 steps + stop), got "
                 (count (:order @evidence-store))))))))

;; =============================================================================
;; 9. Edit peripheral with RealBackend — scope enforcement
;; =============================================================================

(deftest edit-peripheral-scope-enforcement-with-real-backend
  (testing "edit peripheral enforces path scope on real files"
    (with-temp-dir dir
      (write-test-file! dir "src/code.clj" "(defn foo [] :old)")
      (write-test-file! dir "secrets/creds.txt" "password=hunter2")
      (let [backend (rb/make-real-backend {:cwd (.getPath dir)})
            ;; Scope paths must be absolute to match the absolute args
            spec (assoc (common/load-spec :edit)
                        :peripheral/scope {:paths [(str (.getPath dir) "/src/")
                                                   (str (.getPath dir) "/docs/")
                                                   (str (.getPath dir) "/scripts/")]})
            peripheral (edit/make-edit spec backend)
            start-result (runner/start peripheral {:session-id "sess-edit"})
            state (:state start-result)

            ;; Edit within scope (src/) — should succeed
            step1 (runner/step peripheral state
                    {:tool :edit
                     :args [(str (.getPath dir) "/src/code.clj") ":old" ":new"]})
            _ (is (true? (:ok step1)))
            _ (is (= "(defn foo [] :new)" (slurp (io/file dir "src/code.clj"))))

            ;; Read is also allowed in edit peripheral
            step2 (runner/step peripheral (:state step1)
                    {:tool :read
                     :args [(str (.getPath dir) "/src/code.clj")]})
            _ (is (true? (:ok step2)))

            ;; Edit outside scope (secrets/) — should be rejected by dispatch
            step3 (runner/step peripheral (:state step2)
                    {:tool :edit
                     :args [(str (.getPath dir) "/secrets/creds.txt") "hunter2" "****"]})
            ;; Should fail — out of scope
            _ (is (contains? step3 :error/code)
                  "editing secrets/ should be rejected as out-of-scope")

            ;; Stop
            stop-result (runner/stop peripheral (:state step2) "tests-pass")]
        (is (true? (:ok stop-result)))
        (is (= 1 (:changes (:fruit stop-result))))
        ;; Secrets file untouched
        (is (= "password=hunter2" (slurp (io/file dir "secrets/creds.txt"))))))))

;; =============================================================================
;; 10. Explore cannot use :edit tool — structural enforcement
;; =============================================================================

(deftest explore-cannot-use-edit-tool
  (testing "explore peripheral structurally prevents :edit tool"
    (with-temp-dir dir
      (write-test-file! dir "src/code.clj" "(defn foo [] :ok)")
      (let [backend (rb/make-real-backend {:cwd (.getPath dir)})
            spec (common/load-spec :explore)
            peripheral (explore/make-explore spec backend)
            start-result (runner/start peripheral {:session-id "sess-ro"})
            ;; Try to edit — should be rejected (not in explore's tool set)
            step (runner/step peripheral (:state start-result)
                   {:tool :edit
                    :args [(str (.getPath dir) "/src/code.clj") "foo" "bar"]})]
        (is (contains? step :error/code))
        (is (= :tool-not-allowed (:error/code step))
            "explore must reject :edit tool")
        ;; File untouched
        (is (= "(defn foo [] :ok)" (slurp (io/file dir "src/code.clj"))))))))

;; =============================================================================
;; 11. Test peripheral with real bash-test execution
;; =============================================================================

(deftest test-peripheral-with-real-bash
  (testing "test peripheral executes real test commands"
    (with-temp-dir dir
      (write-test-file! dir "run-tests.sh" "#!/bin/bash\necho 'Tests: 5 pass, 0 fail'\nexit 0")
      (.setExecutable (io/file dir "run-tests.sh") true)
      (let [backend (rb/make-real-backend {:cwd (.getPath dir)})
            spec (common/load-spec :test)
            peripheral (test-runner/make-test-runner spec backend)
            start-result (runner/start peripheral {:session-id "sess-test"})
            ;; Run test command
            step (runner/step peripheral (:state start-result)
                   {:tool :bash-test
                    :args ["bash run-tests.sh"]})
            _ (is (true? (:ok step)))
            _ (is (str/includes? (get-in step [:result :out]) "5 pass"))
            ;; Stop
            stop-result (runner/stop peripheral (:state step) "pass")]
        (is (true? (:ok stop-result)))))))

;; =============================================================================
;; 12. Reflect peripheral reads evidence via musn-log
;; =============================================================================

(deftest reflect-peripheral-reads-evidence
  (testing "reflect peripheral uses :musn-log to read session evidence"
    (let [evidence-store (atom {:entries {} :order []})
          ;; Pre-populate some evidence
          _ (estore/append* evidence-store
              {:evidence/id "e-reflect-1"
               :evidence/subject {:ref/type :session :ref/id "sess-reflect"}
               :evidence/type :coordination
               :evidence/claim-type :step
               :evidence/author "test"
               :evidence/at (str (java.time.Instant/now))
               :evidence/body {:tool :read :event :step}
               :evidence/tags [:test]
               :evidence/session-id "sess-reflect"})
          backend (rb/make-real-backend {:evidence-store evidence-store})
          spec (common/load-spec :reflect)
          peripheral (reflect/make-reflect spec backend)
          start-result (runner/start peripheral {:session-id "sess-reflect"
                                                 :evidence-store evidence-store})
          ;; Read session log
          step (runner/step peripheral (:state start-result)
                 {:tool :musn-log
                  :args ["sess-reflect"]})
          _ (is (true? (:ok step)))
          _ (is (>= (count (:result step)) 1)
                "musn-log returns evidence for this session")
          ;; Stop produces PAR
          stop-result (runner/stop peripheral (:state step) "session-close")]
      (is (true? (:ok stop-result)))
      (is (some? (get-in stop-result [:fruit :par]))
          "reflect fruit includes PAR entry"))))
