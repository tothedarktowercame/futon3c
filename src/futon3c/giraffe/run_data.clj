(ns futon3c.giraffe.run-data
  "Content-addressed persistence for Giraffe input/pass maps.

  Legacy files contain the logical map directly. Version-1 index files keep
  scalar metadata inline and refer to canonical immutable EDN objects."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.pprint :as pp])
  (:import [java.io BufferedWriter OutputStream OutputStreamWriter StringWriter Writer]
           [java.nio.file Files]
           [java.security DigestOutputStream MessageDigest]
           [java.sql Connection DriverManager]
           [java.util ArrayDeque ArrayList HexFormat]))

(def index-schema [:giraffe/run-index 1])
(def ref-key :giraffe/object-ref)

(defn- sorted-value [x]
  (cond
    (map? x) (into (sorted-map) (map (fn [[k v]] [(sorted-value k) (sorted-value v)])) x)
    (set? x) (into (sorted-set) (map sorted-value) x)
    (sequential? x) (mapv sorted-value x)
    :else x))

;; pprint's simple dispatch uses only linear breaks for normalized EDN.
;; Buffer the undecided part of the current line as whole tokens. A map
;; entry is a block of its own, so it can break between key and value.
(deftype ^:private Token [kind ^String text ^long depth ^long width])

(defn- section-fits?
  "The space and everything up to the next break in an enclosing block
  must fit strictly inside the margin. The current break has been removed."
  [^ArrayDeque pending ^long depth ^long remaining]
  (let [tokens (.iterator pending)]
    (loop [room remaining]
      (cond
        (<= room 0) false
        (not (.hasNext tokens)) true
        :else
        (let [^Token token (.next tokens)]
          (if (and (< (.-depth token) depth)
                   (or (= :space (.-kind token)) (= :comma (.-kind token))))
            (> room (.-width token))
            (recur (- room (.-width token)))))))))

(definterface ^:private LinearOutput
  (addToken [kind ^String text ^long depth])
  (drain [finish]))

(deftype ^:private LinearWriter
  [^Writer out ^ArrayDeque pending ^ArrayList indents ^long margin
   ^:unsynchronized-mutable ^long column
   ^:unsynchronized-mutable ^long buffered
   ^:unsynchronized-mutable ^long broken
   ^:unsynchronized-mutable buffering]
  LinearOutput
  (addToken [this kind text depth]
    ;; Before the first break pprint holds the separator's trailing space
    ;; outside its column count. Later separator spaces are buffered.
    (let [first-break (and (not buffering) (or (= :space kind) (= :comma kind)))
          width (- (.length ^String text) (if first-break 1 0))]
      (when first-break (set! buffering true))
      (.addLast pending (Token. kind text depth width))
      (set! buffered (+ buffered width))
      (when (or (not buffering) (>= (+ column buffered) margin))
        (.drain this (not buffering)))))
  (drain [_ finish]
    (while (and (not (.isEmpty pending))
                (or finish (>= (+ column buffered) margin)))
      (let [^Token token (.removeFirst pending)
            kind (.-kind token)
            ^String text (.-text token)
            depth (.-depth token)
            width (.-width token)
            separator? (or (= :space kind) (= :comma kind))
            room (- margin column (if (= :comma kind) 1 0))]
        (set! buffered (- buffered width))
        (cond
          (and separator? (or (<= depth broken) (not (section-fits? pending depth room))))
          (let [indent (long (.get indents (dec depth)))]
            (when (= :comma kind) (.write out ","))
            (.write out "\n")
            (.write out (.repeat " " (int indent)))
            (set! column indent)
            ;; A break also breaks every enclosing block.
            (set! broken depth))

          ;; The printer holds the space before a pending break outside
          ;; the line width until the next token settles the decision.
          (and separator? (not finish) (< buffered room))
          (do
            (.addFirst pending (Token. kind text depth (dec (.length text))))
            (set! buffered (+ buffered (dec (.length text)))))

          :else
          (do
            (.write out text)
            (set! column (+ column (.length text)))
            (case kind
              :open (.add indents column)
              :close (do (.remove indents (int (dec depth)))
                         (set! broken (min broken (dec depth))))
              nil)))))))

(defn- quoted-string [^String s]
  ;; Use the same escape table as print-method, copying ordinary spans
  ;; together even when the string contains a few escaped characters.
  (let [matcher (re-matcher #"[\n\r\t\f\x08\"\\]" s)]
    (if (.find matcher)
      (let [out (StringBuilder. (inc (.length s)))]
        (.append out \")
        (loop [start 0]
          (let [index (.start matcher)]
            (.append out s start index)
            (.append out ^String (char-escape-string (.charAt s index)))
            (if (.find matcher)
              (recur (inc index))
              (.append out s (inc index) (.length s)))))
        (.append out \")
        (.toString out))
      (str "\"" s "\""))))

(defn- scalar-text [x]
  (cond
    (string? x) (quoted-string x)
    (keyword? x) (str x)
    :else (pr-str x)))

(defn- write-value [^LinearOutput out x depth]
  ;; Circus preserves composite map keys, including lists and reader forms.
  (let [reader-prefix (when (and (seq? x) (= 2 (count x)))
                        (#'pp/reader-macros (first x)))]
    (cond
      reader-prefix
      (do (.addToken out :text reader-prefix depth)
          (write-value out (second x) depth))

      (coll? x)
      (let [depth (inc depth)
            map-value? (map? x)
            [ns entries] (when (and map-value? (not (record? x))) (#'clojure.core/lift-ns x))
            prefix (cond ns (str "#:" ns "{") map-value? "{" (set? x) "#{" (seq? x) "(" :else "[")]
        (.addToken out :open prefix depth)
        (loop [items (seq (or entries x))]
          (when items
            (if map-value?
              (let [[k v] (first items)
                    pair-depth (inc depth)]
                (.addToken out :open "" pair-depth)
                (write-value out k pair-depth)
                (.addToken out :space " " pair-depth)
                (write-value out v pair-depth)
                (.addToken out :close "" pair-depth))
              (write-value out (first items) depth))
            (when-let [more (next items)]
              (if map-value?
                (.addToken out :comma ", " depth)
                (.addToken out :space " " depth))
              (recur more))))
        (.addToken out :close (cond (vector? x) "]" (seq? x) ")" :else "}") depth))

      :else (.addToken out :text (scalar-text x) depth))))

(defn- write-canonical [^Writer out x]
  (if (and (identical? pp/*print-pprint-dispatch* pp/simple-dispatch)
           (= 10 pp/*print-base*) (not pp/*print-radix*)
           (not pp/*print-suppress-namespaces*) *print-readably*
           (not (or *print-meta* *print-dup* *print-level* *print-length*)))
    (let [writer (LinearWriter. out (ArrayDeque.) (ArrayList.)
                                (or pp/*print-right-margin* Long/MAX_VALUE) 0 0 0 false)]
      (write-value writer x 0)
      (.drain writer true)
      (.write out "\n"))
    ;; Preserve caller-selected print modes outside ordinary readable EDN.
    (pp/pprint x out)))

(defn normalized-edn
  "Render an already normalized value, preserving its collection order."
  [x]
  (let [out (StringWriter.)]
    (write-canonical out x)
    (.toString out)))

(defn canonical-edn [x]
  (normalized-edn (sorted-value x)))

(defn- hex-digest [^MessageDigest md]
  (.formatHex (HexFormat/of) (.digest md)))

(defn sha256-bytes [^bytes bs]
  (let [md (MessageDigest/getInstance "SHA-256")]
    (.update md bs)
    (hex-digest md)))

(defn normalized-sha
  "Hash the same UTF-8 bytes as normalized-edn without materializing the text."
  [x]
  (let [md (MessageDigest/getInstance "SHA-256")]
    (with-open [out (BufferedWriter.
                     (OutputStreamWriter.
                      (DigestOutputStream. (OutputStream/nullOutputStream) md)
                      "UTF-8"))]
      (write-canonical out x))
    (hex-digest md)))

(defn logical-sha [x]
  (normalized-sha (sorted-value x)))

(defn object-file
  "Legacy object location, used only when objects.sqlite is absent."
  [root sha]
  (io/file root "objects" (subs sha 0 2) (str sha ".edn")))

(defn object-db [root] (io/file root "objects.sqlite"))
(def ^:dynamic *object-connection* nil)

(def keyed-table-schema
  "Keyed lookups into the same content-addressed objects: (kind, key) -> sha.
  The key row is only a pointer; the object's own digest remains the
  authority for its bytes."
  "CREATE TABLE IF NOT EXISTS keyed_objects (
     kind TEXT NOT NULL, key TEXT NOT NULL, sha TEXT NOT NULL,
     PRIMARY KEY (kind, key))")

(declare object-bytes)

(defn connect-objects ^Connection [root write?]
  (let [db (object-db root)
        _ (when (and write? (not (.exists db))
                     (some #(.isFile %) (file-seq (io/file root "objects"))))
            (throw (ex-info "Migrate legacy objects before writing a SQLite run" {:root (str root)})))
        _ (when write? (io/make-parents db))
        c (DriverManager/getConnection
           (str "jdbc:sqlite:" (if write? (.getPath db)
                                  (str "file:" (.getPath db) "?mode=ro"))))]
    (with-open [s (.createStatement c)]
      (.execute s "PRAGMA busy_timeout=30000")
      (when write?
        (.execute s "PRAGMA journal_mode=WAL")
        (.execute s "CREATE TABLE IF NOT EXISTS objects (sha TEXT PRIMARY KEY, body BLOB NOT NULL)")
        (.execute s keyed-table-schema)))
    c))

(defn keyed-object
  "The object a (kind, key) row points at: {:sha s :bytes b}, or nil when no
  such row or object exists. The caller verifies the digest against the
  bytes; the row alone is not evidence of content. A store that cannot be
  read (including a database from before keyed_objects existed) returns nil:
  an unreadable store is a miss, never a served value."
  [root kind key]
  (letfn [(lookup [^Connection c]
            (try
              (with-open [s (.prepareStatement c
                                 "SELECT sha FROM keyed_objects WHERE kind=? AND key=?")]
                (.setString s 1 kind)
                (.setString s 2 key)
                (with-open [r (.executeQuery s)]
                  (when (.next r)
                    (let [sha (.getString r 1)
                          bytes (object-bytes root sha)]
                      (when bytes {:sha sha :bytes bytes})))))
              (catch java.sql.SQLException _ nil)))]
    (if *object-connection*
      (lookup *object-connection*)
      (if (.isFile (object-db root))
        (with-open [c (connect-objects root false)]
          (binding [*object-connection* c] (lookup c)))
        nil))))

(defn put-keyed-object!
  "Store canonical BYTES under their own digest SHA and point (kind, key) at
  it. BYTES must hash to SHA. The object row is replaced, not ignored: a row
  whose body no longer hashes to its sha is repaired by the true bytes, never
  left corrupt under a valid digest."
  [^Connection c kind key sha ^bytes bytes]
  {:pre [(= sha (sha256-bytes bytes))]}
  (with-open [s (.prepareStatement c "INSERT OR REPLACE INTO objects(sha,body) VALUES (?,?)")]
    (.setString s 1 sha)
    (.setBytes s 2 bytes)
    (.executeUpdate s))
  (with-open [s (.prepareStatement c
                   "INSERT OR REPLACE INTO keyed_objects(kind,key,sha) VALUES (?,?,?)")]
    (.setString s 1 kind)
    (.setString s 2 key)
    (.setString s 3 sha)
    (.executeUpdate s)))

(defn object-bytes
  "Read exact bytes; a present database is authoritative, even for missing rows."
  [root sha]
  (if *object-connection*
    (with-open [s (.prepareStatement ^Connection *object-connection*
                                     "SELECT body FROM objects WHERE sha=?")]
      (.setString s 1 sha)
      (with-open [r (.executeQuery s)] (when (.next r) (.getBytes r 1))))
    (if (.isFile (object-db root))
      (with-open [c (connect-objects root false)]
        (binding [*object-connection* c] (object-bytes root sha)))
      (let [f (object-file root sha)]
        (when (.isFile f) (Files/readAllBytes (.toPath f)))))))

(defn put-object-bytes! [^Connection c sha ^bytes bytes]
  (with-open [s (.prepareStatement c "INSERT OR IGNORE INTO objects(sha,body) VALUES (?,?)")]
    (.setString s 1 sha)
    (.setBytes s 2 bytes)
    (.executeUpdate s)))

(defn- write-object! [root value written]
  (let [bytes (.getBytes ^String (canonical-edn value) "UTF-8")
        sha (sha256-bytes bytes)]
    (if *object-connection*
      (put-object-bytes! *object-connection* sha bytes)
      (with-open [c (connect-objects root true)] (put-object-bytes! c sha bytes)))
    (swap! written conj sha)
    {ref-key sha}))

(defn object-ref? [x]
  (and (map? x) (= #{ref-key} (set (keys x))) (string? (get x ref-key))))

(defn- normalize-row [root row written]
  (cond-> row
    (map? (:dependency-reading row))
    (assoc :dependency-reading (write-object! root (:dependency-reading row) written))
    (map? (:graph-terms row))
    (assoc :graph-terms (write-object! root (:graph-terms row) written))))

(defn- row-refs [root rows written]
  (mapv #(write-object! root (normalize-row root % written) written) rows))

(defn- map-entry-refs [root m written]
  (mapv (fn [[k v]] [k (write-object! root (if (map? v)
                                              (normalize-row root v written) v)
                                          written)])
        (sort-by (comp pr-str key) m)))

(defn- input-content [root input written]
  (let [edges (row-refs root (:edges input) written)
        coverage (:graph-coverage input)
        member-refs (row-refs root (:members coverage) written)
        coverage-ref (write-object! root (assoc coverage :members member-refs) written)
        evidence (:reading-evidence input)
        evidence-ref
        (write-object!
         root
         (cond-> evidence
           (contains? evidence :coverage) (assoc :coverage (write-object! root (:coverage evidence) written))
           (contains? evidence :edges) (assoc :edges edges)
           (contains? evidence :links) (assoc :links (row-refs root (:links evidence) written))
           (contains? evidence :unresolved) (assoc :unresolved (row-refs root (:unresolved evidence) written))
           (contains? evidence :out-of-scope) (assoc :out-of-scope (row-refs root (:out-of-scope evidence) written))
           (contains? evidence :rejected) (assoc :rejected (row-refs root (:rejected evidence) written)))
         written)]
    (into (sorted-map)
          (for [[k v] input]
            [k (case k
                 :items (write-object! root (row-refs root v written) written)
                 :edges (write-object! root edges written)
                 :graph-coverage coverage-ref
                 :reading-evidence evidence-ref
                 v)]))))

(defn- pass-content [root pass input-index written]
  (let [input-content (:content input-index)]
    (into (sorted-map)
          (for [[k v] pass]
            [k (case k
                 :graph-coverage (:graph-coverage input-content)
                 :reading-evidence (:reading-evidence input-content)
                 :order (write-object! root (row-refs root v written) written)
                 :readiness (write-object! root (map-entry-refs root v written) written)
                 :cones (write-object! root (map-entry-refs root v written) written)
                 :unblocks (write-object! root (map-entry-refs root v written) written)
                 :work-clusters (write-object! root (row-refs root v written) written)
                 (if (coll? v) (write-object! root v written) v))]))))

(defn- make-indexes-on-connection!
  "Write immutable objects below ROOT and return input/pass index maps."
  [root input pass]
  (let [written (atom #{})
        input-index {:schema index-schema :kind :input
                     :logical-sha256 (logical-sha input)
                     :content (input-content root input written)}
        pass-index {:schema index-schema :kind :pass
                    :logical-sha256 (logical-sha pass)
                    :content (pass-content root pass input-index written)}]
    {:input-index input-index :pass-index pass-index :object-shas @written}))

(defn make-indexes!
  "Write immutable objects in one transaction; canonical bytes and indexes are unchanged."
  [root input pass]
  (with-open [c (connect-objects root true)]
    (.setAutoCommit c false)
    (try
      (let [result (binding [*object-connection* c]
                     (make-indexes-on-connection! root input pass))]
        (.commit c)
        result)
      (catch Exception e (.rollback c) (throw e)))))

(defn index? [x]
  (= index-schema (:schema x)))

(defn- read-object [root sha cache]
  (if-let [v (get @cache sha)]
    v
    (let [bytes (or (object-bytes root sha)
                    (throw (ex-info "Missing Giraffe object" {:sha sha})))
          value (edn/read-string (String. ^bytes bytes "UTF-8"))]
      (swap! cache assoc sha value)
      value)))

(declare resolve-value)

(defn- resolve-value [root x cache]
  (cond
    (object-ref? x) (resolve-value root (read-object root (get x ref-key) cache) cache)
    (map? x) (into (empty x) (map (fn [[k v]] [k (resolve-value root v cache)])) x)
    (vector? x) (mapv #(resolve-value root % cache) x)
    (set? x) (set (map #(resolve-value root % cache) x))
    (sequential? x) (mapv #(resolve-value root % cache) x)
    :else x))

(defn- restore-entry-maps [kind logical]
  (if (= :pass kind)
    (reduce (fn [m k]
              (if (vector? (get m k)) (update m k #(into {} %)) m))
            logical [:readiness :cones :unblocks])
    logical))

(defn- read-run-file*
  "Read logical input/pass data from legacy full EDN or a version-1 index."
  [run-dir filename]
  (let [value (edn/read-string (slurp (io/file run-dir filename)))]
    (if-not (index? value)
      value
      (let [root (.getParentFile (io/file run-dir))
            logical (resolve-value root (:content value) (atom {}))]
        (restore-entry-maps (:kind value) logical)))))

(defn referenced-shas [x]
  (->> (tree-seq coll? seq x)
       (keep #(when (object-ref? %) (get % ref-key)))
       set))

(defn- verify-index*
  "Verify every transitively referenced object. Returns typed mismatches."
  [run-dir filename]
  (let [index-file (io/file run-dir filename)]
    (if-not (.isFile index-file)
      {:mismatches [] :object-count 0}
      (let [index (edn/read-string (slurp index-file))]
    (if-not (index? index)
      {:mismatches [] :object-count 0}
      (let [root (.getParentFile (io/file run-dir))]
        (loop [pending (vec (referenced-shas index)) seen #{} mismatches []]
          (if-let [sha (peek pending)]
            (if (seen sha)
              (recur (pop pending) seen mismatches)
              (let [bytes (object-bytes root sha)]
                (if-not bytes
                  (recur (pop pending) (conj seen sha)
                         (conj mismatches {:file filename :reason :object-missing :object-sha256 sha}))
                  (let [actual (sha256-bytes bytes)
                        value (try (edn/read-string (String. bytes "UTF-8"))
                                   (catch Exception _ nil))]
                    (recur (into (pop pending) (referenced-shas value))
                           (conj seen sha)
                           (cond-> mismatches
                             (not= sha actual)
                             (conj {:file filename :reason :object-sha-mismatch
                                    :object-sha256 sha :actual-sha256 actual})))))))
            {:mismatches mismatches :object-count (count seen)}))))))))

(defn- with-object-reader [run-dir f]
  (let [root (.getParentFile (io/file run-dir))]
    (if (.isFile (object-db root))
      (with-open [c (connect-objects root false)]
        (binding [*object-connection* c] (f)))
      (f))))

(defn read-run-file
  "Read legacy or indexed run data, reusing one read-only connection for the DAG."
  [run-dir filename]
  (with-object-reader run-dir #(read-run-file* run-dir filename)))

(defn read-input-rows
  "The rows of one top-level input key (e.g. :items) of a run, each with the sha of its
  own object: [{:sha <sha or nil for legacy runs> :value <resolved row>}]. Resolves only
  that key, not the whole input. A missing object throws (ex-data {:sha ...})."
  [run-dir k]
  (with-object-reader
    run-dir
    (fn []
      (let [value (edn/read-string (slurp (io/file run-dir "input.edn")))
            root (.getParentFile (io/file run-dir))
            cache (atom {})]
        (when-not (map? value)
          (throw (ex-info "input.edn is not a map" {:run-dir (str run-dir)})))
        (if-not (index? value)
          (mapv (fn [row] {:sha nil :value row}) (get value k))
          (let [rows (resolve-value root (get-in value [:content k]) cache)
                ;; resolve-value flattens the refs; read the list object for the row shas
                list-ref (get-in value [:content k])
                refs (when (object-ref? list-ref)
                       (read-object root (get list-ref ref-key) cache))]
            (mapv (fn [row ref] {:sha (when (object-ref? ref) (get ref ref-key)) :value row})
                  rows (concat refs (repeat nil)))))))))

(defn verify-index
  "Check all transitive object digests; missing/corrupt rows remain typed mismatches."
  [run-dir filename]
  (with-object-reader run-dir #(verify-index* run-dir filename)))
