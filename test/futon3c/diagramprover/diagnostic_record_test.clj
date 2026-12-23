(ns futon3c.diagramprover.diagnostic-record-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [futon3c.diagramprover.diagnostic-record :as diagnostic])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private revision "1111111111111111111111111111111111111111")
(def ^:private digest "6666666666666666666666666666666666666666666666666666666666666666")

;; PREPARED numerical positive; no live WM readiness claim.
(def ^:private prepared
  {:schema diagnostic/schema
   :element {:kind :lean :revision revision :path "Click.lean" :declaration "ClickBound"}
   :runs [{:run-id "prepared-run" :click-id "prepared-click" :slot 0
           :record-path "run.edn" :record-sha256 digest :producer-revision revision}]
   :observed {:status :known :type :rational :value 1/3 :index [0] :units :mass
              :locator [:trial/actions 0 :mass]}
   :predicted {:kind :value :type :rational :value 1/4 :units :mass}
   :disagreement {:kind :enclosure :lower 1/24 :upper 1/8 :units :mass}
   :comparator {:kind :within-epsilon :epsilon 1/12 :delta 1/24 :cap 1/8
                :rule :prepared/absolute-error}
   :class :numerically-indeterminate
   :diagnostic-version {:reader-revision revision :rule-revision revision}
   :axolotl {:status :gap :producer 'prepared.runner/prepare :gap-id :gap/unregistered-call}})

(def ^:private historical-cells
  ;; Historical baseline: two original model variables with explicit Lean declarations.
  ;; The exporter gap is the persist-run-record! row of the later Axolotl census
  ;; futon2-all-477065251-7fde16e.tsv, NOT a successful check of historical bytes.
  (mapv (fn [[variable path declaration reason]]
          {:schema diagnostic/schema
           :element {:kind :lean :revision "934c6822794404e08aad04f1901595f67e1cf626"
                     :path path :declaration declaration}
           :runs [{:run-id "2026-12-20-512e33df-47d1-45a3-87d5-9a87e555fa7a"
                   :click-id "wm-click-758df0a5-107d-4ac8-b336-ae7072b75f1b"
                   :record-path "/home/joe/code/futon2/data/wm-runs/tick-run-record-2026-12-20-512e33df-47d1-45a3-87d5-9a87e555fa7a.edn"
                   :record-sha256 "b73d7a798aa6a5a8a4d5947dbc51c125820947d8e811976750e3c6af15701ac8"
                   :producer-revision {:kind :loaded-source
                                       :sha256 "32754f66c6c66e1181977340e663b745fad54b0fc892c8d44a228eb2f6148473"}}]
           :baseline/variable variable
           :baseline/unit-pin {:path "/home/joe/storage/c72/dps6/run-512e33df-unit.edn"
                               :sha256 "ce1a900a7b561257cc6360128261933ad16226005ef2c66cc8cad02a9f8f7b96"}
           :observed {:status :not-retained :reason reason}
           :predicted {:kind :unavailable :reason :aligned-inputs-not-retained}
           :disagreement {:kind :unavailable :reason :aligned-inputs-not-retained}
           :comparator {:kind :exact :rule :lean/proposition-holds}
           :class :missing-evidence
           :diagnostic-version {:reader-revision "43edbfb7322f75c7a856313d7e6595b7e35c9f99"
                                :rule-revision "934c6822794404e08aad04f1901595f67e1cf626"}
           :axolotl {:status :gap :producer 'futon2.aif.full-loop-runner/persist-run-record!
                     :gap-id :gap/calls-refused}})
        [["a4-source-in-publication" "DarkTower/WarMachine/LiveField.lean"
          "RunsAgainstLiveField" :old-publication-form-no-live-field-verdict]
         ["a5-click-conforms" "DarkTower/WarMachine/LifecycleClickModel.lean"
          "ModelAdapterConsistent" :aligned-lifecycle-verdict-absent]]))

(defn- expects-refusal [r field reason]
  (let [out (diagnostic/validate r)]
    (is (false? (:ok out)) (pr-str out))
    (is (some #{{:field field :reason reason}} (:refusals out)) (pr-str out))))

(deftest prepared-and-historical-records
  (is (= {:ok true} (diagnostic/validate prepared)))
  (is (= prepared (edn/read-string (pr-str prepared))))
  (is (ratio? (get-in (edn/read-string (pr-str prepared)) [:observed :value])))
  (doseq [record historical-cells]
    (is (= {:ok true} (diagnostic/validate record)))
    (is (= {:ok true} (diagnostic/validate (dissoc record :disagreement)))))
  (is (= {:ok true} (diagnostic/validate
                     (assoc prepared :axolotl {:status :checked :producer 'prepared.runner/prepare
                                               :reference "prepared-proof-reference"})))))

(deftest mandatory-and-pinned-fields
  (doseq [field [:schema :element :runs :observed :predicted :disagreement :comparator
                 :class :diagnostic-version :axolotl]]
    (testing (str field)
      (expects-refusal (dissoc prepared field) field :missing)))
  (expects-refusal (update prepared :element dissoc :revision) :element :missing-revision)
  (expects-refusal (assoc-in prepared [:element :revision] "HEAD") :element :invalid-revision)
  (expects-refusal (assoc-in prepared [:runs 0 :producer-revision] "HEAD") [:runs 0] :invalid-producer-revision)
  (expects-refusal (assoc-in prepared [:observed :locator] [:actions 0 :mass]) :observed :invalid-qualified-locator)
  (expects-refusal (assoc prepared :runs (list (first (:runs prepared)))) :runs :expected-nonempty-vector)
  (expects-refusal (assoc prepared :extra (Object.)) :record :not-lossless-edn))

(deftest class-consistency
  (let [baseline (first historical-cells)
        mismatch {:kind :mismatch :observed {:type :boolean :value false}
                  :predicted {:type :boolean :value true}}]
    (expects-refusal (assoc baseline :disagreement mismatch) :disagreement :missing-evidence-cannot-compare)
    (expects-refusal (assoc prepared :disagreement mismatch
                           :class :code-not-conforming :class-sub-kind :design-departs)
                     :disagreement :discrete-mismatch-requires-exact-comparator)
    (expects-refusal (assoc baseline :class :code-not-conforming :class-sub-kind :implementation-quirk)
                     :class :not-retained-requires-missing-evidence)
    (expects-refusal (assoc-in baseline [:observed :value] false) :observed :not-retained-has-payload)
    (expects-refusal (dissoc baseline :comparator) :comparator :missing)
    ;; A complete comparison must not be filed as missing evidence.
    (expects-refusal (-> prepared (assoc :class :missing-evidence) (dissoc :disagreement))
                     :class :missing-evidence-requires-absent-input))
  (let [objectionable (assoc prepared :class :conforming-objectionable :disagreement {:kind :agreement})
        nonconforming (assoc prepared :class :code-not-conforming
                             :disagreement {:kind :exact-difference :value 1/8 :units :mass})]
    (expects-refusal objectionable :independent-standard :missing-or-invalid)
    (expects-refusal nonconforming :class-sub-kind :missing-or-invalid)
    (is (= {:ok true} (diagnostic/validate (assoc objectionable :independent-standard :prepared/quality))))
    (expects-refusal (assoc objectionable :independent-standard :prepared/quality
                           :disagreement (:disagreement prepared)) :class :requires-agreement)
    (is (= {:ok true} (diagnostic/validate (assoc nonconforming :class-sub-kind :implementation-quirk))))
    (expects-refusal (assoc nonconforming :class-sub-kind :design-departs
                           :disagreement {:kind :agreement}) :class :requires-disagreement))
  (expects-refusal (assoc prepared :comparator {:kind :exact :rule :prepared/equality})
                   :comparator :indeterminate-requires-numeric-tolerance)
  (doseq [[lower upper] [[0 1/12] [1/10 1/8] [-1/8 -1/10] [-1/12 1/12]]]
    (expects-refusal (assoc prepared :disagreement {:kind :enclosure :lower lower :upper upper :units :mass})
                     :disagreement :does-not-straddle-decision))
  (doseq [[lower upper] [[1/12 1/8] [-1/8 -1/12] [-1/8 1/8]]]
    (is (= {:ok true} (diagnostic/validate
                       (assoc prepared :disagreement {:kind :enclosure :lower lower :upper upper :units :mass}))))))

(defn- git! [dir & args]
  (let [{:keys [exit out err]} (apply shell/sh "git" "-C" (str dir) args)]
    (when-not (zero? exit) (throw (ex-info err {:args args :exit exit})))
    (str/trim out)))

(deftest real-files-and-git-pins
  (let [dir (.toFile (Files/createTempDirectory "dp-diagnostic-" (make-array FileAttribute 0)))
        run (io/file dir "run.edn")
        lean (io/file dir "Click.lean")
        manifest (io/file dir "manifest.edn")]
    (try
      (git! dir "init" "-q")
      (spit lean (str "/- outer comment\n/- inner -/\ndef Commented := True\n-/\n"
                      "def ClickBound : Prop := True\ndef ClickBoundExtra : Prop := True\n"))
      (spit manifest "{:obligations [{:obligation/id :click/current}] :retired [{:obligation/id :click/old}]}")
      (git! dir "add" "Click.lean" "manifest.edn")
      (git! dir "-c" "user.name=DP Test" "-c" "user.email=dp-test@example.invalid"
            "-c" "commit.gpgsign=false" "commit" "-qm" "test authority")
      (let [pin (git! dir "rev-parse" "HEAD")
            auth {:mathlib4 dir :futon2 dir :run-root dir}
            r (-> prepared
                  (assoc-in [:element :revision] pin)
                  ;; SHA-256 of the real bytes "abc" written below.
                  (assoc-in [:runs 0 :record-sha256] "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"))
            m (assoc r :element {:kind :manifest :revision pin :path "manifest.edn" :obligation/id :click/current})]
        (spit run "abc")
        ;; Only the pinned Git object can answer; change the working tree.
        (spit lean "def Uncommitted : Prop := True\n")
        (spit manifest "{:obligations [{:obligation/id :click/uncommitted}]}")
        (is (= {:ok true} (diagnostic/resolve-refs r auth)))
        (is (= {:ok true} (diagnostic/resolve-refs m auth)))
        (doseq [name ["Commented" "Click" "Uncommitted"]]
          (is (= {:ok false :refusals [{:field :element :reason :declaration-not-found}]}
                 (diagnostic/resolve-refs (assoc-in r [:element :declaration] name) auth))))
        (doseq [id [:click/old :click/uncommitted]]
          (is (= {:ok false :refusals [{:field :element :reason :obligation-not-found}]}
                 (diagnostic/resolve-refs (assoc-in m [:element :obligation/id] id) auth))))
        (is (= {:ok false :refusals [{:field :element :reason :unresolved-revision-or-path}]}
               (diagnostic/resolve-refs (assoc-in r [:element :revision] revision) auth)))
        (spit run "different bytes at the same path")
        (is (= {:ok false :refusals [{:field [:runs 0 :record-sha256] :reason :record-sha256-mismatch}]}
               (diagnostic/resolve-refs r auth))))
      (finally (doseq [f (reverse (file-seq dir))] (io/delete-file f))))))
