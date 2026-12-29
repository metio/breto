;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.lock-test
  (:require [babashka.fs :as fs]
            [breto.catalog :as catalog]
            [briko.fs :as bfs]
            [briko.fs.fake :as fake]
            [breto.diagnose :as diagnose]
            [breto.lockfile :as lockfile]
            [breto.platform :as platform]
            [breto.report :as report]
            [breto.store :as store]
            [breto.support :as s :refer [path]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(defn- world
  "alpha 0.9.0 and 1.0.0, with :requests collecting every URL asked for."
  []
  (let [requests (atom [])
        assets (into {} (for [version ["0.9.0" "1.0.0"]]
                          [version (s/file! (str "alpha-" version) (str "#!/bin/sh\necho alpha " version "\n"))]))]
    (s/define! "alpha" {:source {:github "acme/alpha"} :asset "alpha" :verify false})
    (fs/create-dirs (path "shared"))
    {:requests requests
     :hash #(s/sha256 (get assets %))
     :io (s/fake-io (into {} (for [[version file] assets]
                               [(str "https://github.com/acme/alpha/releases/download/v" version "/alpha") file]))
                    {"https://github.com/acme/alpha/releases/latest" "{\"tag_name\":\"v1.0.0\"}"}
                    requests)}))

(defn- here
  "A lock entry holding `hashes` for the platform running the tests."
  [hashes]
  {:platforms {(platform/detect) hashes}})

(defn- group! [members]
  (spit (path "shared" "@toolchain.edn") (pr-str {:members members})))

(defn- config []
  {:registries [(path "packages") (path "shared")] :env-dir (path "envs")})

(defn- breto! [io & args]
  (binding [*err* (java.io.StringWriter.)]
    (s/breto! (config) args {:io io})))

(deftest lock-records-the-hash-of-every-pinned-version
  (let [{:keys [io hash]} (world)]
    (group! ["alpha@0.9.0"])
    (let [{:keys [code out]} (breto! io "lock" (path "shared"))]
      (is (= 0 code) out))
    (is (= {"alpha@0.9.0" (here {:sha256 (hash "0.9.0") :asset "alpha"})}
           (:entries (lockfile/read-lock (path "shared" "breto.lock")))))
    (testing "the pinned version is installed beside, not activated"
      (is (not (fs/exists? (path "bin" "alpha")))))
    (testing "--check passes while the file is current"
      (is (= 0 (:code (breto! io "lock" (path "shared") "--check")))))
    (testing "a new pin makes --check fail and lock replace the entry"
      (group! ["alpha@1.0.0"])
      (is (= 1 (:code (breto! io "lock" (path "shared") "--check"))))
      (is (= 0 (:code (breto! io "lock" (path "shared")))))
      (is (= {"alpha@1.0.0" (here {:sha256 (hash "1.0.0") :asset "alpha"})}
             (:entries (lockfile/read-lock (path "shared" "breto.lock"))))))))

(deftest a-locked-hash-must-match
  (let [{:keys [io]} (world)]
    (group! ["alpha@0.9.0"])
    (spit (path "shared" "breto.lock") (pr-str {"alpha@0.9.0" (here {:sha256 (apply str (repeat 64 "0")) :asset "alpha"})}))
    (fs/create-dirs (path "app"))
    (spit (path "app" ".breto.edn") (pr-str {:packages ["@toolchain"]}))
    (let [{:keys [code out]} (breto! io "lock" (path "shared"))]
      (is (= 1 code))
      (is (str/includes? out "alpha")))
    (is (not= 0 (:code (breto! io "env" "--dir" (path "app")))))
    (testing "the wrong entry is not replaced"
      (is (= (apply str (repeat 64 "0")) (get-in (lockfile/read-lock (path "shared" "breto.lock")) [:entries "alpha@0.9.0" :platforms (platform/detect) :sha256]))))))

(deftest a-pinned-version-missing-from-the-lock-warns-or-fails
  (let [{:keys [io]} (world)]
    (group! ["alpha@0.9.0"])
    (spit (path "shared" "breto.lock") (pr-str {"alpha@1.0.0" (here {:sha256 "x"})}))
    (fs/create-dirs (path "app"))
    (spit (path "app" ".breto.edn") (pr-str {:packages ["@toolchain"]}))
    (testing ":require-locked refuses it"
      (let [err (java.io.StringWriter.)
            {:keys [code]} (binding [*err* err]
                             (s/breto! (assoc (config) :require-locked true) ["env" "--dir" (path "app")] {:io io}))]
        (is (= 1 code))
        (is (str/includes? (str err) "is in no lock file"))))
    (testing "otherwise it installs with a warning"
      (let [err (java.io.StringWriter.)
            {:keys [code]} (binding [*err* err]
                             (s/breto! (config) ["env" "--dir" (path "app")] {:io io}))]
        (is (= 0 code))
        (is (str/includes? (str err) "[WARN] alpha: 0.9.0 is in no lock file of the registry directories"))))))

(deftest a-machine-lock-entry-without-a-hash-keeps-the-registry-lock
  (let [{:keys [io]} (world)]
    (group! ["alpha@0.9.0"])
    (spit (path "shared" "breto.lock") (pr-str {"alpha@0.9.0" (here {:sha256 (apply str (repeat 64 "0")) :asset "alpha"})}))
    (spit (path "machine.lock") (pr-str {"alpha" {:version "0.9.0"}}))
    (let [{:keys [code out]} (binding [*err* (java.io.StringWriter.)]
                               (s/breto! (assoc (config) :packages ["alpha"] :lockfile (path "machine.lock")) ["sync"] {:io io}))]
      (is (= 1 code))
      (is (str/includes? out "[FAIL] alpha")))
    (is (not (fs/exists? (path "bin" "alpha"))))))

(deftest an-installed-version-must-match-its-locked-hash
  (let [{:keys [io]} (world)]
    (group! ["alpha@0.9.0"])
    (breto! io "install" "alpha@0.9.0")
    (spit (path "shared" "breto.lock") (pr-str {"alpha@0.9.0" (here {:sha256 (apply str (repeat 64 "0")) :asset "alpha"})}))
    (let [before (slurp (path "shared" "breto.lock"))
          {:keys [code out]} (breto! io "lock" (path "shared"))]
      (is (= 1 code) out)
      (is (= before (slurp (path "shared" "breto.lock")))))))

(deftest lock-passes-over-the-groups-built-into-breto
  (let [{:keys [io hash]} (world)]
    (group! ["alpha@0.9.0"])
    (with-redefs [catalog/builtin (constantly {"@built-in.edn" (pr-str {:members ["alpha@1.0.0"]})})]
      (let [{:keys [code out]} (breto! io "lock" (path "shared"))]
        (is (= 0 code) out)))
    (is (= {"alpha@0.9.0" (here {:sha256 (hash "0.9.0") :asset "alpha"})}
           (:entries (lockfile/read-lock (path "shared" "breto.lock")))))))

(deftest lock-refuses-a-directory-whose-groups-are-not-loaded
  (let [{:keys [io]} (world)]
    (fs/create-dirs (path "clone"))
    (spit (path "clone" "@toolchain.edn") (pr-str {:members ["alpha@0.9.0"]}))
    (spit (path "clone" "breto.lock") (pr-str {"alpha@0.9.0" (here {:sha256 "x" :asset "alpha"})}))
    (let [before (slurp (path "clone" "breto.lock"))
          e (try (breto! io "lock" (path "clone")) nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (= :not-a-registry (:breto/problem (ex-data e))))
      (is (str/includes? (:summary (diagnose/diagnose e {})) "does not read that directory as a registry"))
      (is (some #(str/includes? % ":extra-registries") (:advice (diagnose/diagnose e {}))))
      (testing "the lock file is left as it was"
        (is (= before (slurp (path "clone" "breto.lock"))))))
    (testing "a registry directory without groups still locks to an empty file"
      (is (= 0 (:code (breto! io "lock" (path "shared"))))))))

(deftest a-finished-lock-is-no-running-run
  (let [{:keys [io]} (world)]
    (group! ["alpha@0.9.0"])
    (is (= 0 (:code (breto! io "lock" (path "shared")))))
    (let [[run] (filter #(= "lock" (:command %)) (report/load-runs))]
      (is (nil? (:running run)) (pr-str run))
      (is (:finished run))
      (is (= ["alpha"] (map :package (:results run)))))))

(deftest an-interrupted-lock-leaves-the-old-file-intact
  (let [{:keys [io]} (world)
        file (path "shared" "breto.lock")]
    (group! ["alpha@0.9.0"])
    (is (= 0 (:code (breto! io "lock" (path "shared")))))
    (let [before (slurp file)]
      (group! ["alpha@1.0.0"])
      ;; The write fails part-way whichever way it is made: a spit stops half
      ;; way, and an atomic write stops before its rename.
      (let [real spit
            atomic bfs/atomic-write!]
        (with-redefs [bfs/atomic-write! (fn [p text & [opts]]
                                          (atomic p text (cond-> opts
                                                          (= "breto.lock" (str (fs/file-name p)))
                                                          (assoc :ops (fake/failing :move 1)))))
                      spit (fn [f text & opts]
                        (if (= "breto.lock" (str (fs/file-name f)))
                          (do (real f (subs text 0 (quot (count text) 2)))
                              (throw (ex-info "disk full" {})))
                          (apply real f text opts)))]
        (try (breto! io "lock" (path "shared")) (catch Exception _))))
      (is (= before (slurp file))))))

(def ^:private refusal
  "this breto cannot verify the lock entry of alpha 0.9.0; run breto update breto")

(defn- everywhere
  "A lock entry holding `hashes` for every platform."
  [hashes]
  {:platforms (zipmap platform/known (repeat hashes))})

(deftest a-hash-of-an-unknown-kind-is-refused-before-any-request
  (doseq [installed? [false true]
          hashes [{:sha256 (apply str (repeat 64 "0")) :hash-kind "invented"} {:hash-kind "invented"}]
          [place settings args] [["a registry lock" {} ["install" "alpha@0.9.0"]]
                                 ["--locked" {:packages ["alpha"]} ["update" "--locked"]]
                                 ["sync" {:packages ["alpha"]} ["sync"]]
                                 ["breto lock" {} ["lock" "SHARED"]]
                                 ["breto lock for another platform" {}
                                  ["lock" "SHARED" "--platforms" (first (remove #{(platform/detect)} (sort platform/known)))]]]]
    (testing (str place (when installed? ", installed") ", " (keys hashes))
      (s/with-root
        #(let [{:keys [io requests]} (world)
               machine? (:packages settings)]
           (group! ["alpha@0.9.0"])
           (when installed? (breto! io "install" "alpha@0.9.0"))
           (reset! requests [])
           (if machine?
             (spit (path "machine.lock") (pr-str {"alpha" (assoc (everywhere hashes) :version "0.9.0")}))
             (spit (path "shared" "breto.lock") (pr-str {"alpha@0.9.0" (everywhere hashes)})))
           (let [{:keys [code out]} (binding [*err* (java.io.StringWriter.)]
                                      (s/breto! (cond-> (merge (config) settings) machine? (assoc :lockfile (path "machine.lock")))
                                                (replace {"SHARED" (path "shared")} args) {:io io}))]
             (is (= 1 code) out)
             (is (str/includes? out refusal) out)
             (is (str/includes? out "Run breto update breto"))
             (is (= [] @requests))))))))

(deftest a-machine-lock-hash-without-a-kind-replaces-a-registry-hash-with-its-kind
  (let [{:keys [io hash]} (world)]
    (group! ["alpha@0.9.0"])
    (spit (path "shared" "breto.lock") (pr-str {"alpha@0.9.0" (everywhere {:sha256 "x" :hash-kind "invented"})}))
    (spit (path "machine.lock") (pr-str {"alpha" (assoc (everywhere {:sha256 (hash "0.9.0")}) :version "0.9.0")}))
    (let [{:keys [code out]} (binding [*err* (java.io.StringWriter.)]
                               (s/breto! (assoc (config) :packages ["alpha"] :lockfile (path "machine.lock")) ["sync"] {:io io}))]
      (is (= 0 code) out))))

(deftest lock-writes-the-kind-the-store-recorded
  (let [{:keys [io hash]} (world)]
    (group! ["alpha@0.9.0"])
    (breto! io "install" "alpha@0.9.0")
    (store/write-meta! {:store (path "store")} "alpha" "0.9.0" {:sha256 (hash "0.9.0") :hash-kind "invented" :asset "alpha"})
    (is (= 0 (:code (breto! io "lock" (path "shared")))))
    (is (= {"alpha@0.9.0" (here {:sha256 (hash "0.9.0") :hash-kind "invented" :asset "alpha"})}
           (:entries (lockfile/read-lock (path "shared" "breto.lock")))))))

(deftest an-unknown-kind-under-one-named-platform-refuses-before-any-request
  (let [{:keys [io requests]} (world)
        other (first (remove #{(platform/detect)} (sort platform/known)))
        file (path "shared" "breto.lock")]
    (group! ["alpha@0.9.0"])
    (spit file (pr-str {"alpha@0.9.0" {:platforms {other {:sha256 "ab" :hash-kind "invented" :asset "alpha"}}}}))
    (let [before (slurp file)
          {:keys [code out]} (breto! io "lock" (path "shared") "--platforms" (str (platform/detect) "," other))]
      (is (= 1 code) out)
      (is (str/includes? out refusal) out)
      (is (= [] @requests))
      (is (= before (slurp file)))
      (is (not (fs/exists? (path "store" "alpha")))))
    (testing "a platform that is not named refuses nothing and keeps its kind"
      (is (= 0 (:code (breto! io "lock" (path "shared")))))
      (is (= {:sha256 "ab" :hash-kind "invented" :asset "alpha"}
             (get-in (lockfile/read-lock file) [:entries "alpha@0.9.0" :platforms other]))))))
