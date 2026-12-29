;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.takeover-test
  "Updates and syncs that replace the running breto. The new breto is a real
  process: a package whose program starts babashka on `continue!`, which runs
  breto with the same fake network, and knows a kind of hash that the breto
  of the test does not."
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [breto.checksum :as checksum]
            [breto.commands]
            [breto.lockfile :as lockfile]
            [breto.main :as main]
            [breto.platform :as platform]
            [breto.report :as report]
            [breto.runner]
            [breto.store :as store]
            [breto.support :as s :refer [path]]
            [breto.takeover :as takeover]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(def ^:private registry "registry-acme-toolchains")

(defn- append! [file line]
  (spit (path file) (str line "\n") :append true))

(defn- lines [file]
  (if (fs/exists? (path file)) (str/split-lines (slurp (path file))) []))

(defn- network
  "The fake network `world` recorded, noting every download and hook as one
  made by `who`."
  [who]
  (let [{:keys [files texts]} (edn/read-string (slurp (path "network.edn")))
        io (s/fake-io files texts (atom []))]
    (assoc io
           :download! (fn [url dest & more]
                        (append! "downloads" (str who " " (last (str/split url #"/download/"))))
                        (apply (:download! io) url dest more))
           :run-hook (fn [{:keys [command]}]
                       (append! "hooks" (str who " " (str/join " " command)))
                       {:exit 0 :err ""}))))

(defn continue!
  "Runs breto as `version` with `args` in the world under `root`, in the
  process the program of the package breto starts."
  [root version args]
  (binding [s/*root* root
            report/*state-home* (str (fs/path root "state"))]
    (with-redefs [checksum/hash-kinds #{"invented"}]
      (append! "starts" version)
      (main/run args {:io (network "new") :running version
                      :reporter (constantly (fn [_])) :sleep-second! (fn [])}))))

(defn- breto-program
  "The program of breto `version`."
  [version]
  (let [code (pr-str `(do (require '~'breto.takeover-test)
                          (System/exit ((resolve '~'breto.takeover-test/continue!) ~(str s/*root*) ~version *command-line-args*))))]
    (s/file! (str "breto-" version ".clj") code)
    (str "#!/bin/sh\n"
         "exec '" (takeover/executable) "' --classpath '" (s/absolute-classpath) ":" (fs/absolutize "test") "' '"
         (path "files" (str "breto-" version ".clj")) "' \"$@\" >>'" (path "new.log") "' 2>&1\n")))

(defn- released
  "The files of `releases`, maps of :repo, :version and the :assets of a
  release, name to file, by URL."
  [releases]
  (into {} (for [{:keys [repo version assets]} releases
                 [asset file] assets]
             [(str "https://github.com/acme/" repo "/releases/download/" version "/" asset) file])))

(defn- toolchains
  "The release `version` of the published registry acme/toolchains, whose
  group @base has `members`."
  [version members]
  (let [tree (path (str "toolchains-" version))
        archive (path "files" (str "toolchains-" version ".tar.gz"))]
    (run! fs/create-dirs [tree (path "files")])
    (spit (str (fs/path tree "@base.edn")) (pr-str {:members members}))
    ;; bsdtar reads an argument beginning with @ as an archive to include
    (process/shell {:dir tree} "tar" "-czf" archive "./@base.edn")
    {:repo "toolchains" :version version
     :assets {(str "toolchains-" version ".tar.gz") archive
              (str "toolchains_" version "_SHA256SUMS")
              (s/file! (str "sums-" version) (str (s/sha256 archive) "  toolchains-" version ".tar.gz\n"))}}))

(defn- world!
  "breto 1.0.0, 2.0.0 and 3.0.0, 2.0.0 being the latest and running `program`
  when given, tool 1.0.0, and `published`, releases of acme/toolchains, the
  last being the latest. breto 1.0.0 is installed."
  ([] (world! nil []))
  ([program published]
   (doseq [name ["breto" "tool"]]
     (s/define! name {:source {:github (str "acme/" name)} :tag-prefix "" :asset name :verify false}))
   (let [files (released (into [{:repo "tool" :version "1.0.0" :assets {"tool" (s/file! "tool" "#!/bin/sh\necho tool\n")}}
                                {:repo "breto" :version "1.0.0" :assets {"breto" (s/file! "breto-1.0.0" "#!/bin/sh\necho 1\n")}}
                                {:repo "breto" :version "2.0.0"
                                 :assets {"breto" (s/file! "breto-2.0.0" (or program (breto-program "2.0.0")))}}
                                {:repo "breto" :version "3.0.0" :assets {"breto" (s/file! "breto-3.0.0" (breto-program "3.0.0"))}}]
                               published))
         latest (fn [repo version] [(str "https://github.com/acme/" repo "/releases/latest") (str "{\"tag_name\":\"" version "\"}")])]
     (spit (path "network.edn")
           (pr-str {:files files
                    :texts (merge (into {} (for [[url file] files :when (str/ends-with? url "SHA256SUMS")] [url (slurp file)]))
                                  (into {} (for [{:keys [version assets]} published]
                                             [(str "https://api.github.com/repos/acme/toolchains/releases/tags/" version)
                                              (str "{\"tag_name\":\"" version "\",\"assets\":["
                                                   (str/join "," (for [asset (keys assets)] (str "{\"name\":\"" asset "\"}"))) "]}")]))
                                  (into {} [(latest "tool" "1.0.0") (latest "breto" "2.0.0")])
                                  (when-let [{:keys [version]} (last published)]
                                    (into {} [(latest "toolchains" version)])))})))
   (s/breto! {} ["install" "breto@1.0.0"] {:io (network "setup")})))

(defn- everywhere [hashes]
  {:platforms (zipmap platform/known (repeat hashes))})

(defn- tool-hash []
  (s/sha256 (path "files" "tool")))

(defn- lock-tool!
  "Locks tool 1.0.0 in the registry directory with `hashes`."
  [hashes]
  (spit (path "packages" "breto.lock") (pr-str {"tool@1.0.0" (everywhere hashes)})))

(defn- config [settings]
  (merge {:packages ["breto" "tool@1.0.0"]
          :lockfile (path "machine.lock")
          :hooks {:installed ["installed" "{package}" "{version}"] :failed ["failed" "{package}"]
                  :finished ["finished" "{installed}" "{failed}"] :locked ["locked"]}}
         settings))

(defn- breto!
  "Runs `args` as the breto 1.0.0 of the store, with `overrides` in the context."
  ([settings args] (breto! settings args {}))
  ([settings args overrides]
   (let [err (java.io.StringWriter.)]
     (update (binding [*err* err]
               (s/breto! (config settings) args (merge {:io (network "old") :running "1.0.0"} overrides)))
             :out str err))))

(defn- active [name]
  (store/current-version {:store (path "store")} name))

(defn- handovers []
  (map str (fs/glob (path "state" "breto") "handover-*")))

(defn- last-run [command]
  (first (filter #(= command (:command %)) (report/load-runs))))

(defn- outcomes [run]
  (map (juxt :package :version :status) (:results run)))

(defn- new-log []
  (if (fs/exists? (path "new.log")) (slurp (path "new.log")) ""))

(deftest an-update-that-replaces-breto-finishes-in-the-new-one
  (world!)
  (lock-tool! {:sha256 (tool-hash) :hash-kind "invented"})
  (let [{:keys [code out]} (breto! {} ["update"])]
    (is (= 0 code) (str out (new-log))))
  (is (= ["2.0.0"] (lines "starts")))
  (is (= ["old 2.0.0/breto" "new 1.0.0/tool"] (remove #(str/starts-with? % "setup") (lines "downloads"))))
  (testing "one finished report covers both processes"
    (let [run (last-run "update")]
      (is (:finished run))
      (is (= [["breto" "2.0.0" :installed] ["tool" "1.0.0" :installed]] (outcomes run)))))
  (testing "every hook runs once, the last one over both processes"
    (is (= ["old installed breto 2.0.0" "new installed tool 1.0.0" "new locked" "new finished 2 0"] (lines "hooks"))))
  (is (= "2.0.0" (get-in (lockfile/read-lock (path "machine.lock")) [:entries "breto" :version])))
  (is (= "1.0.0" (get-in (lockfile/read-lock (path "machine.lock")) [:entries "tool" :version])))
  (is (empty? (handovers))))

(deftest a-breto-outside-the-store-goes-on-and-names-the-entry-it-cannot-verify
  (world!)
  (lock-tool! {:sha256 (tool-hash) :hash-kind "invented"})
  (let [{:keys [code out]} (breto! {} ["update"] {:running nil})]
    (is (= 1 code))
    (is (str/includes? out "this breto cannot verify the lock entry of tool 1.0.0; run breto update breto"))
    (is (not (str/includes? out "checksum mismatch"))))
  (is (= [] (lines "starts")))
  (is (= ["old 2.0.0/breto"] (remove #(str/starts-with? % "setup") (lines "downloads")))))

(deftest a-sync-that-replaces-breto-finishes-in-the-new-one
  (world!)
  (spit (path "machine.lock")
        (pr-str {"breto" (assoc (everywhere {:sha256 (s/sha256 (path "files" "breto-2.0.0"))}) :version "2.0.0")
                 "tool" (assoc (everywhere {:sha256 (tool-hash) :hash-kind "invented"}) :version "1.0.0")}))
  (let [before (slurp (path "machine.lock"))
        {:keys [code out]} (breto! {} ["sync"])]
    (is (= 0 code) (str out (new-log)))
    (is (= before (slurp (path "machine.lock")))))
  (is (= ["2.0.0"] (lines "starts")))
  (is (= "1.0.0" (active "tool")))
  (is (= [["breto" "2.0.0" :installed] ["tool" "1.0.0" :installed]] (outcomes (last-run "sync"))))
  (is (= "new finished 2 0" (last (lines "hooks")))))

(deftest a-new-breto-that-does-not-take-over-fails-the-run
  (doseq [[why program shown] [["it ends early" "#!/bin/sh\nexit 3\n" "Exit code: 3"]
                               ["it cannot start" "#!/nonexistent/interpreter\n" "did not start"]]]
    (testing why
      (s/with-root
        #(do (world! program [])
             (let [{:keys [code out]} (breto! {} ["update"])]
               (is (= 1 code))
               (is (str/includes? out shown) out)
               (is (str/includes? out (path "store" "breto" "2.0.0" "breto")))
               (is (str/includes? out (str (path "store" "breto" "1.0.0" "breto") " use breto 1.0.0"))))
             (is (nil? (active "tool")))
             (is (= ["old installed breto 2.0.0" "old failed breto" "old locked" "old finished 1 1"] (lines "hooks")))
             (is (= [["breto" "2.0.0" :installed] ["breto" "2.0.0" :failed]] (outcomes (last-run "update"))))
             (is (:finished (last-run "update")))
             (is (= "2.0.0" (get-in (lockfile/read-lock (path "machine.lock")) [:entries "breto" :version])))
             (is (empty? (handovers))))))))

(defn- with-toolchains
  "Settings reading the registry acme/toolchains beside the test's."
  []
  {:packages ["breto" "@base"]
   :registries [(path "packages") {:github "acme/toolchains" :signature false}]})

(defn- installs-toolchains!
  "Installs `release` of acme/toolchains, then publishes `newer` beside it."
  [release newer]
  (world! nil [release])
  (binding [*err* (java.io.StringWriter.)]
    (s/breto! {:registries (:registries (with-toolchains)) :packages []} ["update"] {:io (network "setup")}))
  (is (= (:version release) (active registry)))
  (world! nil [release newer]))

(deftest the-new-breto-installs-the-published-registries
  (installs-toolchains! (toolchains "2026.1.1" ["tool"]) (toolchains "2026.2.1" ["tool@1.0.0"]))
  (let [{:keys [code out]} (breto! (with-toolchains) ["update"])]
    (is (= 0 code) (str out (new-log))))
  (is (= ["2.0.0"] (lines "starts")))
  (is (= "2026.2.1" (active registry)))
  (is (= ["old 2.0.0/breto"] (filter #(str/starts-with? % "old") (lines "downloads"))))
  (is (some #(str/starts-with? % "new 2026.2.1/") (lines "downloads"))))

(deftest a-pin-that-arrives-with-the-registries-starts-the-new-breto-once
  (installs-toolchains! (toolchains "2026.1.1" ["breto@1.0.0" "tool"]) (toolchains "2026.2.1" ["breto@2.0.0" "tool"]))
  (let [{:keys [code out]} (breto! (assoc (with-toolchains) :packages ["@base"]) ["update"])]
    (is (= 0 code) (str out (new-log))))
  (is (= ["2.0.0"] (lines "starts")))
  (is (= [["breto" "1.0.0" :current] [registry "2026.2.1" :installed] ["breto" "2.0.0" :installed] ["tool" "1.0.0" :installed]]
         (outcomes (last-run "update")))
      "nothing the old process installed is installed or counted again"))

(deftest a-continuation-installs-a-newer-breto-without-starting-it
  (installs-toolchains! (toolchains "2026.1.1" ["breto" "tool"]) (toolchains "2026.2.1" ["breto@3.0.0" "tool"]))
  (let [{:keys [code out]} (breto! (assoc (with-toolchains) :packages ["@base"]) ["update"])]
    (is (= 0 code) (str out (new-log))))
  (is (= ["2.0.0"] (lines "starts")))
  (is (= "3.0.0" (active "breto")))
  (is (str/includes? (new-log) "[WARN] breto: breto 2.0.0 finishes this run")))

(deftest failures-of-both-processes-count
  (testing "a package that fails in the new process"
    (world!)
    (lock-tool! {:sha256 (apply str (repeat 64 "0")) :hash-kind "invented"})
    (is (= 1 (:code (breto! {} ["update"]))))
    (is (= [["breto" "2.0.0" :installed] ["tool" "1.0.0" :failed]] (outcomes (last-run "update")))))
  (testing "one that failed before the handover"
    (s/with-root
      #(do (world!)
           (s/define! "cosign" {:source {:github "acme/cosign"} :asset "cosign" :verify false})
           (is (= 1 (:code (breto! {:packages ["cosign" "breto" "tool@1.0.0"]} ["update"]))))
           (is (= ["2.0.0"] (lines "starts")))
           (is (= [["cosign" nil :failed] ["breto" "2.0.0" :installed] ["tool" "1.0.0" :installed]] (outcomes (last-run "update"))))
           (is (= "new finished 2 1" (last (lines "hooks"))))))))

(deftest runs-that-start-no-other-breto
  (testing "nothing is left to do"
    (world!)
    (is (= 0 (:code (breto! {} ["update" "breto"]))))
    (is (= "2.0.0" (active "breto")))
    (is (= [] (lines "starts"))))
  (testing "a pin moves breto back"
    (s/with-root
      #(do (world!)
           (is (= 0 (:code (breto! {:pins {"breto" "1.0.0"}} ["update"] {:running "2.0.0"}))))
           (is (= "1.0.0" (active "tool")))
           (is (= [] (lines "starts"))))))
  (testing "the run installs for another platform"
    (s/with-root
      #(let [foreign (first (remove #{(platform/detect)} (sort platform/known)))]
         (world!)
         (is (= 0 (:code (breto! {} ["update" "--platform" foreign]))))
         (is (= [] (lines "starts"))))))
  (testing "breto is not configured"
    (s/with-root
      #(do (world!)
           (is (= 0 (:code (breto! {:packages ["tool@1.0.0"]} ["update"]))))
           (is (= "1.0.0" (active "breto")))
           (is (= [] (lines "starts")))))))

(deftest a-takeover-needs-every-condition
  (let [cfg {:store (path "store")}
        ctx {:config cfg :running "1.0.0"}
        result {:package "breto" :version "2.0.0" :status :installed}]
    (fs/create-dirs (path "store" "breto" "2.0.0"))
    (fs/create-sym-link (path "store" "breto" "current") "2.0.0")
    (is (takeover/due? ctx result))
    (is (not (takeover/due? (dissoc ctx :running) result)))
    (is (not (takeover/due? (assoc ctx :continued? true) result)))
    (is (not (takeover/due? ctx (assoc result :status :current))))
    (is (not (takeover/due? ctx (assoc result :status :failed))))
    (is (not (takeover/due? ctx (assoc result :version "3.0.0"))) "it is not the active version")
    (is (not (takeover/due? (assoc ctx :running "2.0.0") result)))
    (is (not (takeover/due? (assoc ctx :running "3.0.0") result)))
    (is (not (takeover/due? (assoc-in ctx [:config :platform] (first (remove #{(platform/detect)} platform/known))) result)))))

(deftest a-handover-is-taken-once-and-only-by-its-command
  (let [id "0b8f7a52-6a0e-4a53-9d53-1f6a3cf0a111"
        file (path "state" "breto" (str "handover-" id ".edn"))
        handed {:format 1 :command "update" :results [{:package "breto" :version "2.0.0" :status :installed}] :later "ignored"}]
    (fs/create-dirs (fs/parent file))
    (spit file (pr-str handed))
    (is (nil? (takeover/take! "sync" id)))
    (is (fs/exists? file))
    (is (= handed (takeover/take! "update" id)))
    (is (not (fs/exists? file)))
    (is (nil? (takeover/take! "update" id)))
    (is (nil? (takeover/take! "update" nil)))
    (is (nil? (takeover/take! "update" "../last-run")))))

(deftest the-running-version-is-the-directory-of-the-program-in-the-store
  (let [cfg {:store (path "store")}
        program (path "store" "breto" "1.0.0" "breto")]
    (is (nil? (takeover/running-version cfg "/usr/bin/bb")) "the store holds no breto")
    (fs/create-dirs (fs/parent program))
    (spit program "")
    (fs/create-sym-link (path "store" "breto" "current") "1.0.0")
    (is (= "1.0.0" (takeover/running-version cfg (str (fs/real-path program)))))
    (is (= "1.0.0" (takeover/running-version cfg (str (fs/real-path (path "store" "breto" "current" "breto"))))))
    (testing "a store reached through a link"
      (fs/create-sym-link (path "linked") (path "store"))
      (is (= "1.0.0" (takeover/running-version {:store (path "linked")} (str (fs/real-path program))))))
    (is (nil? (takeover/running-version cfg (takeover/executable))))
    (is (nil? (takeover/running-version cfg nil)))))

(deftest the-executable-is-the-real-path-of-the-running-program
  (let [program (takeover/executable)]
    (is (fs/executable? program))
    (is (= program (str (fs/real-path program))))
    (testing "it is the babashka that runs the tests"
      (is (= (System/getProperty "babashka.version")
             (last (str/split (str/trim (:out (process/shell {:out :string} program "--version"))) #"[ v]"))))))
  (when (fs/exists? "/proc/self/exe")
    (is (= (str (fs/real-path "/proc/self/exe")) (takeover/executable)))))
