;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.env-test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [breto.commands]
            [breto.diagnose :as diagnose]
            [breto.env :as env]
            [breto.inputs :as inputs]
            [breto.main :as main]
            [breto.project :as project]
            [breto.projects :as projects]
            [breto.sealed :as sealed]
            [breto.store :as store]
            [breto.support :as s :refer [path]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(defn- world
  "Packages alpha and beta, each with releases 1.0.0 (the latest) and 0.9.0."
  []
  (doseq [name ["alpha" "beta"]]
    (s/define! name {:source {:github (str "acme/" name)} :asset name :verify false}))
  (s/fake-io (into {} (for [name ["alpha" "beta"] version ["0.9.0" "1.0.0"]]
                        [(str "https://github.com/acme/" name "/releases/download/v" version "/" name)
                         (s/file! (str name "-" version) (str "#!/bin/sh\necho " name " " version "\n"))]))
             (into {} (for [name ["alpha" "beta"]]
                        [(str "https://github.com/acme/" name "/releases/latest") "{\"tag_name\":\"v1.0.0\"}"]))
             (atom [])))

(defn- project! [dir packages]
  (fs/create-dirs (path dir))
  (spit (path dir ".breto.edn") (pr-str {:packages packages})))

(def ^:private config {:packages ["alpha"] :env-dir nil})

(defn- env! [io dir & args]
  (let [err (java.io.StringWriter.)
        result (binding [*err* err]
                 (s/breto! (assoc config :env-dir (path "envs")) (concat ["env" "--dir" (path dir)] args) {:io io}))]
    (assoc result :err (str err))))

(defn- exported-path [out]
  (second (re-find #"export PATH='([^']*)'" out)))

(deftest projects-get-their-versions-first-on-path
  (let [io (world)]
    (s/breto! (assoc config :env-dir (path "envs")) ["update"] {:io io})
    (project! "app" ["alpha@0.9.0" "beta"])
    (let [{:keys [code out err]} (env! io "app/src")]
      (is (= 0 code) err)
      (is (str/includes? err "2 installed"))
      (let [bin (first (str/split (exported-path out) #":"))]
        (is (str/starts-with? bin (path "envs")))
        (is (= "#!/bin/sh\necho alpha 0.9.0\n" (slurp (str (fs/path bin ".." "targets" "alpha")))))
        (is (= "#!/bin/sh\necho beta 1.0.0\n" (slurp (str (fs/path bin ".." "targets" "beta")))))
        (is (str/includes? out (str "export BRETO_PROJECT='" (path "app") "'")))))
    (testing "the global versions stay as they were"
      (is (= "#!/bin/sh\necho alpha 1.0.0\n" (slurp (path "bin" "alpha"))))
      (is (not (fs/exists? (path "bin" "beta")))))
    (testing "a second run installs nothing"
      (let [{:keys [code err]} (env! io "app")]
        (is (= 0 code))
        (is (not (str/includes? err "installed")))))))

(deftest unversioned-packages-use-the-active-version
  (let [io (world)]
    (s/breto! (assoc config :env-dir (path "envs")) ["install" "alpha@0.9.0"] {:io io})
    (project! "app" ["alpha"])
    (let [{:keys [out]} (env! io "app")
          bin (first (str/split (exported-path out) #":"))]
      (is (= "#!/bin/sh\necho alpha 0.9.0\n" (slurp (str (fs/path bin ".." "targets" "alpha"))))))))

(deftest the-bin-dir-holds-only-what-the-project-lists
  (let [io (world)]
    (project! "app" ["alpha" "beta"])
    (let [bin (first (str/split (exported-path (:out (env! io "app"))) #":"))]
      (project! "app" ["beta"])
      (env! io "app")
      (is (= ["beta"] (map (comp str fs/file-name) (fs/list-dir bin)))))))

(deftest path-entries-of-other-projects-are-replaced
  (let [cfg {:env-dir (path "envs")}]
    (is (= (str (path "envs" "b" "bin") ":/usr/bin:/bin")
           (env/path-value cfg (path "envs" "b" "bin") (str (path "envs" "a" "bin") ":/usr/bin::/bin:/usr/bin"))))))

(deftest exports-for-github-actions-leave-path-to-github-path
  (let [lines (str/split-lines (env/exports :github "/b:/usr/bin" "/p" "/b" ["/p/.breto.edn"]
                                            {"A" "it's x" "M" "one\nBRETO_EOF_0\ntwo"}))]
    (is (= ["A=it's x" "M<<BRETO_EOF_1" "one" "BRETO_EOF_0" "two" "BRETO_EOF_1"
            "BRETO_ENV_VARS=A M" "BRETO_PROJECT=/p" "BRETO_ENV_BIN=/b" "BRETO_ENV_FILES=/p/.breto.edn"]
           lines))))

(deftest exports-quote-for-the-shell
  (let [code (env/exports :sh "/a b:/it's" "/p" "/a b" ["/p/.breto.edn" "/r/@go.edn"])]
    (is (= "/a b:/it's|/p|/a b|/p/.breto.edn:/r/@go.edn"
           (str/trim (:out (process/shell {:out :string} "sh" "-c"
                                          (str code "\nprintf '%s|%s|%s|%s' \"$PATH\" \"$BRETO_PROJECT\" \"$BRETO_ENV_BIN\" \"$BRETO_ENV_FILES\"")))))))
  (testing "variables are quoted too"
    (is (= "/it's x"
           (str/trim (:out (process/shell {:out :string} "sh" "-c"
                                          (str (env/exports :sh "/a" "/p" "/a" [] {"JAVA_HOME" "/it's x"}) "\nprintf '%s' \"$JAVA_HOME\"")))))))
  (let [fish (env/exports :fish "/a:/b" "/p" "/a" ["/p/.breto.edn"] {"JAVA_HOME" "/it's"})]
    (is (str/ends-with? fish "set --global --export PATH '/a' '/b';\nset --global --export BRETO_PROJECT '/p';\nset --global --export BRETO_ENV_BIN '/a';\nset --global --export BRETO_ENV_FILES '/p/.breto.edn';"))
    (is (str/includes? fish "set --global --export JAVA_HOME '/it\\'s';\nset --global --export BRETO_ENV_VARS 'JAVA_HOME';"))))

(deftest gc-keeps-what-projects-use-and-forgets-removed-projects
  (let [io (world)
        cfg (assoc config :env-dir (path "envs") :keep 1 :prune true)]
    (s/breto! cfg ["install" "alpha@0.9.0" "beta"] {:io io})
    (s/breto! cfg ["install" "alpha"] {:io io})
    (project! "app" ["alpha@0.9.0" "beta"])
    (env! io "app")
    (let [{:keys [out]} (s/breto! cfg ["gc"] {:io io})]
      (is (not (str/includes? out "alpha 0.9.0")) out)
      (is (not (str/includes? out "beta removed")) out))
    (fs/delete (path "app" ".breto.edn"))
    (let [{:keys [out]} (s/breto! cfg ["gc"] {:io io})]
      (is (str/includes? out (str "removed the links of " (path "app"))))
      (is (str/includes? out "[OK] removed alpha 0.9.0") out)
      (is (str/includes? out "[OK] beta removed") out))
    (is (empty? (fs/list-dir (path "envs"))))))

(deftest projects-are-found-upwards-and-validated
  (project! "app" ["alpha"])
  (fs/create-dirs (path "app" "a" "b"))
  (is (= (path "app") (project/find-dir (path "app" "a" "b"))))
  (is (nil? (project/find-dir (fs/temp-dir))))
  (spit (path "app" ".breto.edn") "{:packages [1]}")
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":packages must be a vector"
                        (project/read-file (path "app" ".breto.edn"))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no \.breto\.edn"
                        (s/breto! {} ["run" "--dir" (str (fs/temp-dir)) "x"]))))

(deftest env-outside-a-project-leaves-the-project-entered-before
  (fs/create-dirs (path "elsewhere"))
  (let [{:keys [code out err]} (env! (world) "elsewhere")]
    (is (= 0 code) err)
    (is (str/includes? out "unset BRETO_ENV_VARS BRETO_PROJECT BRETO_ENV_BIN BRETO_ENV_FILES"))
    (is (not (str/includes? (exported-path out) (str (path "envs")))))
    (is (= "" (:out (env! (world) "elsewhere" "--shell" "github"))))))

(deftest leaving-restores-what-the-project-replaced
  (is (= "/original x|/usr/bin|unset"
         (:out (process/shell {:out :string} "bash" "--norc" "-c"
                              (str "export JAVA_HOME='/original x'\n"
                                   (env/exports :sh "/a:/usr/bin" "/p" "/a" [] {"JAVA_HOME" "/project"}) "\n"
                                   (env/leaving :sh "/usr/bin") "\n"
                                   "printf %s \"$JAVA_HOME|$PATH|${BRETO_PROJECT-unset}\""))))))

(deftest env-waits-for-the-store-only-to-install
  (let [io (world)
        cfg (assoc config :env-dir (path "envs"))]
    (s/breto! cfg ["install" "alpha"] {:io io})
    (project! "app" ["alpha"])
    (fs/create-dirs (path "store"))
    (let [held (java.util.concurrent.CountDownLatch. 1)
          release (promise)
          holder (future (store/with-store-lock {:store (path "store")} (fn [_]) #(do (.countDown held) @release)))]
      (.await held)
      (try
        (testing "installed versions link while another run holds the store"
          (let [{:keys [code out]} (env! io "app" "--no-wait")]
            (is (= 0 code))
            (is (str/includes? out "export BRETO_PROJECT"))))
        (testing "a missing version fails at once with --no-wait"
          (project! "app" ["alpha@0.9.0"])
          (let [e (try (env! io "app" "--no-wait") nil (catch clojure.lang.ExceptionInfo e e))]
            (is (= :store-busy (:breto/problem (ex-data e))))
            (is (str/includes? (:summary (diagnose/diagnose e {})) "another breto run"))))
        (finally
          (deliver release nil)
          @holder)))))

(deftest no-install-links-what-is-installed-and-names-the-rest
  (let [io (world)
        cfg (assoc config :env-dir (path "envs"))]
    (s/breto! cfg ["install" "alpha"] {:io io})
    (project! "app" ["alpha"])
    (is (= 0 (:code (env! io "app" "--no-install"))))
    (project! "app" ["alpha" "beta@0.9.0"])
    (let [e (try (env! io "app" "--no-install") nil (catch clojure.lang.ExceptionInfo e e))]
      (is (= :env-missing (:breto/problem (ex-data e))))
      (is (= ["beta@0.9.0"] (:missing (ex-data e))))
      (is (str/includes? (first (:advice (diagnose/diagnose e {}))) "eval \"$(breto env)\"")))
    (is (not (fs/exists? (path "store" "beta"))))))

(deftest env-installs-without-the-configured-delay
  (let [io (world)
        cfg (assoc config :env-dir (path "envs") :delay 30)]
    (project! "app" ["alpha@0.9.0" "beta@0.9.0"])
    (let [{:keys [code slept]} (binding [*err* (java.io.StringWriter.)]
                                 (s/breto! cfg ["env" "--dir" (path "app")] {:io io}))]
      (is (= 0 code))
      (is (= 0 slept)))
    (project! "app" ["alpha@1.0.0" "beta@1.0.0"])
    (let [{:keys [slept]} (binding [*err* (java.io.StringWriter.)]
                            (s/breto! cfg ["env" "--dir" (path "app") "--delay" "2"] {:io io}))]
      (is (= 2 slept) "--delay still paces the download that follows another"))))

(deftest installing-a-superseded-package-warns
  (let [io (world)]
    (s/define! "alpha" {:source {:github "acme/alpha"} :asset "alpha" :verify false :superseded-by "beta"})
    (let [{:keys [code out]} (s/breto! (assoc config :env-dir (path "envs")) ["install" "alpha"] {:io io})]
      (is (= 0 code))
      (is (str/includes? out "[WARN] alpha: superseded by beta")))))

(deftest a-shared-group-pins-the-versions-of-projects
  (let [io (world)
        shared (path "shared")]
    (fs/create-dirs shared)
    (spit (str (fs/path shared "@toolchain.edn")) (pr-str {:members ["alpha@0.9.0" "beta@1.0.0"]}))
    (project! "app" ["@toolchain"])
    (let [env! (fn [] (let [err (java.io.StringWriter.)
                            result (binding [*err* err]
                                     (s/breto! (assoc config :env-dir (path "envs") :registries [(path "packages") shared])
                                               ["env" "--dir" (path "app")] {:io io}))]
                        (assoc result :err (str err))))
          bin #(first (str/split (exported-path (:out %)) #":"))
          first-run (env!)]
      (is (= 0 (:code first-run)) (:err first-run))
      (is (= "#!/bin/sh\necho alpha 0.9.0\n" (slurp (str (fs/path (bin first-run) ".." "targets" "alpha")))))
      (testing "a new version in the shared group reaches the project on its next env"
        (spit (str (fs/path shared "@toolchain.edn")) (pr-str {:members ["alpha@1.0.0" "beta@1.0.0"]}))
        (let [second-run (env!)]
          (is (= 0 (:code second-run)) (:err second-run))
          (is (= "#!/bin/sh\necho alpha 1.0.0\n" (slurp (str (fs/path (bin second-run) ".." "targets" "alpha"))))))))))

(defn- shared-world
  "world with a registry directory `shared` holding @toolchain, pinning
  alpha to `version`, and a project app using it."
  [version]
  (let [io (world)]
    (fs/create-dirs (path "shared"))
    (spit (path "shared" "@toolchain.edn") (pr-str {:members [(str "alpha@" version)]}))
    (project! "app" ["@toolchain"])
    io))

(def ^:private shared-config
  (delay {:packages ["beta"] :env-dir nil}))

(defn- shared! [io & args]
  (s/breto! (assoc @shared-config :env-dir (path "envs") :registries [(path "packages") (path "shared")]) args {:io io}))

(defn- linked-alpha []
  (let [bin (:bin (first (filter #(= (path "app") (:project %)) (env/environments {:env-dir (path "envs")}))))]
    (slurp (str (fs/path bin ".." "targets" "alpha")))))

(deftest env-exports-the-files-its-packages-and-profiles-come-from
  (let [io (shared-world "0.9.0")
        {:keys [out]} (binding [*err* (java.io.StringWriter.)] (shared! io "env" "--dir" (path "app")))]
    (is (str/includes? out (str "export BRETO_ENV_FILES='" (path "app" ".breto.edn") ":" (path "shared" "@toolchain.edn")
                                ":" (env/selection-path {:env-dir (path "envs")} (path "app")) "'")))))

(deftest update-moves-projects-to-the-versions-their-groups-name
  (let [io (shared-world "0.9.0")]
    (binding [*err* (java.io.StringWriter.)] (shared! io "env" "--dir" (path "app")))
    (is (= "#!/bin/sh\necho alpha 0.9.0\n" (linked-alpha)))
    (spit (path "shared" "@toolchain.edn") (pr-str {:members ["alpha@1.0.0"]}))
    (let [{:keys [code out]} (shared! io "update")]
      (is (= 0 code) out)
      (is (= "#!/bin/sh\necho alpha 1.0.0\n" (linked-alpha))))
    (testing "the project's version is installed beside, not activated"
      (is (not (fs/exists? (path "bin" "alpha"))))
      (is (= "#!/bin/sh\necho beta 1.0.0\n" (slurp (path "bin" "beta")))))
    (testing "the old version is free for gc"
      (s/breto! (assoc @shared-config :env-dir (path "envs") :registries [(path "packages") (path "shared")] :prune true :keep 1) ["gc"] {:io io})
      (is (= ["1.0.0"] (map :version (store/versions {:store (path "store")} "alpha")))))))

(deftest update-of-named-packages-leaves-projects-alone
  (let [io (shared-world "0.9.0")]
    (binding [*err* (java.io.StringWriter.)] (shared! io "env" "--dir" (path "app")))
    (spit (path "shared" "@toolchain.edn") (pr-str {:members ["alpha@1.0.0"]}))
    (shared! io "update" "beta")
    (is (= "#!/bin/sh\necho alpha 0.9.0\n" (linked-alpha)))))

(deftest a-broken-project-keeps-its-links
  (let [io (shared-world "0.9.0")]
    (binding [*err* (java.io.StringWriter.)] (shared! io "env" "--dir" (path "app")))
    (spit (path "app" ".breto.edn") "{:packages [\"@nothing\"]}")
    (let [{:keys [code out]} (shared! io "update")]
      (is (= 0 code))
      (is (str/includes? out (str "[WARN] project " (path "app") " keeps its links: unknown group @nothing")))
      (is (= "#!/bin/sh\necho alpha 0.9.0\n" (linked-alpha))))))

(deftest a-child-shell-can-restore-the-replaced-values
  (is (= "/original x"
         (:out (process/shell {:out :string} "bash" "--norc" "-c"
                              (str "export JAVA_HOME='/original x'\n"
                                   (env/exports :sh "/a" "/p" "/a" [] {"JAVA_HOME" "/project"})
                                   "\n" (fs/which "bash") " --norc -c 'printf %s \"$__breto_saved_JAVA_HOME\"'"))))))

(deftest projects-are-named-without-dots-and-by-the-logical-directory
  (fs/create-dirs (path "real" "app"))
  (spit (path "real" "app" ".breto.edn") "{:packages [\"a\"]}")
  (fs/create-sym-link (path "link") (path "real"))
  (is (= (path "real" "app") (project/find-dir (str (path "real" "app") "/."))))
  (is (= (path "link" "app") (project/find-dir "." {"PWD" (path "link" "app")} (path "real" "app"))))
  (testing "a PWD naming another directory is ignored"
    (is (= (path "real" "app") (project/find-dir "." {"PWD" (path)} (path "real" "app"))))))

(defn- envs []
  (if (fs/directory? (path "envs"))
    (sort (map str (fs/list-dir (path "envs"))))
    []))

(deftest one-directory-has-one-environment-whatever-path-names-it
  (let [io (world)]
    (project! "real/app" ["alpha"])
    (fs/create-sym-link (path "link") (path "real"))
    (is (= 0 (:code (env! io "real/app"))))
    (let [{:keys [code out err]} (env! io "link/app")]
      (is (= 0 code) err)
      (testing "the shell keeps the name it entered the project by"
        (is (str/includes? out (str "export BRETO_PROJECT='" (path "link" "app") "'")))))
    (is (= 1 (count (envs))))
    (is (= (str (fs/canonicalize (path "real" "app")))
           (:project (first (env/environments {:env-dir (path "envs")})))))))

(defn- legacy-env!
  "An environment named the way a path spelled through a symlink once named
  it, recording that spelling as its project and linking `target`."
  [project target]
  (let [dir (fs/path (path "envs") "0123456789abcdef")]
    (fs/create-dirs (fs/path dir "bin"))
    (spit (str (fs/path dir "project")) project)
    (fs/create-sym-link (fs/path dir "bin" "alpha") target)
    (str dir)))

(deftest gc-removes-an-environment-once-the-canonical-one-replaces-it
  (let [io (world)
        cfg (assoc config :env-dir (path "envs") :keep 1)]
    (s/breto! cfg ["install" "alpha@0.9.0"] {:io io})
    (s/breto! cfg ["install" "alpha"] {:io io})
    (project! "real/app" ["alpha"])
    (fs/create-sym-link (path "link") (path "real"))
    (let [legacy (legacy-env! (path "link" "app") (str (fs/path (store/version-dir {:store (path "store")} "alpha" "0.9.0") "alpha")))]
      (testing "an environment with no canonical replacement keeps its versions"
        (let [{:keys [out]} (s/breto! cfg ["gc"] {:io io})]
          (is (not (str/includes? out "removed the links")) out)
          (is (not (str/includes? out "alpha 0.9.0")) out))
        (is (fs/exists? legacy)))
      (testing "update links the project in its canonical environment"
        (s/breto! cfg ["update"] {:io io})
        (is (= 2 (count (envs)))))
      (let [{:keys [out]} (s/breto! cfg ["gc"] {:io io})]
        (is (str/includes? out (str "[OK] removed the links of " (path "link" "app") ", which the environment of "
                                    (fs/canonicalize (path "real" "app")) " replaces"))
            out)
        (is (str/includes? out "[OK] removed alpha 0.9.0") out))
      (is (not (fs/exists? legacy)))
      (is (= 1 (count (envs)))))))

(defn- installed-alpha-and-beta!
  "alpha 0.9.0 and 1.0.0 and beta 1.0.0 installed, alpha 1.0.0 active."
  [io cfg]
  (s/breto! cfg ["install" "alpha@0.9.0" "beta"] {:io io})
  (s/breto! cfg ["install" "alpha"] {:io io}))

(deftest gc-keeps-what-the-project-files-in-configured-directories-declare
  (let [io (world)
        cfg (assoc config :env-dir (path "envs") :keep 1 :prune true
                   :projects {:dirs [(str (path "checkouts") "/*")]})]
    (installed-alpha-and-beta! io cfg)
    (project! "checkouts/app" ["alpha@0.9.0" "beta"])
    (fs/create-dirs (path "checkouts" "plain"))
    (let [{:keys [out]} (s/breto! cfg ["gc"] {:io io})]
      (is (not (str/includes? out "beta removed")) out)
      (is (not (str/includes? out "alpha 0.9.0")) out))
    (is (empty? (envs)) "gc enters no project")
    (testing "a project file that drops the package releases it"
      (project! "checkouts/app" ["alpha"])
      (let [{:keys [out]} (s/breto! cfg ["gc"] {:io io})]
        (is (str/includes? out "[OK] beta removed") out)
        (is (str/includes? out "[OK] removed alpha 0.9.0") out)))))

(deftest gc-keeps-what-the-project-files-a-command-lists-declare
  (let [io (world)
        cfg (assoc config :env-dir (path "envs") :keep 1 :prune true
                   :projects {:command ["sh" "-c" (str "printf '%s\\n\\n' '" (path "app") "'")]})]
    (installed-alpha-and-beta! io cfg)
    (project! "app" ["beta"])
    (let [{:keys [out]} (s/breto! cfg ["gc"] {:io io})]
      (is (not (str/includes? out "beta removed")) out))))

(deftest gc-uninstalls-nothing-while-a-project-source-fails
  (let [io (world)
        cfg (assoc config :env-dir (path "envs") :keep 1 :prune true
                   :projects {:command ["sh" "-c" "echo broken >&2; exit 3"]})]
    (installed-alpha-and-beta! io cfg)
    (let [{:keys [out]} (s/breto! cfg ["gc"] {:io io})]
      (is (str/includes? out "[WARN] sh -c echo broken >&2; exit 3 exited with 3: broken") out)
      (is (str/includes? out "so gc uninstalls no package this run") out)
      (is (not (str/includes? out "beta removed")) out)
      (testing "versions beyond :keep still go"
        (is (str/includes? out "[OK] removed alpha 0.9.0") out)))))

(deftest gc-keeps-what-a-known-project-declares-but-does-not-link-yet
  (let [io (world)
        cfg (assoc config :env-dir (path "envs") :keep 1 :prune true)]
    (installed-alpha-and-beta! io cfg)
    (project! "app" ["alpha"])
    (env! io "app")
    (project! "app" ["alpha" "beta"])
    (let [{:keys [out]} (s/breto! cfg ["gc"] {:io io})]
      (is (not (str/includes? out "beta removed")) out))))

(deftest discovery-names-each-project-once
  (project! "real/app" ["alpha"])
  (fs/create-dirs (path "real" "empty"))
  (fs/create-sym-link (path "link") (path "real"))
  (is (= {:dirs [(str (fs/canonicalize (path "real" "app")))] :problems []}
         (projects/discover {:dirs [(str (path "real") "/*") (str (path "link") "/*") (path "link" "app")]
                            :command ["echo" "relative/dir"]})))
  (is (= {:dirs [] :problems []} (projects/discover {}))))

(defn- user-dirs
  "The entries of `path` after the first `n` that the user can write to."
  [path n]
  (filter fs/writable? (drop n (str/split path #":"))))

(deftest only-project-keeps-the-project-and-the-system-on-path
  (let [io (world)]
    (s/breto! (assoc config :env-dir (path "envs")) ["update"] {:io io})
    (project! "app" ["alpha@0.9.0"])
    (let [{:keys [code out err]} (env! io "app" "--only" "project")
          entries (str/split (exported-path out) #":")]
      (is (= 0 code) err)
      (is (str/starts-with? (first entries) (path "envs")))
      (is (= [] (user-dirs (exported-path out) 1)))
      (is (not-any? #{(path "bin")} entries)))))

(deftest only-declared-adds-the-configured-packages
  (let [io (world)]
    (s/breto! (assoc config :env-dir (path "envs")) ["update"] {:io io})
    (project! "app" ["beta"])
    (let [{:keys [code out err]} (env! io "app" "--only" "declared")
          [bin declared] (str/split (exported-path out) #":")]
      (is (= 0 code) err)
      (is (fs/exists? (fs/path bin "beta")))
      (is (= "#!/bin/sh\necho alpha 1.0.0\n" (slurp (str (fs/path declared "alpha")))))
      (is (= [] (user-dirs (exported-path out) 2))))))

(deftest only-outside-a-project-keeps-the-system-on-path
  (fs/create-dirs (path "elsewhere"))
  (let [{:keys [code out err]} (env! (world) "elsewhere" "--only" "project")]
    (is (= 0 code) err)
    (is (= [] (user-dirs (exported-path out) 0)))))

(deftest only-takes-project-or-declared
  (fs/create-dirs (path "elsewhere"))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"project or declared"
                        (env! (world) "elsewhere" "--only" "everything")))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"GITHUB_PATH"
                        (env! (world) "elsewhere" "--only" "project" "--shell" "github"))))

(deftest concurrent-runs-prepare-their-commands-without-colliding
  (let [config {:store (path "store") :env-dir (path "envs")}
        project (path "project")
        scripts {"a" "#!/bin/sh\n" "b" "#!/bin/sh\n"}
        runs (doall (repeatedly 8 #(future (dotimes [_ 50] (env/write-commands! config project scripts)))))]
    (run! deref runs)
    (is (= #{"a" "b"}
           (set (map (comp str fs/file-name) (fs/list-dir (fs/parent (get (env/write-commands! config project scripts) "a")))))))))

(deftest concurrent-runs-set-up-a-fresh-environment-without-failing
  (let [io (world)
        cfg (assoc config :env-dir (path "envs"))]
    (s/breto! cfg ["install" "alpha"] {:io io})
    (project! "app" ["alpha"])
    (is (= 0 (:code (env! io "app"))))
    (fs/delete-tree (path "envs"))
    (let [start (java.util.concurrent.CountDownLatch. 1)
          runs (doall (for [_ (range 8)]
                        (future
                          (.await start)
                          (binding [*out* (java.io.StringWriter.) *err* (java.io.StringWriter.)]
                            (vec (for [_ (range 10)]
                                   (try (main/run ["--config" (path "config.edn") "env" "--dir" (path "app")] {:io io})
                                        (catch Exception e (str (class e) ": " (ex-message e))))))))))]
      (.countDown start)
      (let [results (mapcat deref runs)]
        (is (= [0] (distinct results)) (str "every run links the project: " (vec (remove #{0} results))))))
    (testing "the stamp and its markers describe the project files"
      (let [stamp (inputs/stamp-path {:env-dir (path "envs")} (path "app"))]
        (is (fs/regular-file? stamp))
        (is (= 1 (count (fs/list-dir (str stamp ".d")))))))))

(deftest a-run-linking-a-project-waits-for-another-process-linking-it
  (let [io (world)
        cfg (assoc config :env-dir (path "envs"))]
    (s/breto! cfg ["install" "alpha"] {:io io})
    (project! "app" ["alpha"])
    (is (= 0 (:code (env! io "app"))))
    (let [ready (path "ready")
          held-ms 1500
          holder (process/process {:err :inherit}
                                  "bb" "-cp" (s/absolute-classpath) "-e"
                                  (str "(require '[breto.env :as env])"
                                       "(env/with-lock " (pr-str {:env-dir (path "envs")}) " " (pr-str (path "app"))
                                       "  #(do (spit " (pr-str ready) " \"\") (Thread/sleep " held-ms ")))"))
          _ (loop [n 0] (when (and (< n 200) (not (fs/exists? ready))) (Thread/sleep 50) (recur (inc n))))
          started (System/currentTimeMillis)
          {:keys [code]} (env! io "app")]
      (is (fs/exists? ready) "the other process holds the lock")
      (is (= 0 code))
      (is (> (- (System/currentTimeMillis) started) 300) "the run waited for the other process")
      @holder)))

(deftest commands-are-executable-scripts-that-replace-a-link-in-their-place
  (let [config {:store (path "store") :env-dir (path "envs")}
        project (path "project")
        a (get (env/write-commands! config project {"a" "#!/bin/sh\n"}) "a")]
    (spit (path "elsewhere") "untouched")
    (fs/delete a)
    (fs/create-sym-link a (path "elsewhere"))
    (env/write-commands! config project {"a" "#!/bin/sh\necho a\n"})
    (is (not (fs/sym-link? a)))
    (is (= "#!/bin/sh\necho a\n" (slurp a)))
    (is (= "rwxr-xr-x" (fs/posix->str (fs/posix-file-permissions a))))
    (is (= "untouched" (slurp (path "elsewhere"))))))

(defn- env-under-umask-077!
  "Runs breto env under umask 077 on a fresh project with the package alpha
  and the command hello, in a babashka of its own, since the JVM cannot
  change its umask. briko finds no /proc/self/fd there, as on macOS, and
  `stubs` is further code to run first. Returns :exit, :out and :err."
  [stubs]
  (let [io (world)
        cfg (assoc config :env-dir (path "envs"))]
    (s/breto! cfg ["install" "alpha"] {:io io})
    (fs/create-dirs (path "app"))
    (spit (path "app" ".breto.edn") (pr-str {:packages ["alpha"] :commands {"hello" {:run ["echo" "hello"]}}}))
    (s/breto! cfg ["allow" "--dir" (path "app")] {:io io})
    (process/shell {:out :string :err :string :continue true :extra-env {"XDG_STATE_HOME" (path "state")}}
                   "sh" "-c" "umask \"$1\"; shift; exec \"$@\"" "sh" "077"
                   "bb" "-cp" (s/absolute-classpath) "-e"
                   (str "(require 'briko.fs 'breto.main)"
                        "(alter-var-root #'briko.fs/descriptor-dir (constantly " (pr-str (path "no-proc")) "))"
                        stubs
                        "(apply breto.main/-main "
                        (pr-str ["--config" (path "config.edn") "env" "--dir" (path "app")]) ")"))))

(deftest env-gives-its-scripts-their-mode-under-umask-077
  (let [{:keys [exit out err]} (env-under-umask-077! "")
        dir (:dir (first (env/environments {:env-dir (path "envs")})))
        mode #(fs/posix->str (fs/posix-file-permissions (apply fs/path dir %&)))]
    (is (= 0 exit) err)
    (is (str/includes? out "export PATH="))
    (when (is (some? dir))
      (is (= "rwx------" (mode "commands")) "the umask was in force")
      (is (= "rwxr-xr-x" (mode "commands" "hello")))
      (is (= "rwxr-xr-x" (mode "tools" "alpha"))))))

(deftest env-names-the-umask-when-a-script-cannot-get-its-mode
  (let [{:keys [exit out err]} (env-under-umask-077!
                                "(alter-var-root #'briko.fs/staging-dir (constantly (constantly nil)))")]
    (is (= 1 exit))
    (is (= "" out))
    (is (re-find #"could not make \S+/(commands/hello|tools/alpha) executable" err) err)
    (is (str/includes? err "umask 022") err)
    (is (not (str/includes? err "no explanation for")) err)))

(deftest targets-are-relinked-and-files-other-processes-prepare-stay
  (let [config {:store (path "store") :env-dir (path "envs")}
        project (path "project")
        dir (env/targets-dir config project)
        staged (str ".c." (random-uuid) ".breto")
        briko-staged (str ".d.briko-" (apply str (repeat 32 "0")) ".tmp")]
    (env/link-targets! config project {"a" (path "one") "b" (path "one")})
    (spit (str (fs/path dir staged)) "")
    (spit (str (fs/path dir briko-staged)) "")
    (env/link-targets! config project {"a" (path "two")})
    (is (= (path "two") (str (fs/read-link (fs/path dir "a")))))
    (is (= #{"a" staged briko-staged} (set (map (comp str fs/file-name) (fs/list-dir dir)))))))

(deftest a-variable-that-is-no-shell-name-is-refused
  (doseq [shell [:sh :fish]
          bad ["A B" "X;rm" "1X" ""]]
    (let [exports #(env/exports shell "/p" "/d" "/b" [] {bad "v"})]
      (is (= :briko.shell/invalid-name
             (try (exports) :no-refusal (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))
          (pr-str shell bad)))))

(deftest fish-output-keeps-backslashes-and-quotes
  (let [code (env/exports :fish "/p\\" "/d" "/b" [] {"X" "a\\"})]
    (is (str/includes? code "set --global --export X 'a\\\\';"))
    (is (str/includes? code "set --global --export PATH '/p\\\\';")))
  (is (str/includes? (env/leaving :fish "/p\\") "set --global --export PATH '/p\\\\';")))

(deftest leaving-restores-several-variables-without-word-splitting-a-parameter
  (testing "the names reach the loop through a command substitution, which zsh splits as sh does"
    (is (str/includes? (env/leaving :sh "/usr/bin") "for __breto_var in $(printf '%s' \"${BRETO_ENV_VARS-}\"); do")))
  (doseq [sh ["sh" "bash"]]
    (is (= "/a x|unset|/usr/bin"
           (:out (process/shell {:out :string} sh "-c"
                                (str "export A='/a x'\n"
                                     (env/exports :sh "/b:/usr/bin" "/p" "/b" [] {"A" "/pa" "B" "/pb"}) "\n"
                                     (env/leaving :sh "/usr/bin") "\n"
                                     "printf %s \"$A|${B-unset}|$PATH\""))))
        sh)))

(deftest gc-names-the-projects-it-could-not-read-without-prune
  (let [io (world)
        cfg (assoc config :env-dir (path "envs") :keep 1
                   :projects {:command ["sh" "-c" "echo broken >&2; exit 3"]})]
    (installed-alpha-and-beta! io cfg)
    (let [{:keys [out]} (s/breto! cfg ["gc"] {:io io})]
      (is (str/includes? out "[WARN] sh -c echo broken >&2; exit 3 exited with 3: broken") out)
      (is (str/includes? out "so gc may remove versions only those projects pin") out))))

(defn- holding-an-environment-lock
  "A babashka holding the lock of the environment of `project` with its
  targets directory made, as a run linking it does, until it is destroyed."
  [project]
  (let [ready (path "ready")
        cfg (pr-str {:env-dir (path "envs")})
        holder (process/process {:err :inherit}
                                "bb" "-cp" (s/absolute-classpath) "-e"
                                (str "(require '[breto.env :as env] '[babashka.fs :as fs])"
                                     "(env/with-lock " cfg " " (pr-str project)
                                     "  #(do (fs/create-dirs (env/targets-dir " cfg " " (pr-str project) "))"
                                     "       (spit " (pr-str ready) " \"\") (Thread/sleep 30000)))"))]
    (loop [n 0] (when (and (< n 400) (not (fs/exists? ready))) (Thread/sleep 25) (recur (inc n))))
    holder))

(deftest gc-keeps-an-environment-another-run-is-linking
  (let [io (world)
        cfg (assoc config :env-dir (path "envs"))
        dir (str (env/env-dir cfg (path "app")))]
    (project! "app" ["alpha"])
    (let [holder (holding-an-environment-lock (path "app"))]
      (try
        (let [{:keys [out]} (s/breto! cfg ["gc"] {:io io})]
          (is (fs/directory? dir) out)
          (is (fs/exists? (fs/path dir ".lock")) out)
          (is (str/includes? out "kept the links of") out)
          (is (not (str/includes? out "removed the links")) out))
        (finally (process/destroy-tree holder))))
    (testing "a thread of the same process holding the lock"
      (fs/delete-tree dir)
      (let [held (promise) release (promise)
            holder (future (env/with-lock cfg (path "app")
                             #(do (fs/create-dirs (env/targets-dir cfg (path "app"))) (deliver held true) @release)))]
        @held
        (try
          (let [{:keys [out]} (s/breto! cfg ["gc"] {:io io})]
            (is (fs/directory? dir) out)
            (is (str/includes? out "kept the links of") out))
          (finally (deliver release true) @holder))))))

(defn- with-gc-before-linking
  "Runs `f` with every link of a project preceded by a gc of `cfg`, and
  returns the outputs of those gc runs."
  [io cfg f]
  (let [v #'breto.commands/link-project!
        link @v
        outs (atom [])]
    (alter-var-root v (constantly (fn [& args]
                                    (swap! outs conj (:out (s/breto! cfg ["gc"] {:io io})))
                                    (apply link args))))
    (try (f) (finally (alter-var-root v (constantly link))))
    @outs))

(defn- target [cfg project command]
  (let [f (fs/path (env/targets-dir cfg project) command)]
    (when (fs/exists? f) (slurp (str f)))))

(deftest gc-keeps-what-a-new-project-installed-before-linking-it
  (let [io (world)
        cfg (assoc config :env-dir (path "envs") :prune true)]
    (s/breto! cfg ["install" "alpha"] {:io io})
    (project! "app" ["beta"])
    (let [result (atom nil)
          outs (with-gc-before-linking io cfg #(reset! result (env! io "app")))]
      (is (seq (store/versions {:store (path "store")} "beta")) (pr-str outs))
      (is (= 0 (:code @result)) (:err @result))
      (is (= "#!/bin/sh\necho beta 1.0.0\n" (target cfg (path "app") "beta"))))))

(deftest gc-keeps-an-installed-package-a-new-project-names-before-linking-it
  (let [io (world)
        cfg (assoc config :env-dir (path "envs") :prune true)]
    (s/breto! cfg ["install" "alpha" "beta"] {:io io})
    (project! "app" ["beta"])
    (let [result (atom nil)
          outs (with-gc-before-linking io cfg #(reset! result (env! io "app")))]
      (is (seq (store/versions {:store (path "store")} "beta")) (pr-str outs))
      (is (= 0 (:code @result)) (:err @result))
      (is (= "#!/bin/sh\necho beta 1.0.0\n" (target cfg (path "app") "beta"))))))

(deftest gc-keeps-a-pinned-version-a-new-project-uses-before-linking-it
  (let [io (world)
        cfg (assoc config :env-dir (path "envs") :keep 1)]
    (installed-alpha-and-beta! io cfg)
    (project! "app" ["alpha@0.9.0"])
    (let [result (atom nil)
          outs (with-gc-before-linking io cfg #(reset! result (env! io "app")))]
      (is (some #{"0.9.0"} (map :version (store/versions {:store (path "store")} "alpha"))) (pr-str outs))
      (is (= 0 (:code @result)) (:err @result))
      (is (= "#!/bin/sh\necho alpha 0.9.0\n" (target cfg (path "app") "alpha"))))))

(deftest gc-rereads-an-environment-under-its-lock
  (let [io (world)
        cfg (assoc config :env-dir (path "envs"))
        dir (str (env/env-dir cfg (path "app")))
        stale #(when (env/stale? %) "stale")]
    (project! "app" ["alpha"])
    (fs/create-dirs dir)
    (is (env/stale? (env/environment dir)) "the listing finds no record")
    (env/record! cfg (path "app"))
    (is (env/recorded? cfg (path "app")))
    (is (nil? (env/remove-if! dir stale false)))
    (is (fs/directory? dir) "an environment recorded since the listing stays")
    (testing "an environment without a record that nobody holds goes"
      (let [orphan (path "envs" "0123456789abcdef")]
        (fs/create-dirs orphan)
        (let [{:keys [out]} (s/breto! cfg ["gc"] {:io io})]
          (is (not (fs/exists? orphan)) out)
          (is (str/includes? out (str "removed the links of " orphan ", which records no project")) out))))))

(deftest an-environment-made-while-gc-deletes-the-old-one-stays
  (let [io (world)
        cfg (assoc config :env-dir (path "envs"))
        dir (str (env/env-dir cfg (path "app")))
        delete-tree fs/delete-tree
        linking (atom nil)]
    (fs/create-dirs (path "app"))
    (env/with-lock cfg (path "app") #(env/record! cfg (path "app")))
    (with-redefs [fs/delete-tree
                  (fn [root & more]
                    ;; the lock file goes first, then another process links
                    ;; the project before the rest is deleted
                    (when (and (nil? @linking) (fs/exists? (fs/path root "project")))
                      (fs/delete (fs/path root ".lock"))
                      (reset! linking
                              (:exit @(process/process
                                       {:err :inherit} "bb" "-cp" (s/absolute-classpath) "-e"
                                       (str "(require '[breto.env :as env])"
                                            "(let [cfg " (pr-str {:env-dir (path "envs")}) " app " (pr-str (path "app")) "]"
                                            "  (env/with-lock cfg app #(env/record! cfg app)))")))))
                    (apply delete-tree root more))]
      (let [{:keys [code out]} (s/breto! cfg ["gc"] {:io io})]
        (is (= 0 code) out)
        (is (str/includes? out "removed the links of") out)))
    (is (= 0 @linking) "the other process linked the project")
    (is (env/recorded? cfg (path "app")))
    (is (= [dir] (map str (fs/list-dir (path "envs")))) "nothing else is left")))

(deftest gc-goes-on-after-an-environment-it-cannot-remove
  (let [io (world)
        cfg (assoc config :env-dir (path "envs"))
        delete-tree fs/delete-tree
        failed (atom false)]
    (doseq [orphan ["a" "b"]] (fs/create-dirs (path "envs" orphan)))
    (with-redefs [fs/delete-tree (fn [root & more]
                                   (if (compare-and-set! failed false true)
                                     (throw (java.nio.file.DirectoryNotEmptyException. (str root)))
                                     (apply delete-tree root more)))]
      (let [{:keys [code out]} (s/breto! cfg ["gc"] {:io io})]
        (is (= 1 code) out)
        (is (str/includes? out (str "[FAIL] the links of " (path "envs" "a"))) out)
        (is (str/includes? out (str "[OK] removed the links of " (path "envs" "b"))) out)))
    (testing "breto report shows the failure"
      (let [{:keys [code out]} (s/breto! cfg ["report" "gc"] {:io io})]
        (is (str/includes? out (str "[FAIL] the links of " (path "envs" "a"))) (pr-str code out))
        (is (str/includes? out "breto gc: 1 failed") out)))
    (is (= 1 (count (fs/list-dir (path "envs")))))
    (is (empty? (env/environments cfg)) "what the failed removal left is no environment")
    (testing "the next gc removes what the failed removal left"
      (let [{:keys [code out]} (s/breto! cfg ["gc"] {:io io})]
        (is (= 0 code) out))
      (is (empty? (fs/list-dir (path "envs")))))))

(deftest a-dry-gc-writes-nothing-into-an-environment
  (let [io (world)
        cfg (assoc config :env-dir (path "envs"))
        orphan (path "envs" "0123456789abcdef")]
    (fs/create-dirs orphan)
    (let [{:keys [out]} (s/breto! cfg ["gc" "--dry-run"] {:io io})]
      (is (str/includes? out (str "would remove the links of " orphan ", which records no project")) out))
    (is (fs/directory? orphan))
    (is (empty? (fs/list-dir orphan)))))

(deftest no-install-names-a-package-that-went-missing-before-the-record
  (doseq [busy? [false true]]
    (let [io (world)
          cfg (assoc config :env-dir (path "envs"))
          app (str "app-" busy?)
          release (promise)
          held (promise)
          record! env/record!]
      (s/breto! cfg ["install" "beta"] {:io io})
      (project! app ["beta"])
      (let [holder (when busy?
                     (future (store/with-store-lock {:store (path "store")} (fn [_])
                               #(do (deliver held true) @release))))]
        (when busy? @held)
        (with-redefs [env/record! (fn [& args]
                                    (sealed/delete-tree! (path "store" "beta"))
                                    (apply record! args))]
          (let [run (future (try (env! io app "--no-install") (catch clojure.lang.ExceptionInfo e (ex-data e))))
                result (deref run 5000 ::waited)]
            (deliver release true)
            (deref run 10000 nil)
            (is (= :env-missing (:breto/problem result)) (pr-str busy? result))
            (is (= ["beta"] (:missing result)))))
        (some-> holder deref)
        (is (not (fs/exists? (path "store" "beta"))) "nothing is installed")))))

(deftest no-wait-never-installs-while-another-run-holds-the-store
  (let [io (world)
        cfg (assoc config :env-dir (path "envs"))
        app (str (fs/canonicalize (do (project! "app" ["beta"]) (path "app"))))
        held (promise)
        release (promise)
        project-targets @#'breto.commands/project-targets
        ;; the other run removes beta right after the check that follows the
        ;; record found it installed
        removed? (atom false)]
    (s/breto! cfg ["install" "beta"] {:io io})
    (let [holder (future (store/with-store-lock {:store (path "store")} (fn [_])
                           #(do (deliver held true) @release)))]
      @held
      (with-redefs-fn {#'breto.commands/project-targets
                       (fn [& args]
                         (let [found (doall (apply project-targets args))]
                           (when (and (env/recorded? cfg app) (compare-and-set! removed? false true))
                             (sealed/delete-tree! (path "store" "beta")))
                           found))}
        #(let [run (future (try (env! io "app" "--no-wait") (catch Exception e e)))]
           (is (not= ::waited (deref run 5000 ::waited)))
           (is @removed?)
           (is (not (fs/exists? (path "store" "beta"))) "nothing is installed without the store lock")
           (deliver release true)
           (deref run 10000 nil)))
      @holder)))
