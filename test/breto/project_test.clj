;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.project-test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [breto.command :as command]
            [breto.inputs :as inputs]
            [breto.proc :as proc]
            [breto.project :as project]
            [breto.run :as run]
            [breto.support :as s :refer [path]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(defn- world
  "The package alpha with release 1.0.0, linking the command alpha."
  []
  (s/define! "alpha" {:source {:github "acme/alpha"} :asset "alpha" :verify false})
  (s/fake-io {"https://github.com/acme/alpha/releases/download/v1.0.0/alpha"
              (s/file! "alpha-1.0.0" "#!/bin/sh\necho alpha 1.0.0\n")}
             {"https://github.com/acme/alpha/releases/latest" "{\"tag_name\":\"v1.0.0\"}"}
             (atom [])))

(defn- write! [dir file data]
  (fs/create-dirs (path dir))
  (spit (path dir file) (pr-str data)))

(defn- group! [name data]
  (fs/create-dirs (path "shared"))
  (spit (path "shared" (str name ".edn")) (pr-str data)))

(defn- breto!
  "Runs breto with the test registries, the shared group directory and the
  environments under envs, `exec` recording the invocations of breto run."
  ([io args] (breto! io args (atom [])))
  ([io args runs] (breto! io args runs 0))
  ([io args runs exit]
   (let [err (java.io.StringWriter.)
         result (binding [*err* err]
                  (s/breto! {:registries [(path "packages") (path "shared")] :env-dir (path "envs")}
                            args
                            {:io (assoc io :exec (fn [invocation] (swap! runs conj invocation) exit))}))]
     (assoc result :err (str err)))))

(deftest local-specs-take-the-place-of-shared-ones
  (is (= ["alpha@2.0" "@go" "beta" "gamma@1"]
         (project/merge-packages ["alpha@1.0" "@go" "beta"] ["gamma@1" "alpha@2.0"])))
  (is (= ["@go" "x"] (project/merge-packages ["@go"] ["@go" "x"]))))

(deftest the-local-file-is-read-over-the-shared-one-and-the-groups
  (group! "@tools" {:members ["alpha"] :env {"A" "group" "B" "group"}
                    :commands {"lint" {:run ["group-lint"]} "test" {:run ["group-test"]}}})
  (write! "app" ".breto.edn" {:packages ["@tools"] :env {"B" "shared" "C" "shared"}
                              :commands {"test" {:run ["shared-test"]}}})
  (write! "app" ".breto.local.edn" {:env {"C" "local"} :commands {"dev" {:run "make dev"}} :menu false})
  (let [p (project/load-project {"@tools" {:members ["alpha"] :env {"A" "group" "B" "group"}
                                           :commands {"lint" {:run ["group-lint"]} "test" {:run ["group-test"]}}}}
                                (path "app") (constantly true))]
    (is (= {"A" "group" "B" "shared" "C" "local"} (:env p)))
    (is (= {"lint" {:run ["group-lint"]} "test" {:run ["shared-test"]} "dev" {:run "make dev"}} (:commands p)))
    (is (= ["alpha"] (:specs p)))
    (is (false? (:menu p)))
    (is (= [(path "app" ".breto.edn") (path "app" ".breto.local.edn")] (take 2 (:files p))))
    (is (empty? (:warnings p)))))

(deftest a-local-file-alone-makes-a-project
  (write! "app" ".breto.local.edn" {:packages ["alpha"]})
  (fs/create-dirs (path "app" "src"))
  (is (= (path "app") (project/find-dir (path "app" "src"))))
  (is (= ["alpha"] (:specs (project/load-project {} (path "app") (constantly nil))))))

(deftest groups-giving-one-command-different-runs-conflict
  (let [groups {"@a" {:members ["alpha"] :commands {"lint" {:run ["a"]}}}
                "@b" {:members ["alpha"] :commands {"lint" {:run ["b"]}}}}]
    (write! "app" ".breto.edn" {:packages ["@a" "@b"]})
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"the groups @a and @b define the command lint differently"
                          (project/load-project groups (path "app") (constantly nil))))))

(deftest invalid-project-files-are-refused
  (doseq [data [{:packages "alpha"}
                {:unknown 1}
                {:env {"PATH" "/x"}}
                {:commands {"lint" {}}}
                {:commands {"lint" {:run 1}}}
                {:commands {"lint" {:run ["x"] :depends "y"}}}
                {:commands {"bad name" {:run ["x"]}}}
                {:commands {"lint" {:run ["x"] :platforms {"windows-x86_64" {:run ["x.exe"]}}}}}
                {:commands {"lint" {:run ["x"] :dir "/abs"}}}]]
    (write! "app" ".breto.edn" data)
    (is (thrown? clojure.lang.ExceptionInfo (project/read-file (path "app" ".breto.edn"))) (pr-str data))))

(deftest a-local-file-git-does-not-ignore-is-warned-about
  (when (fs/which "git")
    (write! "app" ".breto.edn" {:packages ["alpha"]})
    (write! "app" ".breto.local.edn" {:env {"A" "1"}})
    (process/shell {:dir (path "app") :out :string :err :string} "git" "init" "--quiet")
    (is (= 1 (count (:warnings (project/load-project {} (path "app") proc/ignored-by-git?)))))
    (is (str/includes? (first (:warnings (project/load-project {} (path "app") proc/ignored-by-git?))) "add .breto.local.edn to .gitignore"))
    (spit (path "app" ".gitignore") ".breto.local.edn\n")
    (is (empty? (:warnings (project/load-project {} (path "app") proc/ignored-by-git?))))
    (testing "outside a work tree nothing is said"
      (fs/delete-tree (path "app" ".git"))
      (is (empty? (:warnings (project/load-project {} (path "app") proc/ignored-by-git?)))))))

(deftest dependencies-run-first-and-once
  (let [p {:commands {"check" {:depends ["lint" "test"]}
                      "lint" {:run ["lint"] :depends ["fmt"]}
                      "test" {:run ["test"] :depends ["fmt"]}
                      "fmt" {:run ["fmt"] :platforms {"darwin-aarch64" {:run ["gfmt"]}}}
                      "loop" {:run ["x"] :depends ["loop"]}}}]
    (is (= ["fmt" "lint" "test" "check"] (map first (project/run-order p "check" "linux-x86_64"))))
    (is (= ["gfmt"] (:run (second (first (project/run-order p "check" "darwin-aarch64"))))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"depends on itself" (project/run-order p "loop" "linux-x86_64")))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no command nope" (project/run-order p "nope" "linux-x86_64")))))

(deftest commands-render-their-placeholders-and-take-arguments
  (let [vars (run/template-vars "/p" "/p/bin" "/h" "linux-x86_64")]
    (is (= ["lint" "/p/src" "--fix"] (run/invocation "l" {:run ["lint" "{project}/src"]} ["--fix"] vars)))
    (is (= ["sh" "-c" "echo ${HOME} {nope} 'linux'" "l" "a"]
           (run/invocation "l" {:run "echo ${HOME} {nope} {os}"} ["a"] vars)))))

(deftest exec-finds-the-program-on-the-path-it-is-given
  (let [bin (path "project-bin")]
    (fs/create-dirs bin)
    (spit (str (fs/path bin "only-here")) "#!/bin/sh\nexit 7\n")
    (fs/set-posix-file-permissions (fs/path bin "only-here") "rwxr-xr-x")
    (is (= 7 (run/exec! {:command ["only-here"]
                         :env {"PATH" (str bin ":" (System/getenv "PATH"))}
                         :dir (path ".")})))))

(deftest env-links-wrappers-sets-variables-and-greets-on-entering
  (let [io (world)]
    (write! "app" ".breto.edn" {:packages ["alpha"] :env {"ROOT" "{project}/out"}
                                :commands {"hello" {:run ["alpha"] :description "Say hello"}}
                                :on-enter "hello"})
    (let [{:keys [code out err]} (breto! io ["env" "--dir" (path "app")])
          bin (second (re-find #"export BRETO_ENV_BIN='([^']*)'" out))]
      (is (= 0 code) err)
      (is (str/includes? out (str "export ROOT='" (path "app") "/out'")))
      (is (str/includes? (slurp (str (fs/path bin "hello"))) (str "breto run --dir '" (path "app") "' 'hello'")))
      (is (fs/executable? (fs/path bin "hello")))
      (is (not (str/includes? err "commands of")))
      (is (not (str/includes? out "breto run --dir"))))
    (testing "--enter prints the menu and runs :on-enter"
      (let [{:keys [out err]} (breto! io ["env" "--enter" "--dir" (path "app")])]
        (is (str/includes? err "hello Say hello"))
        (is (str/ends-with? (str/trim out) (str "breto run --dir '" (path "app") "' 'hello'")))))
    (testing "a command named like a package command is refused"
      (write! "app" ".breto.edn" {:packages ["alpha"] :commands {"alpha" {:run ["x"]}}})
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"commands alpha have the names of commands its packages link"
                            (breto! io ["env" "--dir" (path "app")]))))))

(deftest run-runs-the-dependencies-first-with-the-project-tools
  (let [io (world)
        runs (atom [])]
    (write! "app" ".breto.edn" {:packages ["alpha"]
                                :commands {"fmt" {:run ["alpha" "fmt"]}
                                           "lint" {:run "alpha lint \"$@\"" :depends ["fmt"] :env {"LEVEL" "{os}"}}}})
    (let [{:keys [code err]} (breto! io ["run" "--dir" (path "app") "lint" "--fix" "--dir" "x"] runs)
          [fmt lint] @runs]
      (is (= 0 code) err)
      (is (= ["alpha" "fmt"] (:command fmt)))
      (is (= ["sh" "-c" "alpha lint \"$@\"" "lint" "--fix" "--dir" "x"] (:command lint)))
      (is (= (path "app") (str (:dir lint))))
      (is (= "linux" (get-in lint [:env "LEVEL"])))
      (is (str/starts-with? (get-in lint [:env "PATH"]) (path "envs"))))
    (testing "a failing dependency stops the run with its code"
      (let [failing (atom [])
            {:keys [code]} (breto! io ["run" "--dir" (path "app") "lint"] failing 3)]
        (is (= 3 code))
        (is (= 1 (count @failing)))))
    (testing "an unknown command names the project's commands"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no command nope"
                            (breto! io ["run" "--dir" (path "app") "nope"]))))))

(deftest limits-are-validated
  (doseq [limits [{:cpus 6} {:cpus 1.5 :memory "14G" :io-weight 50} {:memory 1073741824} {:memory "512M"}]]
    (is (empty? (command/problems "x" {:run ["x"] :limits limits})) (pr-str limits)))
  (doseq [limits [{} {:cpu 6} {:cpus 0} {:cpus "6"} {:memory "14 G"} {:memory "14GB"} {:memory 0}
                  {:io-weight 0} {:io-weight 10001} {:io-weight 1.5} "6"]]
    (is (seq (command/problems "x" {:run ["x"] :limits limits})) (pr-str limits)))
  (is (seq (command/problems "x" {:run ["x"] :platforms {"linux-x86_64" {:limits {:cpus -1}}}})))
  (doseq [data [{:limits {"x" {:cpus 0}}} {:limits {:x {:cpus 1}}} {:limits ["x"]} {:limits {"x" true}}]]
    (is (seq (project/problems data)) (pr-str data)))
  (is (empty? (project/problems {:limits {"x" false "y" {:memory "1G"}}}))))

(deftest the-project-files-adjust-the-limits-of-commands-resource-by-resource
  (group! "@tools" {:members ["alpha"] :commands {"stories" {:run ["s"] :limits {:cpus 6 :memory "8G"}}}})
  (write! "app" ".breto.edn" {:packages ["@tools"]
                              :commands {"test" {:run ["t"] :limits {:cpus 2 :io-weight 50}
                                                 :platforms {"darwin-aarch64" {:run ["gt"] :limits {:cpus 4}}}}
                                         "lint" {:run ["l"] :limits {:cpus 1}}}
                              :limits {"stories" {:memory "12G"}}})
  (write! "app" ".breto.local.edn" {:limits {"stories" {:cpus 3} "lint" false "gone" {:cpus 1}}})
  (let [p (project/load-project {"@tools" {:members ["alpha"]
                                           :commands {"stories" {:run ["s"] :limits {:cpus 6 :memory "8G"}}}}}
                                (path "app") (constantly true))]
    (is (= {:cpus 3 :memory "12G"} (:limits (project/command-for p "stories" "linux-x86_64"))))
    (is (= {:cpus 2 :io-weight 50} (:limits (project/command-for p "test" "linux-x86_64"))))
    (is (= {:run ["gt"] :limits {:cpus 4 :io-weight 50}} (project/command-for p "test" "darwin-aarch64")))
    (is (= {:run ["l"]} (project/command-for p "lint" "linux-x86_64")))
    (is (= ["the :limits of gone name no command of the project"] (:warnings p)))))

(deftest run-passes-the-limits-on-only-where-a-scope-can-hold-them
  (let [io (world)
        runtime (path "runtime")]
    (fs/create-dirs (fs/path runtime "systemd"))
    (spit (str (fs/path runtime "systemd" "private")) "")
    (write! "app" ".breto.edn" {:packages ["alpha"]
                                :commands {"fmt" {:run ["alpha" "fmt"]}
                                           "stories" {:run ["alpha" "stories"] :depends ["fmt"] :limits {:memory "8G"}}}})
    (let [with (fn [vars which]
                 (assoc io :getenv #(get vars %) :which #(when (contains? which %) (str "/usr/bin/" %))
                        :systemd-version (constantly 259)))
          capped (with {"XDG_RUNTIME_DIR" runtime} #{"systemd-run" "systemctl"})]
      (testing "with a user systemd manager"
        (let [runs (atom [])
              {:keys [code err]} (breto! capped ["run" "--dir" (path "app") "stories"] runs)
              [fmt stories] @runs]
          (is (= 0 code) err)
          (is (nil? (:limits fmt)))
          (is (= {:memory "8G"} (:limits stories)))
          (is (= "stories" (:name stories)))
          (is (not (str/includes? err "[WARN]")))))
      (testing "on CI"
        (let [runs (atom [])
              {:keys [err]} (breto! (with {"XDG_RUNTIME_DIR" runtime "CI" "true"} #{"systemd-run" "systemctl"})
                                    ["run" "--dir" (path "app") "stories"] runs)]
          (is (nil? (:limits (second @runs))))
          (is (not (str/includes? err "[WARN]")))))
      (testing "without systemd"
        (let [runs (atom [])
              {:keys [code err]} (breto! (with {"XDG_RUNTIME_DIR" runtime} #{})
                                         ["run" "--dir" (path "app") "stories"] runs)]
          (is (= 0 code))
          (is (nil? (:limits (second @runs))))
          (is (str/includes? err "[WARN] stories declare :limits, which need a user systemd manager and systemd-run 254"))))
      (testing "a command without limits needs no systemd"
        (let [{:keys [err]} (breto! (with {} #{}) ["run" "--dir" (path "app") "fmt"])]
          (is (not (str/includes? err "[WARN]"))))))))

(deftest packages-without-a-release-for-the-platform-are-left-out-with-a-warning
  (let [io (world)]
    (s/define! "beta" {:source {:github "acme/beta"} :verify false :platforms {"darwin-x86_64" {:asset "beta"}}})
    (group! "@tools" {:members ["alpha" "beta"]})
    (write! "app" ".breto.edn" {:packages ["@tools"]})
    (testing "a project gets the tools there are, and a warning about the others"
      (let [{:keys [code out err]} (breto! io ["env" "--dir" (path "app") "--platform" "linux-aarch64"])
            bin (second (re-find #"export BRETO_ENV_BIN='([^']*)'" out))]
        (is (= 0 code) err)
        (is (str/includes? err "[WARN] beta has no release for linux-aarch64, so it is skipped; it has releases for darwin-x86_64"))
        (is (fs/exists? (fs/path bin "alpha")))
        (is (not (fs/exists? (fs/path bin "beta"))))))
    (testing "a group named on the command line skips them too"
      (let [{:keys [code err]} (breto! io ["install" "@tools" "--platform" "linux-aarch64"])]
        (is (= 0 code) err)
        (is (str/includes? err "[WARN] beta has no release for linux-aarch64"))))
    (testing "a package named on its own fails"
      (let [{:keys [code out]} (breto! io ["install" "beta" "--platform" "linux-aarch64"])]
        (is (= 1 code))
        (is (str/includes? out "beta has no release for linux-aarch64"))))))

(deftest run-installs-the-version-a-changed-project-file-names
  (s/define! "alpha" {:source {:github "acme/alpha"} :asset "alpha" :verify false})
  (let [io (s/fake-io {"https://github.com/acme/alpha/releases/download/v1.0.0/alpha"
                       (s/file! "alpha-1.0.0" "#!/bin/sh\necho alpha 1.0.0\n")
                       "https://github.com/acme/alpha/releases/download/v2.0.0/alpha"
                       (s/file! "alpha-2.0.0" "#!/bin/sh\necho alpha 2.0.0\n")}
                      {} (atom []))
        runs (atom [])]
    (write! "app" ".breto.edn" {:packages ["alpha@1.0.0"] :commands {"v" {:run ["alpha"]}}})
    (is (= 0 (:code (breto! io ["run" "--dir" (path "app") "v"] runs))))
    (write! "app" ".breto.edn" {:packages ["alpha@2.0.0"] :commands {"v" {:run ["alpha"]}}})
    (let [{:keys [code err]} (breto! io ["run" "--dir" (path "app") "v"] runs)
          path-dir (first (str/split (get-in (last @runs) [:env "PATH"]) #":"))]
      (is (= 0 code) err)
      (is (str/includes? (str (fs/read-link (fs/path path-dir ".." "targets" "alpha"))) "2.0.0")))))

(defn- two-versions
  "The package alpha with releases 1.0.0 and 2.0.0."
  []
  (s/define! "alpha" {:source {:github "acme/alpha"} :asset "alpha" :verify false})
  (s/fake-io (into {} (for [version ["1.0.0" "2.0.0"]]
                        [(str "https://github.com/acme/alpha/releases/download/v" version "/alpha")
                         (s/file! (str "alpha-" version) (str "#!/bin/sh\necho alpha " version "\n"))]))
             {"https://github.com/acme/alpha/releases/latest" "{\"tag_name\":\"v2.0.0\"}"}
             (atom [])))

(defn- bin-dir-of []
  (str (first (fs/glob (path "envs") "*/bin"))))

(defn- linked-version []
  (second (re-find #"echo alpha (\S+)" (slurp (str (fs/path (bin-dir-of) ".." "targets" "alpha"))))))

(defn- exec!
  "breto exec alpha in the project, recording the invocation."
  [io runs & args]
  (breto! io (into ["exec" "--dir" (path "app") "alpha"] args) runs))

(deftest exec-only-renews-the-stamp-when-the-content-did-not-change
  (let [io (two-versions)
        runs (atom [])]
    (write! "app" ".breto.edn" {:packages ["alpha@1.0.0"]})
    (is (= 0 (:code (breto! io ["env" "--dir" (path "app")]))))
    (write! "app" ".breto.edn" {:packages ["alpha@1.0.0"]})
    (let [{:keys [code err]} (exec! io runs "--version")
          {:keys [command env dir]} (last @runs)]
      (is (= 0 code) err)
      (is (not (str/includes? err "installed")))
      (is (= [(str (fs/path (bin-dir-of) "alpha")) "--version"] command))
      (is (= "1" (get env "BRETO_LINKED")))
      (is (= (str (fs/cwd)) (str dir))))))

(deftest exec-renews-the-stamp-without-hiding-an-edit-made-meanwhile
  (let [io (two-versions)
        file (path "app" ".breto.edn")
        write-at! (fn [data seconds]
                    (write! "app" ".breto.edn" data)
                    (fs/set-last-modified-time file (java.nio.file.attribute.FileTime/from
                                                     (.plusSeconds (java.time.Instant/now) seconds))))
        stale? (fn []
                 (let [recorded (inputs/of-project {:dir (path "app") :files (project/files (path "app"))})
                       stamp (fs/path (fs/parent (bin-dir-of)) "stamp")]
                   (zero? (:exit @(process/process {:out :string :err :string}
                                                   "sh" "-c" (inputs/stale-test recorded stamp))))))]
    (write-at! {:packages ["alpha@1.0.0"]} -100)
    (is (= 0 (:code (breto! io ["env" "--dir" (path "app")]))))
    (is (not (stale?)))
    (write-at! {:packages ["alpha@1.0.0"]} -50)
    (is (stale?))
    (let [set-time fs/set-last-modified-time
          edited? (atom false)
          {:keys [code err]}
          (with-redefs [fs/set-last-modified-time
                        (fn [f & args]
                          (when (and (= "stamp" (str (fs/file-name f)))
                                     (compare-and-set! edited? false true))
                            (write! "app" ".breto.edn" {:packages ["alpha@2.0.0"]})
                            (set-time file (java.nio.file.attribute.FileTime/from
                                            (.plusSeconds (java.time.Instant/now) 100))))
                          (apply set-time f args))]
            (exec! io (atom [])))]
      (is (= 0 code) err)
      (is @edited?)
      (is (= "1.0.0" (linked-version)))
      (is (stale?)))))

(deftest exec-follows-every-change-to-the-project-files
  (let [io (two-versions)
        runs (atom [])
        step (fn [expected]
               (let [{:keys [code err]} (exec! io runs)]
                 (is (= 0 code) err)
                 (is (= expected (linked-version)))))]
    (write! "app" ".breto.edn" {:packages ["alpha@1.0.0"]})
    (is (= 0 (:code (breto! io ["env" "--dir" (path "app")]))))
    (is (= "1.0.0" (linked-version)))
    (testing "the shared file names another version"
      (write! "app" ".breto.edn" {:packages ["alpha@2.0.0"]})
      (step "2.0.0"))
    (testing "and back"
      (write! "app" ".breto.edn" {:packages ["alpha@1.0.0"]})
      (step "1.0.0"))
    (testing "a local file appears over it"
      (write! "app" ".breto.local.edn" {:packages ["alpha@2.0.0"]})
      (step "2.0.0"))
    (testing "the local file changes"
      (write! "app" ".breto.local.edn" {:packages ["alpha@1.0.0"]})
      (step "1.0.0")
      (write! "app" ".breto.local.edn" {:packages ["alpha@2.0.0"]})
      (step "2.0.0"))
    (testing "the local file goes"
      (fs/delete (path "app" ".breto.local.edn"))
      (step "1.0.0"))
    (testing "only a local file is left"
      (write! "app" ".breto.local.edn" {:packages ["alpha@2.0.0"]})
      (fs/delete (path "app" ".breto.edn"))
      (step "2.0.0"))))

(deftest exec-follows-a-group-the-project-names
  (let [io (two-versions)
        runs (atom [])]
    (group! "@tools" {:members ["alpha@1.0.0"]})
    (write! "app" ".breto.edn" {:packages ["@tools"]})
    (is (= 0 (:code (breto! io ["env" "--dir" (path "app")]))))
    (is (= "1.0.0" (linked-version)))
    (group! "@tools" {:members ["alpha@2.0.0"]})
    (is (= 0 (:code (exec! io runs))))
    (is (= "2.0.0" (linked-version)))))

(deftest exec-passes-the-arguments-of-the-tool-on-as-given
  (let [io (two-versions)
        runs (atom [])]
    (write! "app" ".breto.edn" {:packages ["alpha@1.0.0"]})
    (is (= 0 (:code (exec! io runs "--dir" "elsewhere" "--config" "x" "two words"))))
    (is (= ["--dir" "elsewhere" "--config" "x" "two words"] (rest (:command (last @runs)))))))

(deftest exec-returns-the-code-of-the-tool
  (let [io (two-versions)]
    (write! "app" ".breto.edn" {:packages ["alpha@1.0.0"]})
    (is (= 3 (:code (breto! io ["exec" "--dir" (path "app") "alpha"] (atom []) 3))))))

(deftest exec-refuses-a-command-the-project-no-longer-links
  (let [io (two-versions)]
    (write! "app" ".breto.edn" {:packages ["alpha@1.0.0"]})
    (is (= 0 (:code (breto! io ["env" "--dir" (path "app")]))))
    (write! "app" ".breto.edn" {:packages []})
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no longer links the command alpha"
                          (exec! io (atom []))))))

(deftest exec-needs-a-project
  (fs/create-dirs (path "nowhere"))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no \.breto\.edn"
                        (breto! (two-versions) ["exec" "--dir" (str (fs/temp-dir)) "alpha"]))))

(deftest exec-with-no-install-names-what-is-missing
  (let [io (two-versions)]
    (write! "app" ".breto.edn" {:packages ["alpha@2.0.0"]})
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"needs alpha@2.0.0"
                          (breto! io ["exec" "--no-install" "--dir" (path "app") "alpha"])))))

(deftest the-bin-directory-runs-tools-through-scripts-and-keeps-them-fresh
  (let [io (two-versions)]
    (write! "app" ".breto.edn" {:packages ["alpha@1.0.0"]})
    (is (= 0 (:code (breto! io ["env" "--dir" (path "app")]))))
    (let [script (slurp (str (fs/path (bin-dir-of) "alpha")))]
      (testing "the script checks both project files"
        (is (str/includes? script (path "app" ".breto.edn")))
        (is (str/includes? script (path "app" ".breto.local.edn"))))
      (testing "and starts no breto while nothing changed"
        (let [{:keys [out exit]} @(process/process {:out :string :err :string
                                                    :extra-env {"PATH" "/usr/bin:/bin"}}
                                                   (str (fs/path (bin-dir-of) "alpha")))]
          (is (= 0 exit))
          (is (= "alpha 1.0.0\n" out)))))))

(deftest a-project-pinning-breto-links-it-without-a-script
  (s/define! "breto" {:source {:github "acme/breto"} :asset "breto" :verify false})
  (let [io (s/fake-io {"https://github.com/acme/breto/releases/download/v1.0.0/breto"
                       (s/file! "breto-1.0.0" "#!/bin/sh\necho breto\n")}
                      {} (atom []))]
    (write! "app" ".breto.edn" {:packages ["breto@1.0.0"]})
    (is (= 0 (:code (breto! io ["env" "--dir" (path "app")]))))
    (is (= "#!/bin/sh\necho breto\n" (slurp (str (fs/path (bin-dir-of) "breto")))))))

(deftest gc-keeps-the-versions-only-a-project-script-runs
  (let [io (two-versions)
        cfg {:registries [(path "packages") (path "shared")] :env-dir (path "envs")
             :packages ["alpha"] :prune true :keep 1}]
    (fs/create-dirs (path "shared"))
    (write! "app" ".breto.edn" {:packages ["alpha@1.0.0"]})
    (binding [*err* (java.io.StringWriter.)]
      (is (= 0 (:code (s/breto! cfg ["env" "--dir" (path "app")] {:io io}))))
      (is (= 0 (:code (s/breto! cfg ["update"] {:io io}))))
      (is (= 0 (:code (s/breto! cfg ["gc"] {:io io})))))
    (is (fs/exists? (str (fs/path (bin-dir-of) ".." "targets" "alpha"))))
    (is (= "1.0.0" (linked-version)))))

(deftest env-links-data-of-a-package-as-itself-and-wraps-its-programs
  (s/define! "alpha" {:source {:github "acme/alpha"} :asset "alpha" :verify false})
  (s/define! "tools" {:source {:github "acme/tools"} :asset "tools.jar" :verify false
                      :bins {"tools.jar" "tools.jar"}})
  (let [jar "PK\u0003\u0004 classes"
        io (s/fake-io {"https://github.com/acme/alpha/releases/download/v1.0.0/alpha"
                       (s/file! "alpha-1.0.0" "#!/bin/sh\necho alpha 1.0.0\n")
                       "https://github.com/acme/tools/releases/download/v1.0.0/tools.jar"
                       (s/file! "tools-1.0.0" jar)}
                      {"https://github.com/acme/alpha/releases/latest" "{\"tag_name\":\"v1.0.0\"}"
                       "https://github.com/acme/tools/releases/latest" "{\"tag_name\":\"v1.0.0\"}"}
                      (atom []))]
    (write! "app" ".breto.edn" {:packages ["alpha" "tools"]})
    (is (= 0 (:code (breto! io ["env" "--dir" (path "app")]))))
    (is (= jar (slurp (str (fs/path (bin-dir-of) "tools.jar")))))
    (is (str/includes? (slurp (str (fs/path (bin-dir-of) "alpha"))) "breto exec"))))

(defn- jar-world
  "The package tools, linking a jar and defining the command check on it."
  []
  (s/define! "tools" {:source {:github "acme/tools"} :asset "tools.jar" :verify false
                      :bins {"tools.jar" "tools.jar"}
                      :commands {"check" {:run "echo {bin}/tools.jar \"$@\"" :description "Checks"}}})
  (s/fake-io {"https://github.com/acme/tools/releases/download/v1.0.0/tools.jar"
              (s/file! "tools-1.0.0" "PK")}
             {"https://github.com/acme/tools/releases/latest" "{\"tag_name\":\"v1.0.0\"}"}
             (atom [])))

(deftest a-package-defines-commands-of-the-projects-using-it
  (let [io (jar-world)
        runs (atom [])]
    (write! "app" ".breto.edn" {:packages ["tools"]})
    (is (= 0 (:code (breto! io ["env" "--dir" (path "app")]))))
    (is (str/includes? (slurp (str (fs/path (bin-dir-of) "check"))) "breto run"))
    (let [{:keys [code err]} (breto! io ["run" "--dir" (path "app") "check" "x"] runs)]
      (is (= 0 code) err)
      (is (str/includes? (str/join " " (:command (last @runs))) (str "'" (bin-dir-of) "'/tools.jar"))))))

(deftest a-project-command-wins-over-the-command-of-a-package
  (let [io (jar-world)
        runs (atom [])]
    (write! "app" ".breto.edn" {:packages ["tools"] :commands {"check" {:run ["own-check"]}}})
    (let [{:keys [code err]} (breto! io ["run" "--dir" (path "app") "check"] runs)]
      (is (= 0 code) err)
      (is (= ["own-check"] (:command (last @runs)))))))

(deftest a-project-without-the-package-has-none-of-its-commands
  (let [io (jar-world)]
    (write! "app" ".breto.edn" {:commands {"other" {:run ["other"]}}})
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no command check"
                          (breto! io ["run" "--dir" (path "app") "check"])))))
