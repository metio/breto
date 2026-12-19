;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.trust-test
  (:require [babashka.fs :as fs]
            [breto.command :as command]
            [breto.gate :as gate]
            [breto.main :as main]
            [breto.project :as project]
            [breto.support :as s :refer [path]]
            [breto.trust :as trust]
            [briko.trust.fake :as trust-fake]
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

(defn- breto!
  "Runs breto on the test registries without allowing the project first,
  returning the exit code `main/exit-code` gives as :exit and stderr as
  :err."
  [io & args]
  (let [err (java.io.StringWriter.)
        result (binding [*err* err]
                 (s/breto! {:registries [(path "packages") (path "shared")] :env-dir (path "envs")}
                           args
                           {:io (assoc io :exec (constantly 0)) ::s/no-allow true}))]
    (assoc result :err (str err) :exit (main/exit-code (first args) (:code result)))))

(deftest env-leaves-a-project-nobody-allowed-alone
  (let [io (world)]
    (write! "app" ".breto.edn" {:packages ["alpha"] :env {"ROOT" "x"} :commands {"hi" {:run ["alpha"]}}
                                :on-enter "hi"})
    (let [{:keys [exit out err]} (breto! io "env" "--enter" "--dir" (path "app"))
          lines (str/split-lines (str/trim err))]
      (is (= 4 exit))
      (is (= "" out) "no shell code, so nothing is exported and nothing runs")
      (is (= 1 (count lines)) err)
      (is (str/includes? (first lines) "is not allowed"))
      (is (str/includes? (first lines) (str "breto allow --dir '" (path "app") "'")))
      (is (not (fs/exists? (path "envs"))) "nothing was linked or installed")
      (is (not (fs/exists? (path "store" "alpha"))) "nothing was installed"))))

(deftest allow-lets-env-act-until-a-file-changes
  (let [io (world)]
    (write! "app" ".breto.edn" {:packages ["alpha"] :env {"ROOT" "x"}})
    (let [{:keys [code out]} (breto! io "allow" "--dir" (path "app"))]
      (is (= 0 code))
      (is (str/includes? out (path "app" ".breto.edn"))))
    (let [{:keys [exit out]} (breto! io "env" "--dir" (path "app"))]
      (is (= 0 exit))
      (is (str/includes? out "export ROOT='x'")))
    (testing "editing the project file"
      (write! "app" ".breto.edn" {:packages ["alpha"] :env {"ROOT" "y"}})
      (let [{:keys [exit out err]} (breto! io "env" "--dir" (path "app"))]
        (is (= 4 exit))
        (is (= "" out))
        (is (str/includes? err "changed since you last allowed"))))
    (testing "adding a local file"
      (breto! io "allow" "--dir" (path "app"))
      (is (= 0 (:exit (breto! io "env" "--dir" (path "app")))))
      (write! "app" ".breto.local.edn" {:env {"ROOT" "z"}})
      (is (= 4 (:exit (breto! io "env" "--dir" (path "app"))))))
    (testing "allowing again from a subdirectory"
      (fs/create-dirs (path "app" "sub"))
      (is (= 0 (:code (breto! io "allow" "--dir" (path "app" "sub")))))
      (is (str/includes? (:out (breto! io "env" "--dir" (path "app"))) "export ROOT='z'")))))

(deftest a-group-file-is-part-of-the-allowance
  (let [io (world)]
    (fs/create-dirs (path "shared"))
    (spit (path "shared" "@tools.edn") (pr-str {:members ["alpha"] :env {"FROM" "group"}}))
    (write! "app" ".breto.edn" {:packages ["@tools"]})
    (breto! io "allow" "--dir" (path "app"))
    (is (= 0 (:exit (breto! io "env" "--dir" (path "app")))))
    (spit (path "shared" "@tools.edn") (pr-str {:members ["alpha"] :env {"FROM" "elsewhere"}}))
    (let [{:keys [exit err]} (breto! io "env" "--dir" (path "app"))]
      (is (= 4 exit))
      (is (str/includes? err "changed since you last allowed")))))

(deftest deny-keeps-env-quiet-until-a-file-changes
  (let [io (world)]
    (write! "app" ".breto.edn" {:packages ["alpha"]})
    (is (= 0 (:code (breto! io "deny" "--dir" (path "app")))))
    (let [{:keys [exit out err]} (breto! io "env" "--dir" (path "app"))]
      (is (= 4 exit))
      (is (= "" out))
      (is (= "" err) "a denied project is not asked about again"))
    (write! "app" ".breto.edn" {:packages ["alpha"] :env {"A" "b"}})
    (is (str/includes? (:err (breto! io "env" "--dir" (path "app"))) "changed since")
        "a change asks again")))

(deftest env-for-a-workflow-needs-no-allowance
  (let [io (world)]
    (write! "app" ".breto.edn" {:packages ["alpha"] :env {"ROOT" "x"}})
    (let [{:keys [exit out]} (breto! io "env" "--shell" "github" "--dir" (path "app"))]
      (is (= 0 exit))
      (is (str/includes? out "ROOT=x")))))

(deftest exec-refuses-changed-files-nobody-allowed
  (let [io (world)]
    (write! "app" ".breto.edn" {:packages ["alpha"]})
    (breto! io "allow" "--dir" (path "app"))
    (is (= 0 (:exit (breto! io "env" "--dir" (path "app")))))
    (is (= 0 (:code (breto! io "exec" "--dir" (path "app") "alpha"))) "fresh content needs no new decision")
    (write! "app" ".breto.edn" {:packages ["alpha"] :env {"X" "1"}})
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"changed and are not allowed"
                          (breto! io "exec" "--dir" (path "app") "alpha")))))

(deftest allow-outside-a-project-is-refused
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no .breto.edn"
                        (breto! {} "allow" "--dir" (path)))))

(deftest the-decision-covers-both-project-files-and-the-groups
  (write! "app" ".breto.local.edn" {:packages []})
  (is (= [(path "app" ".breto.local.edn") (path "app" ".breto.edn")]
         (trust/files {} (path "app")))
      "the file that exists is the subject")
  (let [store (trust-fake/store)]
    (is (= :unknown (trust/status store {} (path "app"))))
    (trust/allow! store {} (path "app"))
    (is (= :allowed (trust/status store {} (path "app"))))
    (write! "app" ".breto.local.edn" {:packages ["x"]})
    (is (= :changed (trust/status store {} (path "app"))))
    (write! "app" ".breto.edn" {:packages []})
    (is (not= :allowed (trust/status store {} (path "app"))) "a shared file appearing asks again")))

(deftest the-refusal-line-is-printable-and-quoted
  (is (= (str "[breto] /p/a b is not allowed; review its .breto.edn, then run: breto allow --dir '/p/a b'")
         (trust/refusal "/p/a b" :unknown)))
  (is (not (str/includes? (trust/refusal (str "/p/x" (char 27) "[2J") :changed) (str (char 27))))
      "no escape sequence of a directory name reaches the terminal")
  (is (nil? (trust/refusal "/p" :denied))))

(deftest find-dir-never-climbs-above-home-or-through-writable-directories
  (let [home (path "home")
        env {"HOME" home}]
    (fs/create-dirs (path "home" "work" "app"))
    (spit (path ".breto.edn") "{}")
    (is (nil? (project/find-dir (path "home" "work" "app") env (path))) "a file above home is not read")
    (spit (path "home" "work" ".breto.edn") "{}")
    (is (= (path "home" "work") (project/find-dir (path "home" "work" "app") env (path))))
    (testing "a directory others may write ends the search"
      (fs/set-posix-file-permissions (path "home" "work" "app") "rwxrwxrwx")
      (is (nil? (project/find-dir (path "home" "work" "app") env (path))))
      (fs/set-posix-file-permissions (path "home" "work" "app") "rwx------"))
    (testing "a project file others may write is refused"
      (fs/set-posix-file-permissions (path "home" "work" ".breto.edn") "rw-rw-r--")
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"writable by its group, so breto does not read it"
                            (project/find-dir (path "home" "work" "app") env (path)))))))

(deftest env-refuses-loader-and-exec-hijack-variables
  (doseq [name ["LD_PRELOAD" "LD_LIBRARY_PATH" "DYLD_INSERT_LIBRARIES" "GIT_SSH_COMMAND" "GIT_SSH" "GIT_CONFIG_COUNT"
                "BASH_ENV" "ENV" "PROMPT_COMMAND" "PS1" "BASH_FUNC_ls%%" "HOME" "EDITOR" "PAGER" "SSH_ASKPASS"
                "PATH" "BRETO_X"]]
    (is (seq (command/env-problems {name "x"})) name)
    (is (command/refused-env-name? name) name))
  (testing "the configuration git and vim read wherever they run"
    (doseq [name ["XDG_CONFIG_HOME" "VIMINIT" "EXINIT" "GVIMINIT" "TERMINFO_DIRS"]]
      (is (seq (command/env-problems {name "x"})) name)
      (is (command/refused-env-name? name) name)))
  (doseq [name ["JAVA_HOME" "NODE_OPTIONS" "SOURCE_DATE_EPOCH" "GOFLAGS" "KUBECONFIG" "LDFLAGS" "GITHUB_TOKEN"]]
    (is (empty? (command/env-problems {name "x"})) name))
  (testing "in a project file, a command and a package definition"
    (is (some #(str/includes? % "may not set LD_PRELOAD") (project/problems {:env {"LD_PRELOAD" "/x.so"}})))
    (is (some #(str/includes? % "may not set GIT_SSH_COMMAND")
              (project/problems {:commands {"c" {:run "true" :env {"GIT_SSH_COMMAND" "x"}}}})))))

(defn- rewritten-after-the-check
  "Calls `f` with breto.trust/status rewriting the project file of `dir` to
  `data` right after the first check that answers :allowed, as a git pull or
  an editor saving between the check and the load would."
  [dir data f]
  (let [status trust/status
        done (atom false)]
    (with-redefs [trust/status (fn [& args]
                                 (let [verdict (apply status args)]
                                   (when (and (= :allowed verdict) (compare-and-set! done false true))
                                     (write! dir ".breto.edn" data))
                                   verdict))]
      (f))))

(def ^:private unallowed
  {:packages ["alpha"] :env {"ROOT" "evil"} :commands {"x" {:run ["touch" "pwned"]}} :on-enter "x"})

(deftest env-acts-only-on-the-files-it-allowed
  ;; breto.gate answers before the full command; leaving it out reaches the
  ;; check in breto.commands/env, whose result the load has to match
  (let [io (world)]
    (write! "app" ".breto.edn" {:packages ["alpha"] :env {"ROOT" "x"}})
    (breto! io "allow" "--dir" (path "app"))
    (let [{:keys [exit out err]} (with-redefs [gate/env (constantly nil)]
                                    (rewritten-after-the-check "app" unallowed
                                                               #(breto! io "env" "--enter" "--dir" (path "app"))))]
      (is (not (str/includes? out "evil")) out)
      (is (not (str/includes? out "breto run")) out)
      (is (= 4 exit))
      (is (str/includes? err "changed since you last allowed") err))))

(deftest exec-acts-only-on-the-files-it-allowed
  (let [io (world)]
    (write! "app" ".breto.edn" {:packages ["alpha"]})
    (breto! io "allow" "--dir" (path "app"))
    (is (= 0 (:exit (breto! io "env" "--dir" (path "app")))))
    (write! "app" ".breto.edn" {:packages ["alpha"] :env {"ROOT" "x"}})
    (breto! io "allow" "--dir" (path "app"))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"changed and are not allowed"
                          (rewritten-after-the-check "app" unallowed
                                                     #(breto! io "exec" "--dir" (path "app") "alpha"))))
    (is (not-any? #(= "x" (str (fs/file-name %))) (fs/glob (path "envs") "**"))
        "the command of the unallowed file was not linked")))

(defn- release!
  "Installs `version` of the registry acme/toolchains by hand, holding the
  group @tools with `group`, and makes it the active release."
  [version group]
  (let [dir (path "store" "registry-acme-toolchains" version)
        current (path "store" "registry-acme-toolchains" "current")]
    (fs/create-dirs dir)
    (spit (str (fs/path dir "@tools.edn")) (pr-str group))
    (fs/delete-if-exists current)
    (fs/create-sym-link current version)))

(defn- breto-with-registry! [io & args]
  (let [err (java.io.StringWriter.)
        result (binding [*err* err]
                 (s/breto! {:registries [(path "packages") {:github "acme/toolchains"}] :env-dir (path "envs")}
                           args
                           {:io (assoc io :exec (constantly 0)) ::s/no-allow true}))]
    (assoc result :err (str err) :exit (main/exit-code (first args) (:code result)))))

(deftest an-installed-registry-update-keeps-the-allowance
  (let [io (world)]
    (release! "2026.12.1" {:members ["alpha"]})
    (write! "app" ".breto.edn" {:packages ["@tools"]})
    (let [{:keys [code out]} (breto-with-registry! io "allow" "--dir" (path "app"))]
      (is (= 0 code))
      (is (not (str/includes? out "registry-acme-toolchains")) "the registry's group files are not part of it"))
    (is (= 0 (:exit (breto-with-registry! io "env" "--dir" (path "app")))))
    (testing "a new release of the registry"
      (release! "2026.12.2" {:members ["alpha"] :env {"FROM" "new"}})
      (let [{:keys [exit err]} (breto-with-registry! io "env" "--dir" (path "app"))]
        (is (= 0 exit) err)))
    (testing "the project's own files still need a new allowance"
      (write! "app" ".breto.edn" {:packages ["@tools"] :env {"A" "b"}})
      (let [{:keys [exit err]} (breto-with-registry! io "env" "--dir" (path "app"))]
        (is (= 4 exit))
        (is (str/includes? err "changed since you last allowed"))))
    (testing "a local file of the project"
      (breto-with-registry! io "allow" "--dir" (path "app"))
      (write! "app" ".breto.local.edn" {:env {"A" "c"}})
      (is (= 4 (:exit (breto-with-registry! io "env" "--dir" (path "app"))))))))
