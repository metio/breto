;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.env-hook-test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [breto.main :as main]
            [breto.support :as s :refer [path]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(defn- fake-breto!
  "A breto that logs each env call and prints the exports of a project bin
  directory, or fails when the project file says :fail. A project file
  saying :untrusted is refused with exit code 4 until the project holds a
  file named allowed. A project file saying
  :missing fails with exit code 3 under --no-install until a call without it
  installed, and one saying :broken fails that call."
  []
  (fs/create-dirs (path "fake"))
  (spit (path "fake" "breto")
        (str "#!/bin/sh\n"
             "for dir; do :; done\n"
             "echo \"$dir\" >> " (path "calls") "\n"
             "echo \"$*\" >> " (path "args") "\n"
             "grep -qs :fail \"$dir/.breto.edn\" && { echo failed >&2; exit 1; }\n"
             "if grep -qs :untrusted \"$dir/.breto.edn\" && [ ! -f \"$dir/allowed\" ]; then\n"
             "  echo \"[breto] $dir is not allowed\" >&2; exit 4\n"
             "fi\n"
             "if grep -qs :missing \"$dir/.breto.edn\" && [ ! -f \"$dir/installed\" ]; then\n"
             "  case \" $* \" in *\" --no-install \"*) echo missing >&2; exit 3 ;; esac\n"
             "  grep -qs :broken \"$dir/.breto.edn\" && { echo boom >&2; exit 1; }\n"
             "  touch \"$dir/installed\"\n"
             "fi\n"
             "bin=" (path "envs") "/$(basename \"$dir\")\n"
             "mkdir -p \"$bin\" && touch \"$bin\"\n"
             "printf 'export PATH=%s:\"$PATH\"\\nexport BRETO_PROJECT=%s\\nexport BRETO_ENV_BIN=%s\\nexport BRETO_ENV_FILES=%s/.breto.edn:%s\\n' \"$bin\" \"$dir\" \"$bin\" \"$dir\" " (path "shared" "@group.edn") "\n"))
  (fs/set-posix-file-permissions (path "fake" "breto") "rwxr-xr-x"))

(defn- project! [name content]
  (fs/create-dirs (path name "src"))
  (spit (path name ".breto.edn") content))

(defn- outside-projects
  "The environment of this process without the variables of a project it may
  run in, such as the one the breto action sets up in CI, and with HOOK
  naming the hook. The shells start in the test root, since this repository
  is a project of its own."
  []
  (-> (into {} (remove #(str/starts-with? (key %) "BRETO_")) (System/getenv))
      (assoc "HOOK" (str (fs/absolutize "shell/env-hook.bash")))))

(defn- session
  "Runs `steps`, shell lines, in one bash that sourced the hook, calling the
  hook after each like a prompt would, and returns what the last one printed."
  [& steps]
  (let [script (str "PATH=" (path "fake") ":/usr/bin:/bin\n"
                    "source \"$HOOK\"\n"
                    (str/join "\n" (map #(str % "\n__breto_env") steps))
                    "\necho \"PATH=$PATH|PROJECT=$BRETO_PROJECT\"\n")]
    (str/trim (:out (process/shell {:dir (path) :env (outside-projects) :out :string :err :string} "bash" "--norc" "-c" script)))))

(defn- calls []
  (if (fs/exists? (path "calls")) (str/split-lines (slurp (path "calls"))) []))

(deftest entering-a-project-runs-env-once
  (fake-breto!)
  (project! "app" "{:packages [\"kind\"]}")
  (is (= (str "PATH=" (path "envs" "app") ":" (path "fake") ":/usr/bin:/bin|PROJECT=" (path "app"))
         (session (str "cd " (path "app" "src")) "cd .." "true")))
  (is (= [(path "app")] (calls))))

(deftest only-entering-asks-for-the-greeting
  (fake-breto!)
  (project! "app" "{:packages [\"kind\"]}")
  (session (str "cd " (path "app")) (str "sleep 1; touch " (path "app" ".breto.edn")))
  (let [[first-call second-call] (str/split-lines (slurp (path "args")))]
    (is (str/includes? first-call "--enter"))
    (is (some? second-call))
    (is (not (str/includes? second-call "--enter")))))

(deftest a-local-file-alone-makes-a-project
  (fake-breto!)
  (fs/create-dirs (path "solo"))
  (spit (path "solo" ".breto.local.edn") "{:packages [\"kind\"]}")
  (session (str "cd " (path "solo")))
  (is (= [(path "solo")] (calls))))

(deftest leaving-a-project-restores-path
  (fake-breto!)
  (project! "app" "{:packages [\"kind\"]}")
  (is (= (str "PATH=" (path "fake") ":/usr/bin:/bin|PROJECT=")
         (session (str "cd " (path "app")) (str "cd " (path))))))

(deftest switching-projects-replaces-the-entry
  (fake-breto!)
  (project! "one" "{:packages [\"kind\"]}")
  (project! "two" "{:packages [\"helm\"]}")
  (is (= (str "PATH=" (path "envs" "two") ":" (path "fake") ":/usr/bin:/bin|PROJECT=" (path "two"))
         (session (str "cd " (path "one")) (str "cd " (path)) (str "cd " (path "two")))))
  (is (= [(path "one") (path "two")] (calls))))

(deftest editing-the-project-file-runs-env-again
  (fake-breto!)
  (project! "app" "{:packages [\"kind\"]}")
  (session (str "cd " (path "app")) "sleep 1.1; echo '{:packages [\"helm\"]}' > .breto.edn" "true")
  (is (= [(path "app") (path "app")] (calls))))

(deftest a-failing-env-is-not-retried-on-every-prompt
  (fake-breto!)
  (project! "app" "{:fail true}")
  (testing "stays off PATH and runs once"
    (is (= (str "PATH=" (path "fake") ":/usr/bin:/bin|PROJECT=")
           (session (str "export XDG_RUNTIME_DIR=" (path)) (str "cd " (path "app")) "true" "true")))
    (is (= 1 (count (calls))))))

(deftest a-failing-env-is-retried-once-the-file-changes
  (fake-breto!)
  (project! "app" "{:fail true}")
  (is (= (str "PATH=" (path "envs" "app") ":" (path "fake") ":/usr/bin:/bin|PROJECT=" (path "app"))
         (session (str "export XDG_RUNTIME_DIR=" (path))
                  (str "cd " (path "app"))
                  "sleep 1.1; echo '{:packages [\"kind\"]}' > .breto.edn"
                  "true")))
  (is (= 2 (count (calls)))))

(def ^:private finished
  "A prompt that waits up to ten seconds for the background install."
  "for i in $(seq 100); do [ -s \"$__breto_pending\" ] && break; sleep 0.1; done")

(deftest a-missing-version-installs-in-the-background-and-links-at-the-next-prompt
  (fake-breto!)
  (project! "app" "{:missing true}")
  (is (= (str "PATH=" (path "envs" "app") ":" (path "fake") ":/usr/bin:/bin|PROJECT=" (path "app"))
         (session (str "export XDG_RUNTIME_DIR=" (path)) (str "cd " (path "app")) finished "true")))
  (is (= [(path "app") (path "app") (path "app")] (calls)))
  (let [args (str/split-lines (slurp (path "args")))]
    (is (str/includes? (first args) "--no-install"))
    (is (not (str/includes? (second args) "--no-install")) "the background run installs")
    (is (str/includes? (nth args 2) "--no-install"))))

(deftest a-failed-background-install-is-reported-once
  (fake-breto!)
  (project! "app" "{:missing true :broken true}")
  (let [script (str "export XDG_RUNTIME_DIR=" (path) "\nPATH=" (path "fake") ":/usr/bin:/bin\nsource \"$HOOK\"\n"
                    "cd " (path "app") "\n__breto_env\n" finished "\n__breto_env\n__breto_env\n"
                    "echo \"PROJECT=$BRETO_PROJECT\"\n")
        {:keys [out err]} (process/shell {:dir (path) :env (outside-projects) :out :string :err :string} "bash" "--norc" "-c" script)]
    (is (= "PROJECT=" (str/trim out)))
    (is (= 1 (count (re-seq #"boom" err))) err)
    (is (str/includes? err "installing what"))
    (is (not (str/includes? err "missing")) "the --no-install error is not shown when the hook installs")))

(deftest sourcing-twice-hooks-once
  (is (= "__breto_env;x"
         (str/trim (:out (process/shell {:dir (path) :env (outside-projects) :out :string} "bash" "--norc" "-c"
                                        "PROMPT_COMMAND=x; source \"$HOOK\"; source \"$HOOK\"; echo \"$PROMPT_COMMAND\""))))))

(deftest editing-a-group-file-runs-env-again
  (fake-breto!)
  (project! "app" "{:packages [\"@group\"]}")
  (fs/create-dirs (path "shared"))
  (spit (path "shared" "@group.edn") "{:members [\"kind\"]}")
  (session (str "cd " (path "app")) (str "sleep 1.1; echo '{:members [\"helm\"]}' > " (path "shared" "@group.edn")) "true")
  (is (= [(path "app") (path "app")] (calls))))

(deftest leaving-a-project-unsets-its-files
  (fake-breto!)
  (project! "app" "{:packages [\"kind\"]}")
  (is (= "unset"
         (str/trim (:out (process/shell {:dir (path) :env (outside-projects) :out :string :err :string} "bash" "--norc" "-c"
                                        (str "PATH=" (path "fake") ":/usr/bin:/bin\nsource \"$HOOK\"\n"
                                             "cd " (path "app") "\n__breto_env\ncd " (path) "\n__breto_env\n"
                                             "echo \"${BRETO_ENV_FILES-unset}\"")))))))

(deftest another-shells-env-run-does-not-hide-an-edit
  (fake-breto!)
  (project! "app" "{:packages [\"kind\"]}")
  (session (str "cd " (path "app"))
           (str "sleep 1.1; echo '{:packages [\"helm\"]}' > .breto.edn; sleep 1.1; touch " (path "envs" "app"))
           "true")
  (is (= [(path "app") (path "app")] (calls))))

(deftest a-failing-env-in-the-next-project-leaves-the-previous-one
  (fake-breto!)
  (project! "one" "{:packages [\"kind\"]}")
  (project! "two" "{:fail true}")
  (is (= (str "PATH=" (path "fake") ":/usr/bin:/bin|PROJECT=")
         (session (str "export XDG_RUNTIME_DIR=" (path)) (str "cd " (path "one")) (str "cd " (path "two"))))))

(deftest a-child-shell-outside-the-project-leaves-it
  (fake-breto!)
  (project! "app" "{:packages [\"kind\"]}")
  (is (= (str "PATH=" (path "fake") ":/usr/bin:/bin|PROJECT=")
         (session (str "cd " (path "app")) (str "unset __breto_project __breto_stamp; cd " (path))))))

(deftest the-hook-runs-under-nounset
  (fake-breto!)
  (project! "app" "{:fail true}")
  (let [{:keys [err]} (process/shell {:dir (path) :env (outside-projects) :out :string :err :string :continue true} "bash" "--norc" "-c"
                                     (str "PATH=" (path "fake") ":/usr/bin:/bin\nsource \"$HOOK\"\nset -u\n"
                                          "__breto_env\ncd " (path "app") "\n__breto_env\n__breto_env\ncd " (path) "\n__breto_env\n"))]
    (is (not (str/includes? err "unbound variable")) err)))

(deftest the-failure-marker-is-not-at-a-predictable-path
  (fake-breto!)
  (project! "app" "{:fail true}")
  (is (= "unpredictable"
         (str/trim (:out (process/shell {:dir (path) :env (outside-projects) :out :string :err :string} "bash" "--norc" "-c"
                                        (str "unset XDG_RUNTIME_DIR\nPATH=" (path "fake") ":/usr/bin:/bin\nsource \"$HOOK\"\n"
                                             "cd " (path "app") "\n__breto_env\n"
                                             "[ -n \"$__breto_stamp\" ] && [ \"$__breto_stamp\" != /tmp/breto-hook-$$ ] && echo unpredictable")))))))

(deftest breto-hook-prints-the-hook-without-a-configuration
  (let [out (java.io.StringWriter.)
        code (binding [*out* out]
               (main/run ["hook" "bash" "--config" (path "missing" "config.edn")]))]
    (is (= 0 code))
    (is (= (slurp "shell/env-hook.bash") (str out))))
  (testing "another shell is refused"
    (binding [*err* (java.io.StringWriter.)]
      (is (= 2 (main/run ["hook" "fish"]))))))

(deftest the-printed-hook-works-when-evaluated
  (fake-breto!)
  (project! "app" "{}")
  (spit (path "hook.bash") (with-out-str (main/run ["hook" "bash"])))
  (let [script (str "PATH=" (path "fake") ":/usr/bin:/bin\n"
                    "eval \"$(cat " (path "hook.bash") ")\"\n"
                    "cd " (path "app" "src") "\n__breto_env\n"
                    "echo \"PROJECT=$BRETO_PROJECT\"\n")]
    (is (= (str "PROJECT=" (path "app"))
           (str/trim (:out (process/shell {:dir (path) :env (outside-projects) :out :string :err :string} "bash" "--norc" "-c" script)))))))

(deftest a-project-nobody-allowed-is-left-and-asked-about-once
  (fake-breto!)
  (project! "app" "{:untrusted true}")
  (let [script (str "export XDG_RUNTIME_DIR=" (path) " XDG_STATE_HOME=" (path "state") "\n"
                    "PATH=" (path "fake") ":/usr/bin:/bin\nsource \"$HOOK\"\n"
                    "cd " (path "app") "\n__breto_env\n__breto_env\n__breto_env\n"
                    "echo \"PROJECT=$BRETO_PROJECT\"\n")
        {:keys [out err]} (process/shell {:dir (path) :env (outside-projects) :out :string :err :string}
                                         "bash" "--norc" "-c" script)]
    (is (= "PROJECT=" (str/trim out)))
    (is (= 1 (count (re-seq #"is not allowed" err))) err)
    (is (= 1 (count (calls))))))

(deftest allowing-a-project-switches-to-it-at-the-next-prompt-with-enter
  (fake-breto!)
  (project! "app" "{:untrusted true}")
  (is (= (str "PATH=" (path "envs" "app") ":" (path "fake") ":/usr/bin:/bin|PROJECT=" (path "app"))
         (session (str "export XDG_RUNTIME_DIR=" (path) " XDG_STATE_HOME=" (path "state"))
                  (str "cd " (path "app"))
                  "true"
                  (str "sleep 0.05; touch allowed; mkdir -p " (path "state" "breto" "trust")
                       "; touch " (path "state" "breto" "trust" "entry.edn")))))
  (is (= 2 (count (calls))))
  (is (str/includes? (last (str/split-lines (slurp (path "args")))) "--enter")
      "the first run after the allowance enters the project"))

(deftest a-project-that-loses-its-allowance-is-left
  (fake-breto!)
  (project! "app" "{:packages [\"kind\"]}")
  (is (= (str "PATH=" (path "fake") ":/usr/bin:/bin|PROJECT=")
         (session (str "export XDG_RUNTIME_DIR=" (path) " XDG_STATE_HOME=" (path "state"))
                  (str "cd " (path "app"))
                  "sleep 0.05; echo '{:untrusted true}' > .breto.edn"))))
