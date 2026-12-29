;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.main
  "Parses the command line and hands the command to breto.runner. Every
  namespace beyond the parser loads only once a command needs it: babashka
  interprets each one from source at every start, and loading all of breto
  takes about a second, which help, a mistyped command and the answers of
  breto.gate do without."
  (:require [clojure.string :as str]
            [breto.cli :as entry]
            [breto.log :as log]
            [briko.cli :as cli]))

(def ^:private usage
  "The help text breto prints for help, no command or an unknown one."
  "Usage: breto <command> [args] [--config FILE] [--platform PLATFORM] [--debug]

Commands:
  list                      installed packages and versions (* marks the active one)
  install PKG[@VERSION]...  install and activate, latest unless a version is given
  use PKG VERSION           activate an installed version
  use PKG --previous        activate the newest installed version older than the active one
  update [PKG...]           install the latest (or pinned) version of the configured packages
  outdated [PKG...]         configured packages with a newer release
  check [PKG...] [--all]    whether the latest release of each configured package (or every
                            package with --all) exists and can be verified, without downloading;
                            --platforms all|PLATFORM,... checks those platforms' assets
  test [PKG[@VERSION]...]   install each package like install and run the :tests of its
                            definition, commands that must exit 0
  gc [PKG...] [--keep N]    delete all but the N most recent versions, never the active one,
                            and what killed installs left behind;
                            with :prune true and no PKG, also uninstall unconfigured packages
  uninstall PKG...          delete a package and every link into it
  sync [--dry-run]          install and activate exactly the versions in :lockfile, checked against
                            their hashes, and uninstall the packages it does not list
  lock DIR [--check]        write DIR/breto.lock with the hash of every version a group in the
                            registry directory DIR pins; --check fails when it is out of date
  validate DIR              check every definition and group in the registry directory DIR
                            on every platform, without downloading anything
  install                   choose packages to install in fzf or sk, else in a numbered prompt;
                            --query TERMS starts with a search
  search [TERM...]          the definitions whose name, description or source has every term
  hook bash                 print the bash hook that runs breto env on entering a project:
                            eval \"$(breto hook bash)\" in .bashrc
  run [COMMAND [ARG...]]    run a command of the project's :commands with its tools on PATH,
                            after those it :depends on; without one, choose it in fzf or sk
  profile [PROFILE [OPTION]] select the option of each of the project's :profiles whose
                            variables breto env and breto run set; without an option,
                            choose it in fzf or sk; --clear [PROFILE] selects nothing,
                            --yes skips the question of an option with :confirm true
  exec COMMAND [ARG...]     run a command of the project's packages after bringing the project
                            up to date; what the project's bin directory runs when a file
                            deciding its versions changed
  env [--shell fish|github] link the versions .breto.edn and .breto.local.edn list for this
                            project, with its commands, and print the
                            shell code putting them first on PATH: eval \"$(breto env)\";
                            --shell github prints lines for $GITHUB_ENV instead;
                            --only project keeps just the project's commands and the
                            system's on PATH, --only declared adds the :packages of
                            the configuration;
                            --no-install fails with exit code 3 instead of installing a
                            missing version;
                            --no-wait fails instead of waiting when it must install while
                            another run changes the store
                            a project acts only once its files are allowed: until then env
                            prints how to allow them and exits with code 4
  allow [--dir DIR]         allow the project's .breto.edn, .breto.local.edn and group files
                            with the content they hold now, so env and the hook act on it
  deny [--dir DIR]          deny them as they are now, so the hook leaves the project alone
                            without asking until they change
  draft OWNER/REPO          print a draft definition of the GitHub repository's package from its
                            latest release: the asset of each platform, the command inside each
                            archive, the license, what verifies a download and a version test,
                            with a TODO for whatever it could not decide; --name NAME names the
                            package, --out FILE writes it to a new file, --no-inspect downloads
                            no archive; refuses a package that --dir DIR, the directory of
                            --out or a configured registry defines already
  info PKG                  the resolved package definition
  report [COMMAND...]       the reports of the last run of each command;
                            --brief prints the latest in a few lines, for notifications
  doctor                    check the environment, configuration and store

After a package that downloaded something, install, update and sync wait :delay seconds, or as
long as an upstream host's rate limit asks if that is longer; env and run skip :delay, and
--delay N overrides it for every command.
gc and uninstall accept --dry-run. uninstall refuses configured packages unless --force,
since the next update would install them again.
install and update refuse downloads they cannot verify unless --no-verify is given; with
--locked they install the versions in :lockfile and check each download against its hash.
--platform resolves the definitions for linux-x86_64, linux-aarch64, darwin-x86_64 or
darwin-aarch64 instead of this machine's platform, as check and lock need for another one.
Every failure is explained with what to do; --debug adds each request and stack traces.")

(def ^:private dispatch
  "The function of breto.commands that runs each command, by name. It is
  resolved when the command runs, so help and a mistyped command load none
  of them."
  {"list" 'breto.commands/list-installed
   "install" 'breto.commands/install
   "use" 'breto.commands/use-version
   "update" 'breto.commands/update
   "outdated" 'breto.commands/outdated
   "check" 'breto.commands/check
   "gc" 'breto.commands/gc
   "uninstall" 'breto.commands/uninstall
   "info" 'breto.commands/info
   "report" 'breto.commands/show-report
   "doctor" 'breto.commands/doctor
   "search" 'breto.commands/search
   "env" 'breto.commands/env
   "allow" 'breto.commands/allow
   "deny" 'breto.commands/deny
   "run" 'breto.commands/run-command
   "profile" 'breto.commands/select-profile
   "exec" 'breto.commands/exec-tool
   "sync" 'breto.commands/sync-store
   "lock" 'breto.commands/lock
   "validate" 'breto.commands/validate
   "draft" 'breto.commands/draft
   "test" 'breto.commands/test-packages})

(def parse-spec
  "The briko.cli spec of breto's command line: its commands, where run and
  exec hand everything from the program they run on unread, and its
  options, each read wherever it stands. A misspelled option is refused,
  so --dry-rnu cannot install for real."
  {:commands (mapv (fn [command] (cond-> {:name command} (#{"run" "exec"} command) (assoc :pass-through? true)))
                   (sort (into #{"hook" "help"} (keys dispatch))))
   :options (into [{:name :debug :aliases [:d] :coerce :boolean}
                   {:name :keep :coerce :long}
                   {:name :delay :coerce :long}]
                  (concat (for [switch [:verify :force :dry-run :all :previous :locked :brief :wait :install
                                        :check :enter :clear :yes :inspect]]
                            {:name switch :coerce :boolean})
                          (for [valued [:dir :config :platform :platforms :query :shell :only :name :out]]
                            {:name valued})))})

(defn parse
  "The command line as {:args :opts}, the command first among :args and
  options read wherever they stand. breto run and exec stop reading options
  at the name of the command they run, so that command gets the rest as
  given. A command breto does not know comes back alone, so the caller can
  answer with the usage; any other refusal is a :usage problem."
  [args]
  (try
    (let [{:keys [command args opts]} (cli/parse args parse-spec)]
      {:args (cond->> args command (into [command])) :opts opts})
    (catch clojure.lang.ExceptionInfo e
      (let [{:keys [type option command]} (ex-data e)]
        (cond
          (= ::cli/unknown-command type) {:args [command] :opts {}}
          (contains? cli/refusal-types type) (throw (ex-info (ex-message e) {:breto/problem :usage :option option} e))
          :else (throw e))))))

(def ^:private previews
  "The commands that implement --dry-run."
  #{"gc" "uninstall" "sync"})

(defn refuse-unsupported!
  "Throws a usage error when `opts` asks `command` for a dry run it does not
  implement, before anything runs: a command that ignored --dry-run would
  change the store while the caller expects a preview."
  [command opts]
  (when (and (:dry-run opts) (not (previews command)))
    (throw (ex-info (str "breto " command " has no --dry-run; " (str/join ", " (sort previews)) " have one")
                    {:breto/problem :usage :command command :option :dry-run}))))

(defn run
  "Runs the command line and returns the process exit code. `overrides` replace
  parts of the context, which is how tests swap the network and the display.
  The context keeps the command line as given under :argv, for the breto that
  takes an update over."
  ([args] (run args {}))
  ([args overrides]
   (let [argv args
         {:keys [args opts]} (parse args)
         [command & more] args]
     (binding [log/*debug* (boolean (:debug opts))]
       (if (= "hook" command)
         (entry/print-hook more)
         (if-let [f (dispatch command)]
           (do
            (refuse-unsupported! command opts)
            (or (when (= "env" command) ((requiring-resolve 'breto.gate/env) opts overrides))
                ((requiring-resolve 'breto.runner/run-command) command (requiring-resolve f) more opts (merge {:argv (vec argv)} overrides))))
           (do (println usage) (if (#{nil "help"} command) 0 2))))))))

(defn exit-code
  "The process exit code for the `code` `run` returned for `command`: run and
  exec pass on the code of the program they ran, as a wrapper script relies
  on, every other command exits 1 on failure, 3 means an environment is
  missing and 4 that the user has not allowed the project's files."
  [command code]
  (cond (= ::missing code) 3
        (= :breto/not-allowed code) 4
        (and (#{"run" "exec"} command) (integer? code) (<= 1 code 255)) code
        (and (integer? code) (pos? code)) 1
        :else 0))

(defn -main
  "Runs breto with the command line `args`, explains a failure on stderr and
  exits with the code `exit-code` gives."
  [& args]
  (let [code (try (run args)
                  (catch Exception e
                    (let [{:keys [message summary facts advice]} ((requiring-resolve 'breto.diagnose/diagnose) e {})]
                      (binding [*out* *err*]
                        (println (str "[ERROR] " message))
                        (when-not (= message summary) (println (str "  " summary)))
                        (doseq [f facts] (println (str "  · " f)))
                        (doseq [a advice] (println (str "  - " a)))
                        (when (some #{"--debug" "-d"} args) ((requiring-resolve 'clojure.stacktrace/print-cause-trace) e))))
                    (if (= :env-missing (:breto/problem (ex-data e))) ::missing 1)))]
    (System/exit (exit-code (try (first (:args (parse args))) (catch Exception _ nil)) code))))
