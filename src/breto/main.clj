;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.main
  (:require [clojure.string :as str]
            [breto.batch :as batch]
            [breto.cli :as entry]
            [breto.commands :as commands]
            [breto.config :as config]
            [breto.diagnose :as diagnose]
            [breto.http :as http]
            [breto.lockfile :as lockfile]
            [breto.log :as log]
            [breto.platform :as platform]
            [breto.proc :as proc]
            [breto.progress :as progress]
            [breto.registry :as registry]
            [breto.remote :as remote]
            [breto.report :as report]
            [breto.store :as store]
            [breto.token :as token]
            [briko.cli :as cli]
            [briko.terminal :as terminal]
            [clojure.stacktrace :as stacktrace]))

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
  "The function that runs each command, by name."
  {"list" commands/list-installed
   "install" commands/install
   "use" commands/use-version
   "update" commands/update
   "outdated" commands/outdated
   "check" commands/check
   "gc" commands/gc
   "uninstall" commands/uninstall
   "info" commands/info
   "report" commands/show-report
   "doctor" commands/doctor
   "search" commands/search
   "env" commands/env
   "allow" commands/allow
   "deny" commands/deny
   "run" commands/run-command
   "profile" commands/select-profile
   "exec" commands/exec-tool
   "sync" commands/sync-store
   "lock" commands/lock
   "validate" commands/validate
   "draft" commands/draft
   "test" commands/test-packages})

(defn network
  "The network operations for `config`: HTTP, the GitHub token from the
  environment or :token-command, and the waits upstream hosts announced."
  [config]
  (assoc http/io
         :github-token (token/provider (:token-command config))
         :run proc/run-command
         :run-hook proc/run-bounded
         :pick proc/pick
         :ask proc/ask
         ;; stdin and stderr both terminals; where the streams cannot be
         ;; told (macOS without a tty check), the runtime's console decides
         :interactive? (terminal/attended? {:when-unknown :console})))

(defn context
  "Everything a command needs, from the parsed options."
  [opts]
  (let [config-path (or (:config opts) (config/default-path))
        config (cond-> (config/load-config config-path)
                 (:platform opts) (assoc :platform (:platform opts)))]
    ;; a platform nothing defines would make every package look unsupported
    (when-let [named (:platform config)]
      (when-not (platform/known named)
        (throw (ex-info (str (if (:platform opts) "--platform" (str ":platform in " config-path)) " names "
                             named ", which is none of " (str/join ", " (sort platform/known)))
                        {:breto/problem :usage :platform named}))))
    {:config-path config-path
     :config config
     :opts opts
     :io (network config)
     :reporter (fn [_] (progress/reporter))
     :sleep-second! #(Thread/sleep 1000)}))

(defn- configured
  "`config` with :packages as package names, the groups expanded, and the
  versions they pin merged under :pins, where the config's own pins win."
  [config groups]
  (let [specs (map batch/split-spec (registry/expand groups (:packages config)))]
    (assoc config
           :packages (vec (distinct (map first specs)))
           :pins (merge (into {} (filter second) specs) (:pins config)))))

(defn- published
  "The published registries among `entries`, the :registries of the config at
  `config-path`, each checked."
  [config-path entries]
  (let [remotes (filter remote/remote? entries)]
    (doseq [entry remotes
            :let [problems (remote/problems entry)]
            :when (seq problems)]
      (throw (ex-info (str "invalid registry " (pr-str entry) " in " config-path ": " (str/join "; " problems))
                      {:breto/problem :invalid-package :package (pr-str entry) :files [config-path] :problems problems})))
    remotes))

(def ^:private installs-registries
  "Commands that install the published registries before the rest."
  #{"update" "sync"})

(def ^:private fetches-registries
  "Commands that install the published registries not installed yet before
  the packages they need."
  #{"install" "test" "env" "run" "exec"})

(defn- needs-registries?
  "Whether `command` installs published registries before it runs."
  [command]
  (or (installs-registries command) (fetches-registries command)))

(defn- with-registry
  "`ctx` with the registry and groups loaded and the groups in :packages
  expanded into their members, and :reload to load them again. A published
  registry is read from its active release, and its package comes first in
  :packages. One not installed yet is left out with a warning, except under
  the commands that install it first; until then their :packages holds only
  what loads. doctor runs without a registry when it fails to load,
  since diagnosing that is its job, and report needs none, so a broken
  definition still leaves the last run readable."
  [ctx command]
  (let [entries (get-in ctx [:config :registries])
        remotes (published (:config-path ctx) entries)
        builtin (into (or (registry/builtin) (sorted-map))
                      (for [entry remotes] [(str (remote/package-name entry) ".edn") (pr-str (remote/definition entry))]))
        load (fn load [ctx]
               (let [config (:config ctx)
                     missing (remove #(remote/dir config %) remotes)
                     dirs (keep #(if (remote/remote? %) (remote/dir config %) %) entries)
                     groups (registry/load-groups builtin dirs)
                     names (map remote/package-name remotes)
                     expand #(cond-> % (seq remotes) (update :packages (fn [packages] (into (vec names) packages))))]
                 (when-not (needs-registries? command)
                   (binding [*out* *err*]
                     (doseq [entry missing]
                       (println (str "[WARN] the registry " (remote/label entry) " is not installed, so its packages and groups are missing; breto update installs it")))))
                 (-> ctx
                     (assoc :registry (registry/load-registry builtin dirs (platform/current config)) :groups groups
                            :locks (registry/load-locks dirs lockfile/read-lock)
                            :published (vec names) :reload #(load ctx))
                     (update :config #(try (configured (expand %) groups)
                                           (catch clojure.lang.ExceptionInfo e
                                             (if (and (seq missing) (needs-registries? command))
                                               (configured (assoc % :packages (vec names)) groups)
                                               (throw e))))))))]
    (case command
      "report" ctx
      "doctor" (try (load ctx) (catch Exception e (assoc ctx :registry nil :load-error (diagnose/diagnose e {}))))
      (load ctx))))

(defn- registries-first
  "`ctx` loaded again after the command installed the published registries
  first: under update and sync all of them when no packages are named, else
  those not installed yet. env and run report on stderr, since their stdout
  may be shell code, and skip it with --no-install. Their results are
  under :registry-results."
  [{:keys [config published opts] :as ctx} command args]
  (let [missing (remove #(store/current-version config %) published)
        names (cond (installs-registries command) (if (seq args) missing published)
                    (and (fetches-registries command) (not (false? (:install opts)))) missing)]
    (if (and (seq names) (not (:dry-run opts)))
      (let [results (binding [*out* (if (#{"env" "run" "exec"} command) *err* *out*)]
                      (commands/install-registries ctx command (vec names)))]
        (assoc ((:reload ctx)) :registry-results results))
      ctx)))

(def ^:private changes-store
  "The commands that change the store, and so run under its lock."
  #{"install" "test" "use" "update" "gc" "uninstall" "sync" "lock"})

(defn- record-lock!
  "Rewrites the lock file, when one is configured, after a command changed the
  store. A dry run changed nothing, and sync follows the lock file, so
  rewriting it from the store would undo the versions sync failed to
  install. A failure to write it is
  reported but does not fail the command."
  [{:keys [config opts registry] :as ctx} command]
  (when-let [path (when-not (or (:dry-run opts) (= "sync" command)) (:lockfile config))]
    (try (when (lockfile/write! path config registry)
           (commands/locked! ctx command path))
         (catch Exception e
           (binding [*out* *err*]
             (println (str "[WARN] could not update the lock file " path ": " (ex-message e))))))))

(defn- locked
  "Runs `f` with `ctx` under the store lock when `command` changes the store,
  after installing the published registries it needs, and records the lock
  file afterwards."
  [ctx command args f]
  (if (changes-store command)
    (store/with-store-lock (:config ctx)
      (fn [pid]
        (binding [*out* *err*]
          (println (str "waiting for another breto run (process " pid ") to finish with the store"))))
      #(let [ctx (registries-first ctx command args)
             code (f ctx)]
         (record-lock! ctx command)
         code))
    (f (if (and (fetches-registries command)
                (some #(nil? (store/current-version (:config ctx) %)) (:published ctx)))
         (store/with-store-lock (:config ctx) (constantly nil) #(registries-first ctx command args))
         ctx))))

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

(def ^:private reported
  "Commands whose last run breto report shows."
  #{"install" "update" "outdated" "check" "test" "gc" "uninstall" "sync"})

(defn- recording-aborts
  "Runs `f`, saving its error as the report of `command` when it stops before
  reporting on any package, so breto report never shows an older run as the
  latest one."
  [command f]
  (try (f)
       (catch Exception e
         (when (reported command)
           (try (report/save! {:command command :results [] :error (diagnose/diagnose e {})})
                (catch Exception _)))
         (throw e))))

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

(defn settle!
  "Saves the run of `command` as finished when the command returned while its
  report still says it is running. Progress is recorded after every package,
  and a command that ends without a final report of its own, such as lock or
  the registry installs of env, would otherwise stay running for good."
  [command]
  (try
    (when-let [running (first (filter #(and (= command (:command %)) (:running %)) (report/load-runs)))]
      (report/save! (dissoc running :running :total :updated)))
    (catch Exception e
      (binding [*out* *err*]
        (println (str "[WARN] could not save the report to " (report/state-path) ": " (ex-message e)))))))

(defn run
  "Runs the command line and returns the process exit code. `overrides` replace
  parts of the context, which is how tests swap the network and the display."
  ([args] (run args {}))
  ([args overrides]
   (let [{:keys [args opts]} (parse args)
         [command & more] args]
     (binding [log/*debug* (boolean (:debug opts))]
       (if (= "hook" command)
         (entry/print-hook more)
         (if-let [f (dispatch command)]
           (do
            (refuse-unsupported! command opts)
            (recording-aborts command
             #(let [ctx (with-registry (merge (context opts) overrides) command)
                    chosen? (and (= "install" command) (empty? more))
                    args (if chosen? (commands/install-args ctx more) more)]
                (if (and chosen? (empty? args))
                  (do (println "Nothing chosen.") 0)
                  (let [code (locked (assoc ctx :chosen? chosen?) command args (fn [ctx] (f ctx args)))]
                    (settle! command)
                    code)))))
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
                    (let [{:keys [message summary facts advice]} (diagnose/diagnose e {})]
                      (binding [*out* *err*]
                        (println (str "[ERROR] " message))
                        (when-not (= message summary) (println (str "  " summary)))
                        (doseq [f facts] (println (str "  · " f)))
                        (doseq [a advice] (println (str "  - " a)))
                        (when (some #{"--debug" "-d"} args) (stacktrace/print-cause-trace e))))
                    (if (= :env-missing (:breto/problem (ex-data e))) ::missing 1)))]
    (System/exit (exit-code (try (first (:args (parse args))) (catch Exception _ nil)) code))))
