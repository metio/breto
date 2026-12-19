;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.runner
  "Runs a command of breto.commands: builds its context from the
  configuration, loads the registry it needs, takes the store lock for
  commands that change the store and records the run. breto.main loads this
  namespace only once the command line names a command, since it pulls in
  every command and the code they share."
  (:require [clojure.string :as str]
            [breto.batch :as batch]
            [breto.catalog :as catalog]
            [breto.commands :as commands]
            [breto.config :as config]
            [breto.diagnose :as diagnose]
            [breto.groups :as groups]
            [breto.hooks :as hooks]
            [breto.http :as http]
            [breto.lockfile :as lockfile]
            [breto.platform :as platform]
            [breto.proc :as proc]
            [breto.progress :as progress]
            [breto.project :as project]
            [breto.registry :as registry]
            [breto.remote :as remote]
            [breto.report :as report]
            [breto.store :as store]
            [breto.token :as token]
            [briko.terminal :as terminal]))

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
  (let [specs (map batch/split-spec (groups/expand groups (:packages config)))]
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

(def ^:private project-commands
  "The commands that act on the project at or above --dir, and so read only
  the definitions `reachable` names."
  #{"env" "run" "exec"})

(defn- reachable
  "The names of the packages a project command can look up: those of the
  project at or above --dir, the configuration's :packages, the published
  registries and `commands/install-tools`. A registry holds thousands of
  definitions, and reading them all would cost the shell hook seconds on
  entering every project. nil, meaning every definition, when the project or
  the configuration does not read, so the command meets the problem as it
  would with the whole registry."
  [{:keys [config opts]} groups published]
  (try
    (let [dir (project/find-dir (or (:dir opts) "."))
          specs (concat (when dir (:specs (project/load-project groups dir (constantly nil))))
                        (groups/expand groups (:packages config))
                        published
                        commands/install-tools)]
      (set (map groups/package-of specs)))
    (catch Exception _ nil)))

(defn- warn-broken!
  "Names on stderr each definition of `registry` that did not load and is
  not in the set `warned` yet, and adds it there, so a registry loaded again
  after the published registries were installed warns about each once."
  [registry warned]
  (binding [*out* *err*]
    (doseq [[name e] (registry/broken registry)
            :when (not (contains? @warned name))]
      (swap! warned conj name)
      (println (str "[WARN] the definition of " name " does not load, so " name " is left out: " (ex-message e)
                    (when-let [files (seq (:files (ex-data e)))] (str " (" (str/join ", " files) ")"))
                    "; a registry can use a form only a newer breto reads, which breto update breto installs")))))

(defn- with-registry
  "`ctx` with the registry and groups loaded and the groups in :packages
  expanded into their members, and :reload to load them again. A published
  registry is read from its active release, and its package comes first in
  :packages. One not installed yet is left out with a warning, except under
  the commands that install it first; until then their :packages holds only
  what loads. A definition that does not load is left out with a warning,
  so the other packages, breto itself among them, can still be installed.
  A project command reads only the definitions `reachable` names. doctor
  runs without a registry when it fails to load, since diagnosing that is
  its job, and report needs none, so a broken group still leaves the last
  run readable."
  [ctx command]
  (let [entries (get-in ctx [:config :registries])
        remotes (published (:config-path ctx) entries)
        builtin (into (or (catalog/builtin) (sorted-map))
                      (for [entry remotes] [(str (remote/package-name entry) ".edn") (pr-str (remote/definition entry))]))
        warned (atom #{})
        load (fn load [ctx]
               (let [config (:config ctx)
                     missing (remove #(remote/dir config %) remotes)
                     dirs (keep #(if (remote/remote? %) (remote/dir config %) %) entries)
                     groups (groups/load-groups builtin dirs)
                     names (map remote/package-name remotes)
                     expand #(cond-> % (seq remotes) (update :packages (fn [packages] (into (vec names) packages))))]
                 (when-not (needs-registries? command)
                   (binding [*out* *err*]
                     (doseq [entry missing]
                       (println (str "[WARN] the registry " (remote/label entry) " is not installed, so its packages and groups are missing; breto update installs it")))))
                 (-> ctx
                     (assoc :registry (doto (registry/load-registry builtin dirs (platform/current config)
                                                                    (when (project-commands command) (reachable ctx groups names)))
                                        (warn-broken! warned))
                            :groups groups
                            :locks (registry/load-locks dirs lockfile/read-lock)
                            :published (vec names)
                            :unloaded (vec (map remote/package-name missing))
                            :reload #(load ctx))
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
  under :registry-results. `ctx` is also loaded again when another run
  installed a registry that was missing when it was loaded, as a run that
  waited for the store lock finds."
  [{:keys [config published unloaded opts] :as ctx} command args]
  (let [missing (remove #(store/current-version config %) published)
        names (cond (installs-registries command) (if (seq args) missing published)
                    (and (fetches-registries command) (not (false? (:install opts)))) missing)]
    (if (and (seq names) (not (:dry-run opts)))
      (let [results (binding [*out* (if (#{"env" "run" "exec"} command) *err* *out*)]
                      (commands/install-registries ctx command (vec names)))]
        (assoc ((:reload ctx)) :registry-results results))
      (if (some #(store/current-version config %) unloaded)
        ((:reload ctx))
        ctx))))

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

(defn- on-store-wait
  "The wait callback of the store lock: prints that this run waits for the
  run `pid`, or with --no-wait gives up at once."
  [{:keys [opts]}]
  (fn [pid]
    (if (false? (:wait opts))
      (throw (ex-info (str "another breto run (process " pid ") is changing the store")
                      {:breto/problem :store-busy :pid pid}))
      (binding [*out* *err*]
        (println (str "waiting for another breto run (process " pid ") to finish with the store"))))))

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
    ;; --no-install installs nothing, so it never waits for the lock: the
    ;; hook runs it, and Ctrl-C may not reach a command a prompt hook runs.
    (f (cond (not (fetches-registries command)) ctx
             (false? (:install (:opts ctx))) (registries-first ctx command args)
             (some #(nil? (store/current-version (:config ctx) %)) (:published ctx))
             (store/with-store-lock (:config ctx) (on-store-wait ctx) #(registries-first ctx command args))
             :else ctx))))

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

(defn run-command
  "Runs `command`, the breto.commands function `f`, with `args` and the
  parsed `opts`, and returns its exit code. `overrides` replace parts of the
  context, which is how tests swap the network and the display."
  [command f args opts overrides]
  (recording-aborts command
   #(let [ctx (merge (context opts) overrides)
          session (commands/hook-session ctx command)]
      ;; every batch of the command, the registry installs before it
      ;; included, keeps its results in the session; :finished runs once
      ;; over all of them, also when the command stops with an exception
      ;; after a batch, so a failure that batch reported still notifies
      (try
        (let [ctx (with-registry (assoc ctx :hook-session session) command)
              chosen? (and (= "install" command) (empty? args))
              args (if chosen? (commands/install-args ctx args) args)]
          (if (and chosen? (empty? args))
            (do (println "Nothing chosen.") 0)
            (let [code (locked (assoc ctx :chosen? chosen?) command args (fn [ctx] (f ctx args)))]
              (settle! command)
              code)))
        (finally
          (hooks/finished! session))))))
