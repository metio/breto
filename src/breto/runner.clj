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
            [breto.released :as released]
            [breto.remote :as remote]
            [breto.report :as report]
            [breto.store :as store]
            [breto.takeover :as takeover]
            [breto.token :as token]
            [briko.terminal :as terminal]))

(defn network
  "The network operations for `config`: HTTP, the GitHub token from the
  environment or :token-command, the waits upstream hosts announced, and what
  the run learns of the release manifests."
  [config]
  (assoc http/io
         :github-token (token/provider (:token-command config))
         :manifests (released/session)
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

(def ^:private subset-commands
  "The commands that know from their arguments, the configuration and the
  store which packages they look up. Every other command reads all
  definitions: gc and sync look up the packages of every project."
  #{"install" "test" "update" "outdated" "check" "use" "uninstall" "list" "info" "lock"})

(defn- whole-registry?
  "Whether `command` reads every definition: install without arguments offers
  them all, update without arguments also updates the projects, and check
  --all checks them all."
  [command args opts]
  (or (not (subset-commands command))
      (and (#{"install" "update"} command) (empty? args))
      (and (= "check" command) (:all opts))))

(defn- wanted
  "The names of the packages whose definitions `command` with `args` reads, or
  nil for every one, also when they cannot be told. Besides the packages the
  arguments name, a command of `subset-commands` needs those of :packages,
  whose links and lock entries it must keep; those installed, whose active
  version may be revoked; the published registries; and
  `commands/install-tools`. allow, deny and profile need groups only."
  [{:keys [config opts] :as ctx} command args groups published]
  (cond
    (project-commands command) (reachable ctx groups published)
    (#{"allow" "deny" "profile"} command) #{}
    (whole-registry? command args opts) nil
    :else (try
            (let [named (case command
                          "use" (take 1 args)
                          "lock" (map key (commands/own-groups groups (first args)))
                          args)]
              (into (set (map groups/package-of (concat (groups/expand groups named)
                                                        (groups/expand groups (:packages config)))))
                    (concat (store/installed-packages config) published commands/install-tools)))
            (catch Exception _ nil))))

(def ^:private silent-about-groups
  "The commands that act on one project and do not warn about the groups that
  do not load: one the project uses is an error, and the shell hook would
  repeat the warning about any other on entering every project."
  (into project-commands ["allow" "deny" "profile"]))

(def ^:private without-packages
  "The commands that do not read the configured packages, and so run while
  :packages names a group that does not load."
  #{"info" "list" "search" "draft" "allow" "deny" "profile"})

(defn- warn-broken!
  "Names on stderr each definition of `registry` and each group of `groups`
  that did not load and is not in the set `warned` yet, and adds it there, so
  a registry loaded again after the published registries were installed warns
  about each once."
  [registry groups warned]
  (binding [*out* *err*]
    (doseq [[what broken] [["definition of " (registry/broken registry)] ["group " (groups/broken groups)]]
            [name e] broken
            :when (not (contains? @warned name))]
      (swap! warned conj name)
      (println (str "[WARN] the " what name " does not load, so " (if (groups/group-name? name) "it" name) " is left out: "
                    (ex-message e)
                    (when-let [files (seq (:files (ex-data e)))] (str " (" (str/join ", " files) ")"))
                    "; a registry can use a form only a newer breto reads, which breto update breto installs")))))

(defn- with-registry
  "`ctx` with the registry and groups loaded and the groups in :packages
  expanded into their members, and :reload to load them again. A published
  registry is read from its active release, and its package comes first in
  :packages. One not installed yet is left out with a warning, except under
  the commands that install it first; until then their :packages holds only
  what loads, marked with :unread-packages? in the config when that leaves a
  group out. The commands `without-packages` go on in the same way when
  :packages does not expand. A definition or group that does not load is left
  out with a warning, so the other packages, breto itself among them, can
  still be installed. Only the definitions `wanted` names are read, and for
  `subset-commands` those names are kept under :reads. doctor runs without a
  registry when it fails to load, since diagnosing that is its job. report
  and validate need none, so a group :packages names that does not load
  leaves the last run readable and its file checkable."
  [ctx command args]
  (let [entries (get-in ctx [:config :registries])
        remotes (published (:config-path ctx) entries)
        builtin (into (or (catalog/builtin) (sorted-map))
                      (for [entry remotes] [(str (remote/package-name entry) ".edn") (pr-str (remote/definition entry))]))
        warned (atom #{})
        load (fn load [ctx]
               (let [config (:config ctx)
                     missing (remove #(remote/dir config %) remotes)
                     dirs (keep #(if (remote/remote? %) (remote/dir config %) %) entries)
                     groups (groups/load-groups builtin dirs (keep #(remote/dir config %) remotes))
                     names (map remote/package-name remotes)
                     reads (wanted ctx command args groups names)
                     expand #(cond-> % (seq remotes) (update :packages (fn [packages] (into (vec names) packages))))]
                 (when-not (needs-registries? command)
                   (binding [*out* *err*]
                     (doseq [entry missing]
                       (println (str "[WARN] the registry " (remote/label entry) " is not installed, so its packages and groups are missing; breto update installs it")))))
                 (-> ctx
                     (assoc :registry (doto (registry/load-registry builtin dirs (platform/current config) reads)
                                        (warn-broken! (when-not (silent-about-groups command) groups) warned))
                            :groups groups
                            :locks (registry/load-locks dirs lockfile/read-lock)
                            :published (vec names)
                            :unloaded (vec (map remote/package-name missing))
                            :reads (when (subset-commands command) reads)
                            :reload #(load ctx))
                     (update :config #(try (configured (expand %) groups)
                                           (catch clojure.lang.ExceptionInfo e
                                             (if (or (without-packages command)
                                                     (and (seq missing) (needs-registries? command)
                                                          (= :unknown-group (:breto/problem (ex-data e)))))
                                               (assoc (configured (assoc % :packages (vec names)) groups) :unread-packages? true)
                                               (throw e))))))))]
    (case command
      ("report" "validate") ctx
      "doctor" (try (load ctx) (catch Exception e (assoc ctx :registry nil :load-error (diagnose/diagnose e {}))))
      (load ctx))))

(defn- reloaded
  "`ctx` loaded again, with `results` added to its :registry-results. Loading
  starts from the context as first loaded, so what the run learned since is
  carried over."
  [ctx results]
  (merge ((:reload ctx))
         (select-keys ctx [:running :continued?])
         {:registry-results (into (vec (:registry-results ctx)) results)}))

(defn- registries-first
  "`ctx` loaded again after the command installed the published registries
  first: under update and sync all of them when no packages are named, else
  those not installed yet. Those :registry-results already hold, which the
  process this one continues installed, are left out. env and run report on
  stderr, since their stdout may be shell code, and skip it with
  --no-install. Their results are added to :registry-results. `ctx` is also
  loaded again when another run installed a registry that was missing when it
  was loaded, or a package whose definition was not read, as a run that
  waited for the store lock finds."
  [{:keys [config published unloaded reads opts registry-results] :as ctx} command args]
  (let [missing (remove #(store/current-version config %) published)
        names (cond (installs-registries command) (if (seq args) missing published)
                    (and (fetches-registries command) (not (false? (:install opts)))) missing)
        names (remove (set (map :package registry-results)) names)]
    (if (and (seq names) (not (:dry-run opts)))
      (let [results (binding [*out* (if (#{"env" "run" "exec"} command) *err* *out*)]
                      (commands/install-registries ctx command (vec names)))]
        (reloaded ctx results))
      (if (or (some #(store/current-version config %) unloaded)
              (and reads (not-every? reads (store/installed-packages config))))
        (reloaded ctx nil)
        ctx))))

(def ^:private changes-store
  "The commands that change the store, and so run under its lock."
  #{"install" "test" "use" "update" "gc" "uninstall" "sync" "lock"})

(defn- record-lock!
  "Rewrites the lock file, when one is configured, after a command changed the
  store. A dry run changed nothing, and sync follows the lock file, so
  rewriting it from the store would undo the versions sync failed to
  install. While the groups of a registry that is not installed are unknown,
  the configured packages are too, and rewriting the file would drop their
  entries, so it stays as it is. A failure to write it is
  reported but does not fail the command."
  [{:keys [config opts registry] :as ctx} command]
  (when-let [path (when-not (or (:dry-run opts) (= "sync" command)) (:lockfile config))]
    (try (if (:unread-packages? config)
           (binding [*out* *err*]
             (println (str "[WARN] left the lock file " path
                           " as it is, since the groups of a registry that is not installed are unknown")))
           (when (lockfile/write! path config registry)
             (commands/locked! ctx command path)))
         (catch Exception e
           (binding [*out* *err*]
             (println (str "[WARN] could not update the lock file " path ": " (ex-message e))))))))

(defn- announce-wait
  "Prints that this run waits for the breto run `pid` to release the store."
  [pid]
  (binding [*out* *err*]
    (println (str "waiting for another breto run (process " pid ") to finish with the store"))))

(defn- on-store-wait
  "The wait callback of the store lock: prints that this run waits for the
  run `pid`, or with --no-wait gives up at once."
  [{:keys [opts]}]
  (fn [pid]
    (if (false? (:wait opts))
      (throw (ex-info (str "another breto run (process " pid ") is changing the store")
                      {:breto/problem :store-busy :pid pid}))
      (announce-wait pid))))

(defn- continuing
  "`ctx` with the results of the process this one continues, when a handover
  file for `command` waits for it: under :registry-results, so nothing is
  installed twice and the report covers both processes, and in the hook
  session. Called once the store lock is held and everything is loaded, so
  that a breto failing on the configuration, the registries or the lock never
  counts as having taken the run over."
  [{:keys [hook-session] :as ctx} command]
  (if-let [{:keys [results]} (takeover/take! command (System/getenv takeover/variable))]
    (do (hooks/seed! hook-session results)
        (assoc ctx :continued? true :registry-results (vec results)))
    ctx))

(defn- work-left?
  "Whether `command` with `args` does anything after installing the registries
  and breto."
  [command args]
  (or (= "sync" command)
      (empty? args)
      (some #(not= "breto" (first (batch/split-spec %))) args)))

(defn- with-takeover
  "`ctx` with :takeover, the :version and handover :id of the breto that has to
  finish the run. When the handover cannot be written, this breto goes on and
  its result says so."
  [{:keys [running registry-results] :as ctx} command {:keys [version]}]
  (let [{:keys [id error]} (takeover/prepare! command registry-results)]
    (if id
      (assoc ctx :takeover {:version version :id id})
      (let [warning (str "breto " running " finishes this run, since " error
                         "; if a package fails its lock check, run breto " command " again")]
        (assoc ctx :registry-results
               (mapv #(cond-> % (= "breto" (:package %)) (update :warnings (fnil conj []) warning))
                     registry-results))))))

(defn- prepared
  "`ctx` after installing what comes before the packages of `command`: the
  published registries, and under update and sync breto, by the definition,
  pins and revocations those hold. With :takeover set, the rest is left to the
  breto just installed."
  [ctx command args]
  (if-not (installs-registries command)
    (registries-first ctx command args)
    (let [ctx (registries-first (continuing ctx command) command args)
          results (commands/install-breto ctx command args)
          breto (last (filter #(= "breto" (:package %)) results))
          ctx (update ctx :registry-results #(into (vec %) results))]
      (if (and breto (takeover/due? ctx breto) (work-left? command args))
        (with-takeover ctx command breto)
        ctx))))

(defn- handed-over
  "Lets the breto :takeover names finish `command`, with the store lock free.
  Returns {:exit code} when it took the run over, its report, :finished hook
  and lock file included. Otherwise nothing further is installed, and the run
  ends here as a failed one, with its exit code."
  [{:keys [config registry registry-results running takeover argv hook-session] :as ctx} command]
  (let [{:keys [version id]} takeover
        program (commands/breto-file config registry version)
        {:keys [taken? exit] :as outcome} (takeover/hand-over! program argv id)]
    (if taken?
      (do (hooks/forget! hook-session)
          {:exit exit})
      (let [previous {:version running :file (commands/breto-file config registry running)}
            failed (commands/takeover-failed! ctx command (merge (select-keys outcome [:exit :error])
                                                                 {:command command :version version
                                                                  :program program :previous previous}))]
        (store/with-store-lock config announce-wait #(record-lock! ctx command))
        (batch/finish! command (into (vec registry-results) failed))))))

(defn- locked
  "Runs `f` with `ctx` under the store lock when `command` changes the store,
  after installing what comes before its packages, and records the lock file
  afterwards. When breto was replaced on the way, the new one finishes the
  run instead, started after the lock is released, since it takes the lock
  itself. Returns the exit code, as {:exit code} when another process
  finished the run."
  [ctx command args f]
  (if (changes-store command)
    (let [{:keys [code handover]} (store/with-store-lock (:config ctx) announce-wait
                                    #(let [ctx (prepared ctx command args)]
                                       (if (:takeover ctx)
                                         {:handover ctx}
                                         (let [code (f ctx)]
                                           (record-lock! ctx command)
                                           {:code code}))))]
      (if handover (handed-over handover command) code))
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
  "Saves the run of `command` this process recorded as finished when the
  command returned while its report still says it is running. Progress is
  recorded after every package, and a command that ends without a final report of its own, such as lock or
  the registry installs of env, would otherwise stay running for good."
  [command]
  (try
    (report/settle! command)
    (catch Exception e
      (binding [*out* *err*]
        (println (str "[WARN] could not save the report to " (report/state-path) ": " (ex-message e)))))))

(defn run-command
  "Runs `command`, the breto.commands function `f`, with `args` and the
  parsed `opts`, and returns its exit code. `overrides` replace parts of the
  context, which is how tests swap the network and the display."
  [command f args opts overrides]
  (recording-aborts command
   #(let [{:keys [config] :as ctx} (context opts)
          ctx (merge ctx
                     ;; read before anything is installed, see takeover/executable
                     (when (installs-registries command)
                       {:running (takeover/running-version config (takeover/executable))})
                     overrides)
          session (commands/hook-session ctx command)]
      ;; every batch of the command, the registry installs before it
      ;; included, keeps its results in the session; :finished runs once
      ;; over all of them, also when the command stops with an exception
      ;; after a batch, so a failure that batch reported still notifies
      (try
        (let [ctx (with-registry (assoc ctx :hook-session session) command args)
              chosen? (and (= "install" command) (empty? args))
              args (if chosen? (commands/install-args ctx args) args)]
          (if (and chosen? (empty? args))
            (do (println "Nothing chosen.") 0)
            (let [code (locked (assoc ctx :chosen? chosen?) command args (fn [ctx] (f ctx args)))]
              ;; the report belongs to the process that finished the run
              (if (map? code)
                (:exit code)
                (do (settle! command) code)))))
        (finally
          (hooks/finished! session))))))
