;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.commands
  "The commands. Each takes a context and its arguments and returns the exit
  code. The context holds :config, :registry, :opts, :config-path, the
  network :io, a :reporter making the progress callback for a command, and
  :sleep-second!, so a test can run any command without network or waits."
  (:refer-clojure :exclude [update])
  (:require [babashka.fs :as fs]
            [breto.archive :as archive]
            [breto.batch :as batch]
            [breto.check :as check]
            [breto.checksum :as checksum]
            [breto.doctor :as doctor]
            [breto.draft :as draft]
            [breto.edn-text :as edn-text]
            [breto.env :as env]
            [breto.fs-failure :as fs-failure]
            [breto.github :as github]
            [breto.hooks :as hooks]
            [breto.inputs :as inputs]
            [breto.install :as install]
            [breto.lockfile :as lockfile]
            [breto.package :as package]
            [breto.platform :as platform]
            [breto.proc :as proc]
            [breto.progress :as progress]
            [breto.profile :as profile]
            [breto.project :as project]
            [breto.projects :as projects]
            [breto.groups :as groups]
            [breto.registry :as registry]
            [breto.released :as released]
            [breto.report :as report]
            [breto.run :as run]
            [breto.sealed :as sealed]
            [breto.search :as search]
            [breto.secrets :as secrets]
            [breto.signature :as signature]
            [breto.smoke :as smoke]
            [breto.source :as source]
            [breto.store :as store]
            [breto.template :as template]
            [breto.trust :as trust]
            [briko.paths :as paths]
            [briko.shell :as shell]
            [briko.text :as text]
            [briko.version :as version]
            [clojure.pprint :as pprint]
            [clojure.string :as str]))

(defn- unsupported
  "The package of `spec` when `registry` knows it and it has no release for
  the platform it was loaded for."
  [registry spec]
  (let [pkg (get registry (first (batch/split-spec spec)))]
    (when (:unsupported pkg) pkg)))

(defn- skip-message [pkg]
  (str (:name pkg) " has no release for " (:platform pkg) ", so it is skipped; it has releases for "
       (str/join ", " (:supported pkg))))

(defn- supported-only
  "`specs` without the packages that have no release for this platform, each
  of those reported on stderr."
  [registry specs]
  (let [skipped (keep #(unsupported registry %) specs)]
    (binding [*out* *err*] (run! #(println (str "[WARN] " (skip-message %))) skipped))
    (remove #(unsupported registry %) specs)))

(defn- targets
  "The packages a command acts on: the named ones, groups expanded, else the
  configured ones. A package a group or the config brings in that has no
  release for this platform is skipped with a warning; one named on its own
  is kept, so the command reports why it cannot install it."
  [{:keys [config groups registry]} args]
  (if (seq args)
    (vec (mapcat #(if (str/starts-with? % "@") (supported-only registry (groups/expand groups [%])) [%]) args))
    (vec (supported-only registry (:packages config)))))

(defn- tracker
  "The progress callback for `command`: the live display and the recorder."
  [{:keys [reporter]} command]
  (batch/broadcast (reporter command) (batch/recorder command)))

(defn- hook-deps
  "What hooks need to run, or nil without a hook runner in the io."
  [{:keys [io]}]
  (when-let [run-hook (:run-hook io)]
    {:run-hook run-hook
     :warn #(progress/warning *err* nil %)
     :os (System/getProperty "os.name")
     :which #(some-> (fs/which %) str)}))

(defn hook-session
  "The hooks of one run of `command`, kept in the context under
  :hook-session; nil without a hook runner in the io. The runner makes one per
  command and runs its :finished hook once the command ends, so a command
  that installs in several batches notifies once."
  [{:keys [config] :as ctx} command]
  (hooks/session config command (hook-deps ctx)))

(defn- hook-listener
  "Runs the per-package hooks of the run on the events of one batch under
  `command`; without a hook session in the context, none."
  [{:keys [hook-session]} command]
  (hooks/listener hook-session command))

(defn locked!
  "Runs the :locked hook after `command` rewrote the lock file at `path`."
  [{:keys [config] :as ctx} command path]
  (when-let [deps (hook-deps ctx)]
    (hooks/locked! config command path deps)))

(def ^:private project-commands
  "Commands that install what a project needs while somebody waits for it, so
  :delay does not apply to them."
  #{"env" "run"})

(defn- pacer
  "Paces a batch under `command` so that :delay follows only packages that
  received download bytes; a package found up to date, or a download refused
  outright, costs one small request."
  [{:keys [config opts io sleep-second!]} command progress transferred]
  (fn [f]
    (batch/paced (or (:delay opts) (when-not (project-commands command) (:delay config)) 0)
                 #(pos? (first (reset-vals! transferred 0)))
                 (:upstream-wait io (constantly 0))
                 (batch/counting-down progress sleep-second!)
                 f)))

(defn- installed-result [name {:keys [version installed? verified? signed? bootstrap? hash-recorded? pending warnings]}]
  (cond-> {:package name :version version :status (if installed? :installed :current)}
    (and installed? (not verified?)) (assoc :unverified true)
    signed? (assoc :signed true)
    bootstrap? (assoc :signature-bootstrap true)
    hash-recorded? (assoc :hash-recorded hash-recorded?)
    pending (assoc :pending pending)
    (seq warnings) (assoc :warnings warnings)))

(def builders
  "The packages whose commands build the packages of a :go, :pypi, :npm,
  :cargo, :ghcup, :coursier or :texlive source; see `tool-command`."
  #{"go" "uv" "node" "rustup" "ghcup" "coursier" "relocatable-perl"})

(def install-tools
  "The packages an install may need beside those it installs: the
  `builders`, and cosign, which `install-registries` installs first on a
  host without one."
  (conj builders "cosign"))

(defn- tools-first
  "`specs` with the packages that provide cosign, go, uv, node, rustup,
  ghcup, coursier or perl moved to the front, so that on a fresh host those
  are installed before they are needed to check the signatures of the others
  or to build them."
  [registry specs]
  (let [provides? #(let [[name] (batch/split-spec %)]
                     (or (builders name) (some-> (get registry name) signature/provides-cosign?)))]
    (concat (filter provides? specs) (remove provides? specs))))

(defn- installed-version
  "The installed version of `pkg` to run when nothing pins one: the active
  version, else the most recently installed one. A revoked version counts as
  not installed."
  [config pkg]
  (let [usable #(when-not (package/revocation pkg %) %)]
    (or (usable (store/current-version config (:name pkg)))
        (some usable (map :version (store/versions config (:name pkg)))))))

(defn tool-command
  "The command `command` of the package `name`, by default the command of the
  same name, which builds the packages of a :go, :pypi, :npm, :cargo, :ghcup, :coursier or :texlive source: that of
  the version `pins` names for it when that is installed and not revoked,
  else of `installed-version`."
  ([config registry pins name] (tool-command config registry pins name name))
  ([config registry pins name command]
   (when-let [pkg (get registry name)]
     (when-let [version (or (let [pinned (get pins name)]
                              (when (and pinned (not (package/revocation pkg pinned))
                                         (fs/directory? (store/version-dir config name pinned)))
                                pinned))
                            (installed-version config pkg))]
       (get (install/bin-targets config pkg version) command)))))

(defn- tool-pins
  "The version `specs` pin for each package, the newest where they pin
  several, so that a build uses the go, uv or node that the group or project
  next to it names."
  [specs]
  (reduce (fn [pins spec]
            (let [[name pinned] (batch/split-spec spec)]
              (if (and pinned (or (nil? (pins name)) (version/older? (pins name) pinned)))
                (assoc pins name pinned)
                pins)))
          {} specs))

(defn- lock-options
  "install! options checking `pkg` at `version` against the lock files of
  the registry directories, when one of them lists it for its platform."
  [locks pkg version]
  (when-let [hashes (and version (lockfile/hashes (get locks (str (:name pkg) "@" version)) pkg))]
    (lockfile/expectations hashes)))

(defn- install-results
  "Runs `install-one` (name, version -> install! options) over `specs` with
  progress and pacing under `command`, returning a result per spec. A package
  built by another one uses the version of the builder that `context`, the
  specs it is installed for and `specs` by default, pins."
  ([ctx command specs install-one] (install-results ctx command specs install-one specs))
  ([{:keys [config registry locks io] :as ctx} command specs install-one context]
   (let [pins (tool-pins context)
         tool (partial tool-command config registry pins)
         progress (batch/broadcast (tracker ctx command) (hook-listener ctx command))
         transferred (atom 0)
         io (batch/tracked-io io progress transferred)]
     (batch/run-batch io (vec (tools-first registry specs))
                      ((pacer ctx command progress transferred)
                       (fn [spec]
                         (let [[name version] (batch/split-spec spec)
                               pkg (registry/lookup registry name)
                               options (install-one name version)
                               locked (lock-options locks pkg (or (:version options) version))
                               unlocked? (and (::pinned options) (seq locks) (nil? locked))
                               _ (when (and unlocked? (:require-locked config))
                                   (throw (ex-info (str name " " version " is in no lock file of the registry directories, and :require-locked is set")
                                                   {:breto/problem :not-locked :package name :version version})))
                               ;; the kind describes the hash beside it, so it goes with a hash the options replace
                               locked (cond-> locked (:expect-sha256 options) (dissoc :hash-kind))
                               options (cond-> (into (or locked {}) (remove (comp nil? val)) (dissoc options ::pinned))
                                         (= :go (package/source-kind pkg)) (assoc :go (tool "go"))
                                         (= :pypi (package/source-kind pkg)) (assoc :uv (tool "uv"))
                                         (= :npm (package/source-kind pkg)) (assoc :npm (tool "node" "npm"))
                                         (= :cargo (package/source-kind pkg)) (assoc :cargo (tool "rustup" "cargo"))
                                         (= :ghcup (package/source-kind pkg)) (assoc :ghcup (tool "ghcup"))
                                         (= :coursier (package/source-kind pkg)) (assoc :coursier (tool "coursier" "cs"))
                                         (= :texlive (package/source-kind pkg)) (assoc :perl (tool "relocatable-perl" "perl")))
                               result (installed-result name (install/install! config io pkg options))
                               warnings (cond-> []
                                          (package/superseded-warning pkg) (conj (package/superseded-warning pkg))
                                          unlocked? (conj (str version " is in no lock file of the registry directories, so only upstream verified it")))]
                           (cond-> result
                             (seq warnings) (clojure.core/update :warnings (fnil into []) warnings)))))
                      progress))))

(defn- installing
  "install-results with a printed and saved report under `command`."
  ([ctx command specs install-one] (installing ctx command specs install-one specs))
  ([ctx command specs install-one context]
   (batch/finish! command (install-results ctx command specs install-one context))))

(defn- locked
  "install! options for `name` from the lock file, when --locked asks for it."
  [{:keys [config opts registry]} name]
  (when (:locked opts)
    (when-not (:lockfile config)
      (throw (ex-info "--locked needs :lockfile in the config"
                      {:breto/problem :no-lockfile :path nil})))
    (let [entry (lockfile/locked-entry (:lockfile config) name)]
      (assoc (lockfile/expectations (lockfile/hashes entry (get registry name))) :version (:version entry)))))

(defn- which [io]
  (or (:which io) #(some-> (fs/which %) str)))

(defn choose
  "The packages to install, chosen in a fuzzy finder over every definition,
  or without one through a numbered prompt. --query starts with a search."
  [{:keys [config registry io opts]}]
  (when-not (:interactive? io)
    (throw (ex-info "install needs a package; run it in a terminal to choose from the registries"
                    {:breto/problem :usage})))
  (if-let [finder (search/finder config (which io))]
    (let [{:keys [exit out]} ((:pick io) (search/finder-command config finder (:query opts))
                                         (str (str/join "\n" (map search/row (search/matches registry []))) "\n"))]
      (if (= 0 exit) (search/selected out) []))
    (or (search/prompt! registry (:ask io) (:query opts)) [])))

(defn install-args
  "The arguments of install: the named packages, else the chosen ones."
  [ctx args]
  (if (seq args) args (choose ctx)))

(defn- unconfigured-hint [{:keys [config groups]} args]
  (let [configured (set (:packages config))
        names (remove configured (map (comp first batch/split-spec) (groups/expand groups args)))]
    (when (seq names)
      (println)
      (println (str "Not in :packages, so breto update leaves "
                    (if (= 1 (count names)) "it" "them") " alone"
                    (when (:prune config) " and breto gc uninstalls them")
                    "; add " (str/join " " (map pr-str names)) " to keep them.")))))

(defn install
  "Installs the named packages. The results of the published registries
  installed for this run lead the report, so a registry that failed is
  reported even when the packages asked for come from elsewhere."
  [{:keys [opts chosen? registry-results] :as ctx} args]
  (let [results (install-results ctx "install" (targets ctx args)
                                 (fn [name version]
                                   (merge {:version version :verify? (:verify opts true)} (locked ctx name))))
        code (batch/finish! "install" (into (vec registry-results) results))]
    (when chosen? (unconfigured-hint ctx args))
    code))

(defn test-packages
  "Installs the named packages, or the configured ones, like install and
  runs the :tests of each installed version. A package without a release
  for this platform is skipped with a warning, so one list of packages
  serves a runner of every platform. A package that failed to install keeps
  its failure; one whose test fails reports that test."
  [{:keys [config registry opts io registry-results] :as ctx} args]
  (let [installed (install-results ctx "test" (vec (supported-only registry (targets ctx args)))
                                   (fn [name version] {:version version :verify? (:verify opts true)}))
        run (or (:run-hook io) proc/run-bounded)
        results (mapv (fn [{:keys [package version status] :as result}]
                        (if (#{:installed :current} status)
                          (try {:package package :version version :status :tested
                                :tests (smoke/run-tests config (registry/lookup registry package) version run)}
                               (catch Exception e (batch/failure io package version e)))
                          result))
                      installed)]
    (batch/finish! "test" (into (vec registry-results) results))))

(defn search
  "The definitions whose name, description or source contains every term."
  [{:keys [registry]} terms]
  (let [found (search/matches registry terms)]
    (if (seq found)
      (run! #(println (search/row %)) found)
      (println (str "No package matches " (str/join " " terms) ".")))
    0))

(defn- with-store-lock
  "Runs `f` under the store lock. Waits for another run holding it, or with
  --no-wait gives up at once."
  [{:keys [config opts]} f]
  (store/with-store-lock config
    (fn [pid]
      (if (false? (:wait opts))
        (throw (ex-info (str "another breto run (process " pid ") is changing the store")
                        {:breto/problem :store-busy :pid pid}))
        (binding [*out* *err*]
          (println (str "waiting for another breto run (process " pid ") to finish with the store")))))
    f))

(defn- package-commands
  "The :commands of the packages `specs` name."
  [registry specs]
  (into {} (mapcat #(:commands (registry/lookup registry (first (batch/split-spec %))))) specs))

(defn- project
  "The project of `dir`: its packages with groups expanded, its variables and
  commands, and the files they come from; see breto.project. The project's
  own commands and those of its groups win over those of its packages. A package
  without a release for this platform is left out with a warning, so the
  project's other tools still work there."
  [groups registry dir]
  (let [proj (project/load-project groups dir proc/ignored-by-git?)
        proj (assoc proj :inputs (inputs/loaded (inputs/of-project proj)))
        skipped (keep #(unsupported registry %) (:specs proj))
        specs (vec (remove (partial unsupported registry) (:specs proj)))]
    (-> proj
        (assoc :specs specs)
        (clojure.core/update :commands #(merge (package-commands registry specs) %))
        (clojure.core/update :warnings into (map skip-message skipped)))))

(defn- project-version
  "The version of `pkg` a project spec runs: the one it pins, else
  `installed-version`. A pinned version that is revoked gives nil, so the
  project installs it and that install refuses it."
  [config pkg pinned]
  (if pinned
    (when-not (package/revocation pkg pinned) pinned)
    (installed-version config pkg)))

(defn- project-targets
  "[spec bin-targets] for each spec of `project`, bin-targets nil for a
  version that is not installed or is revoked."
  [config registry {:keys [specs]}]
  (for [spec specs
        :let [[name version] (batch/split-spec spec)
              pkg (registry/lookup registry name)
              version (project-version config pkg version)]]
    [spec (when version (install/bin-targets config pkg version))]))

(defn- project-environment
  "{:homes :vars} of `project`: the version directory of each package whose
  definition has :env, and the variables those definitions set, rendered
  with {install-dir} as the project's stable link to that directory and
  {install-dirs} as the directory of all those links; {home} and {homes} are
  the deprecated names of the two. Two packages setting one variable to
  different values is an error, since only one value can win, unless the
  project's own :env sets it."
  [config registry {:keys [dir specs] :as project}]
  (let [entries (for [spec specs
                      :let [[name version] (batch/split-spec spec)
                            pkg (registry/lookup registry name)]
                      :when (seq (:env pkg))
                      :let [version (project-version config pkg version)]
                      :when version
                      :let [pkg (package/at pkg version)
                            vars (assoc (package/template-vars pkg {:tag (package/tag-of-version pkg version) :version version})
                                        :install-dir (str (env/home config dir name))
                                        :install-dirs (str (fs/parent (env/home config dir name))))
                            vars (assoc vars :home (:install-dir vars) :homes (:install-dirs vars))]]
                  {:name name
                   :home (str (store/version-dir config name version))
                   :vars (update-vals (:env pkg) #(template/render % vars))})]
    (doseq [[k owners] (group-by first (for [{:keys [name vars]} entries, [k v] vars] [k name v]))
            :when (not (contains? (:env project) k))
            :when (< 1 (count (distinct (map #(nth % 2) owners))))]
      (throw (ex-info (str "the project's packages " (str/join " and " (map second owners)) " all set " k)
                      {:breto/problem :env-conflict :variable k :packages (mapv second owners)})))
    {:homes (into {} (map (juxt :name :home)) entries)
     :vars (into {} (mapcat :vars) entries)}))

(defn- profiles
  "The profiles of the configuration with those of the project `proj` over
  them."
  [{:keys [config config-path]} proj]
  (when-let [ps (seq (profile/problems (:profiles config {})))]
    (throw (ex-info (str config-path ": " (str/join "; " ps))
                    {:breto/problem :invalid-profiles :file config-path :problems (vec ps)})))
  (profile/merge-profiles (:profiles config) (:profiles proj)))

(defn- selected-profiles
  "{:vars :warnings} of `proj`: the variables of the options selected for it
  that are still defined, rendered like the project's :env, with
  BRETO_PROFILES naming the selection for a prompt to show, and a warning
  for each selected option no file defines any more."
  [{:keys [config] :as ctx} proj template]
  (let [defined (profiles ctx proj)
        {:keys [selected warnings]} (profile/active defined (profile/read-selection (env/selection-path config (:dir proj))))
        vars (run/render-env (profile/variables defined selected) template)]
    {:vars (cond-> vars (seq selected) (assoc "BRETO_PROFILES" (profile/label selected)))
     :warnings warnings}))

(defn- project-setup
  "{:links :homes :vars :warnings} of `proj`: what its bin directory links,
  the commands of its packages and wrappers running its own commands, the
  version directories its homes link to, and the variables it sets, those
  of its packages under its own and those of its selected profiles over
  both. A project command named like a command of one of its packages is an
  error, since the wrapper would shadow it."
  [{:keys [config registry] :as ctx} proj]
  (let [dir (:dir proj)
        package-links (into {} (mapcat second (project-targets config registry proj)))
        {:keys [homes vars]} (project-environment config registry proj)
        clashes (sort (filter package-links (keys (:commands proj))))
        _ (when (seq clashes)
            (throw (ex-info (str "the project's commands " (str/join ", " clashes) " have the names of commands its packages link")
                            {:breto/problem :invalid-project :file (first (:files proj))
                             :problems [(str "rename the commands " (str/join ", " clashes))]})))
        _ (when-let [on-enter (:on-enter proj)]
            (when-not (get-in proj [:commands on-enter])
              (throw (ex-info (str ":on-enter names " on-enter ", which is none of the project's commands")
                              {:breto/problem :invalid-project :file (first (:files proj))
                               :problems [(str ":on-enter names the unknown command " on-enter)]}))))
        template (run/template-vars dir (env/bin-dir config dir) (env/homes-dir config dir) (platform/current config))
        selection (selected-profiles ctx proj template)
        commands (env/write-commands! config dir (into {} (for [name (keys (:commands proj))]
                                                           [name (run/wrapper dir name)])))
        stale (inputs/stale-test (inputs/of-project proj) (inputs/stamp-path config dir))
        targets (env/link-targets! config dir package-links)
        wrapped (into {} (filter (fn [[name target]] (and (not= name "breto") (run/program? target)))) targets)
        tools (env/write-tools! config dir (into {} (for [[name target] wrapped]
                                                      [name (run/tool-wrapper dir name target stale)])))]
    {:links (merge (apply dissoc targets (keys wrapped)) tools commands)
     :homes homes
     :vars (merge vars (run/render-env (:env proj) template) (:vars selection))
     :warnings (:warnings selection)}))

(defn- link-project!
  "Links the bin directory of `proj` and stamps its environment with the
  project files it was linked from, holding the environment's lock, so a run
  linking the same project at the same time waits instead of removing what
  this one writes. A file operation that fails names the file and the cause.
  Returns {:bin :vars :warnings}."
  [{:keys [config] :as ctx} proj]
  (let [dir (:dir proj)]
    (try
      (env/with-lock config dir
        (fn []
          (let [{:keys [links homes vars warnings]} (project-setup ctx proj)
                bin (env/link! config dir links homes)]
            (inputs/stamp! config dir (:inputs proj))
            {:bin bin :vars vars :warnings warnings})))
      (catch Exception e
        (if-let [what (fs-failure/describe e)]
          (throw (ex-info (str "could not link the environment of " dir ": " what)
                          {:breto/problem :env-unwritable :project (str dir)
                           :env (str (env/env-dir config dir))}
                          e))
          (throw e))))))

(defn- project-install
  "install! options for a version a project needs: installed beside the
  active one, not in its place, and expected in a registry lock file when it
  is pinned."
  [opts]
  (fn [_ version] (cond-> {:version version :activate? false :verify? (:verify opts true)}
                    version (assoc ::pinned true))))

(defn- installing-for
  "Installs `specs`, versions `proj` needs, reporting on stderr; 0 when there
  are none."
  [{:keys [opts] :as ctx} command proj specs]
  (if (seq specs)
    (binding [*out* *err*]
      (installing ctx command (vec specs) (project-install opts) (:specs proj)))
    0))

(defn- env-missing! [dir specs]
  (throw (ex-info (str "the project needs " (str/join ", " specs) ", which " (if (= 1 (count specs)) "is" "are") " not installed")
                  {:breto/problem :env-missing :missing (vec specs) :project dir})))

(defn- recording-project!
  "Records the project `proj`, which its environment does not name yet, and
  installs what `missing`, a function of the store, gives, all under the
  store lock: gc and sync hold that lock for their whole run, so they either
  finish before the record or count what the project files declare, and
  remove nothing this run installs or finds installed before linking it. The
  lock order is store, then environment. --no-install and --no-wait never
  wait for the store lock: while another run holds it the record is written
  without it. With --no-install a package missing by then is a problem, as
  one missing from the start is."
  [{:keys [config opts] :as ctx} command proj missing]
  (let [dir (:dir proj)
        install? (not (false? (:install opts)))
        record! #(env/with-lock config dir (fn [] (env/record! config dir)))
        still-missing #(let [specs (missing)]
                         (when (and specs (not install?)) (env-missing! dir specs))
                         specs)
        settle! #(installing-for ctx command proj (still-missing))]
    (if (and install? (not (false? (:wait opts))))
      (with-store-lock ctx #(do (record!) (settle!)))
      (let [result (try (store/with-store-lock config
                          (fn [_] (throw (ex-info "the store is busy" {::store-busy true})))
                          #(do (record!) (settle!)))
                        (catch clojure.lang.ExceptionInfo e
                          (if (::store-busy (ex-data e)) ::store-busy (throw e))))]
        (cond (not= ::store-busy result) result
              (do (record!) (still-missing)) (with-store-lock ctx settle!)
              :else 0)))))

(defn- prepared-project!
  "The project at or above --dir with its bin directory linked: the project
  with :bin, :vars and :code 0, after installing the versions it needs that
  are missing unless --no-install, or with the failing :code of that install.
  Warnings about the project files go to stderr. With `verdict`, a function
  of the project directory giving the user's decision about its files, the
  decision is taken again once the files are loaded: anything but :allowed
  gives {:dir :verdict} and nothing is installed or linked, so a file
  rewritten after an earlier check never takes effect unallowed."
  ([ctx command] (prepared-project! ctx command nil))
  ([{:keys [config registry groups opts] :as ctx} command verdict]
   (let [start (or (:dir opts) ".")
         dir (or (project/find-dir start)
                 (throw (ex-info (str "no " project/file-name " or " project/local-file-name " in "
                                      (fs/absolutize start) " or above it")
                                 {:breto/problem :no-project :dir (str (fs/absolutize start))})))
         {:keys [warnings] :as proj} (project groups registry dir)
         decided (if verdict (verdict dir) :allowed)]
     (if (not= :allowed decided)
       {:dir dir :verdict decided}
       (let [_ (binding [*out* *err*] (run! #(println (str "[WARN] " %)) warnings))
             missing #(seq (for [[spec targets] (project-targets config registry proj)
                                 :when (nil? targets)]
                             spec))
             missing-now (missing)
             _ (when (and missing-now (false? (:install opts)))
                 (env-missing! dir missing-now))
             code (cond (not (env/recorded? config dir)) (recording-project! ctx command proj missing)
                        missing-now (with-store-lock ctx #(installing-for ctx command proj missing-now))
                        :else 0)]
         (if (pos? code)
           (assoc proj :code code)
           (let [{:keys [vars bin warnings]} (link-project! ctx proj)]
             (binding [*out* *err*] (run! #(println (str "[WARN] " %)) warnings))
             (assoc proj :code 0 :vars vars :bin bin))))))))

(defn- declared-links
  "Command -> target for the active version of every package :packages
  declares, the commands the global bin directory links for them."
  [{:keys [config registry groups]}]
  (into {} (for [spec (groups/expand groups (:packages config))
                 :let [[name] (batch/split-spec spec)
                       pkg (get registry name)
                       version (store/current-version config name)]
                 :when (and pkg version)
                 [command target] (install/bin-targets config pkg version)]
             [command (str target)])))

(defn- path-for
  "The PATH `env` sets, with `bin` the project's bin directory or nil. With
  --only project it holds the project's bin directory and the system
  directories of PATH, so nothing the user installed elsewhere is found;
  --only declared adds the commands of the configuration's :packages."
  [{:keys [config opts] :as ctx} bin]
  (let [path (System/getenv "PATH")]
    (case (:only opts)
      nil (if bin (env/path-value config bin path) (env/path-outside config path))
      "project" (env/only-path config [bin] path)
      "declared" (env/only-path config [bin (env/declared-bin! config (declared-links ctx))] path))))

(declare entered-env)

(defn- trust-store
  "The store of the user's decisions about projects: :trust of the
  context, which tests replace, else the one in breto's state directory."
  [ctx]
  (or (:trust ctx) (trust/store)))

(defn env
  "Links the versions the nearest project files list into the project's bin
  directory, with wrappers for the project's commands, installing those that
  are missing without activating them, and prints the shell code that puts
  that directory in front of PATH and sets the project's variables.
  Everything else goes to stderr, so the output can be evaluated. --enter,
  which the shell hook passes on entering the project, also prints the
  menu of its commands and runs its :on-enter command. Only installing
  needs the store lock, so linking installed versions never waits for
  another run. Outside a project it installs nothing and prints the code
  that leaves the project a shell entered before. --only project and --only
  declared narrow PATH to what breto links; see `path-for`. A project whose
  files the user has not allowed with `allow` as they are now is left alone:
  one line on stderr says how to allow it, or nothing when the user denied
  it, and the code is :breto/not-allowed. --shell github, which a workflow
  runs on its own checkout, needs no allowance."
  [{:keys [config opts] :as ctx} _]
  (when-not (contains? #{nil "project" "declared"} (:only opts))
    (throw (ex-info (str "--only is project or declared, not " (:only opts)) {:breto/problem :usage})))
  (when (and (:only opts) (= "github" (:shell opts)))
    (throw (ex-info "--only sets PATH, which --shell github leaves to $GITHUB_PATH" {:breto/problem :usage})))
  (if-let [dir (project/find-dir (or (:dir opts) "."))]
    ;; --shell github writes $GITHUB_ENV for a workflow, which builds and runs
    ;; the checkout it sets up anyway, so the checkout needs no allowance
    (let [verdict (if (= "github" (:shell opts)) :allowed (trust/status (trust-store ctx) (:groups ctx) dir))]
      (if (not= :allowed verdict)
        (do (when-let [line (trust/refusal dir verdict)]
              (binding [*out* *err*] (println line)))
            :breto/not-allowed)
        (entered-env ctx (when-not (= "github" (:shell opts))
                           #(trust/status (trust-store ctx) (:groups ctx) %)))))
    (let [shell (case (:shell opts) "fish" :fish "github" :github :sh)
          code (env/leaving shell (path-for ctx nil))]
      (when-not (str/blank? code) (println code))
      0)))

(defn- quote-for
  "`s` as one word for `shell`, :fish or any POSIX shell."
  [shell s]
  (if (= :fish shell) (shell/quote-fish (str s)) (shell/quote-sh (str s))))

(defn- entered-env
  "What `env` prints for a project the user allowed, `verdict` taking the
  decision again on the files it loads; see `prepared-project!`."
  [{:keys [config opts] :as ctx} verdict]
  (let [{:keys [code dir files bin vars] :as proj} (prepared-project! ctx "env" verdict)]
      (cond
        (:verdict proj)
        (do (when-let [line (trust/refusal dir (:verdict proj))]
              (binding [*out* *err*] (println line)))
            :breto/not-allowed)

        (pos? code)
        code

        :else
        (let [shell (case (:shell opts) "fish" :fish "github" :github :sh)
              enter? (:enter opts)
              on-enter (when enter? (:on-enter proj))
              secret (secrets/secret-names vars)]
          (when (and enter? (:menu proj))
            (binding [*out* *err*] (run! println (run/menu proj))))
          (when (seq secret)
            (binding [*out* *err*] (println (secrets/notice secret))))
          (println (str (env/exports shell (path-for ctx bin) dir bin (conj files (str (env/selection-path config dir)))
                                     (secrets/without-secrets vars))
                        (when (and on-enter (not= :github shell))
                          (str "\n" "breto run --dir " (quote-for shell dir) " " (quote-for shell on-enter)
                               (when (= :fish shell) ";")))))
          0))))

(defn- choose-command
  "The project command chosen in the fuzzy finder, else through a numbered
  prompt, or nil."
  [{:keys [config io]} {:keys [commands] :as proj}]
  (let [names (sort (keys commands))]
    (when-not (:interactive? io)
      (throw (ex-info (str "run needs a command; the project has " (str/join ", " names))
                      {:breto/problem :usage})))
    (if-let [finder (search/finder config (which io))]
      (let [command (if (vector? (:finder config))
                      finder
                      (into finder ["--delimiter" "\t" "--with-nth" "1,2" "--prompt" "breto run> "]))
            {:keys [exit out]} ((:pick io) command (str (str/join "\n" (for [n names] (str n "\t" (get-in commands [n :description] ""))))
                                                       "\n"))]
        (when (= 0 exit) (first (search/selected out))))
      (do (run! println (rest (run/menu proj)))
          (let [answer (str/trim (or ((:ask io) "Command to run (blank to stop): ") ""))]
            (cond (str/blank? answer) nil
                  (re-matches #"\d+" answer) (get (vec names) (dec (parse-long answer)))
                  :else answer))))))

(defn run-command
  "Runs the project command named first in `args` with the rest of them,
  after the commands it depends on, in the project directory with the
  project's bin directory first on PATH and its variables set. Without a
  name, the command is chosen interactively. Commands with :limits run capped
  unless CI is set; without a user systemd manager they run uncapped with a
  warning. Returns the exit code of the first command that fails, else 0."
  [{:keys [config io] :as ctx} [name & args]]
  (let [{:keys [code dir bin vars commands] :as proj} (prepared-project! ctx "run")]
    (cond
      (pos? code) code
      (empty? commands) (throw (ex-info (str "the project " dir " defines no :commands")
                                        {:breto/problem :unknown-command :command name :known []}))
      :else
      (if-let [name (or name (choose-command ctx proj))]
        (let [platform (platform/current config)
              order (project/run-order proj name platform)
              limited (filter (comp :limits second) order)
              mode (when (seq limited)
                     (run/limits-mode (or (:getenv io) #(System/getenv %)) (which io)
                                      (or (:systemd-version io) run/systemd-version)))]
          (when (= :unavailable mode)
            (binding [*out* *err*]
              (println (str "[WARN] " (str/join ", " (map first limited))
                            " declare :limits, which need a user systemd manager and systemd-run "
                            run/scope-version " or newer;"
                            " running without them"))))
          (run/run-order! order
                          {:dir dir :env vars :args (vec args) :limits? (= :on mode)
                           :path (env/path-value config bin (System/getenv "PATH"))
                           :vars (run/template-vars dir bin (env/homes-dir config dir) platform)
                           :resolve-secret (secrets/resolver (or (:fetch-secret io) secrets/fetch)
                                                             (or (:getenv io) #(System/getenv %)))}
                          (or (:exec io) run/exec!)))
        0))))

(def ^:private none-row "-\tnothing: unset the variables of the profile")

(defn- option-row [option-name {:keys [description]} current]
  (str option-name "\t" (str/trim (str description (when (= option-name current) " (selected)")))))

(defn- choose-option
  "The option of the profile `profile-name` chosen in the fuzzy finder, else
  through a numbered prompt: the name typed or chosen, ::none for nothing,
  or nil to keep `current`."
  [{:keys [config io]} profile-name options current]
  (let [names (sort (keys options))]
    (if-let [finder (search/finder config (which io))]
      (let [command (if (vector? (:finder config))
                      finder
                      (into finder ["--delimiter" "\t" "--with-nth" "1,2"
                                    "--prompt" (str "breto profile " profile-name "> ")
                                    "--header" (str profile-name ": " (or current "nothing selected"))]))
            rows (cons none-row (for [n names] (option-row n (get options n) current)))
            {:keys [exit out]} ((:pick io) command (str (str/join "\n" rows) "\n"))
            chosen (when (= 0 exit) (first (search/selected out)))]
        (cond (nil? chosen) nil (= "-" chosen) ::none :else chosen))
      (do (println (str "Options of " profile-name ":"))
          (println "  0) nothing")
          (doseq [[i n] (map-indexed vector names)]
            (println (str (format "%3d) " (inc i)) n
                          (when-let [d (:description (get options n))] (str " - " d))
                          (when (= n current) " (selected)"))))
          (let [answer (str/trim (or ((:ask io) (str "Option of " profile-name " (blank keeps " (or current "nothing") "): ")) ""))]
            (cond (str/blank? answer) nil
                  (= "0" answer) ::none
                  (re-matches #"\d+" answer) (get (vec names) (dec (parse-long answer)) answer)
                  :else answer))))))

(defn- unknown-option [profile-name option-name options]
  (ex-info (str "the profile " profile-name " has no option " option-name)
           {:breto/problem :unknown-profile :profile profile-name :option option-name
            :known (sort (keys options))}))

(defn- confirmed?
  "Whether the option may be selected: it does not ask for confirmation,
  --yes is given, or the answer to the question is yes."
  [{:keys [io opts]} profile-name option-name option]
  (cond
    (not (:confirm option)) true
    (:yes opts) true
    (:interactive? io) (contains? #{"y" "yes"} (str/lower-case (str/trim (or ((:ask io) (str "Select " option-name " of profile " profile-name "? [y/N] ")) ""))))
    :else (throw (ex-info (str "the option " option-name " of profile " profile-name
                               " asks for confirmation; pass --yes to select it without a terminal")
                          {:breto/problem :usage}))))

(defn- listing
  "The profiles of `defined` with their options, the selected one marked."
  [defined selected]
  (str/join "; " (for [[p options] (sort-by key defined)]
                   (str p " (" (str/join ", " (for [o (sort (keys options))] (if (= o (get selected p)) (str o "*") o))) ")"))))

(defn select-profile
  "Selects the options of the profiles of the project at or above --dir:
  OPTION of PROFILE when both are named, else chosen in fzf or sk, or a
  numbered prompt, for PROFILE or for every profile in turn. --clear
  deselects PROFILE, or every profile. An option with :confirm true asks
  first, unless --yes is given. The selection is refused when two of its
  options set one variable differently. It prints the selection, which
  breto env and breto run apply; the shell hook does so at the next prompt,
  since the selection file is among BRETO_ENV_FILES."
  [{:keys [config groups opts io] :as ctx} [profile-name option-name & more]]
  (let [start (or (:dir opts) ".")
        dir (or (project/find-dir start)
                (throw (ex-info (str "no " project/file-name " or " project/local-file-name " in "
                                     (fs/absolutize start) " or above it")
                                {:breto/problem :no-project :dir (str (fs/absolutize start))})))
        defined (profiles ctx (project/load-project groups dir proc/ignored-by-git?))
        path (env/selection-path config dir)
        current (if (and (:clear opts) (nil? profile-name))
                  {}
                  (:selected (profile/active defined (profile/read-selection path))))
        options-of (fn [p] (or (get defined p)
                               (throw (ex-info (str "no profile " p " in the project or the configuration")
                                               {:breto/problem :unknown-profile :profile p :known (sort (keys defined))}))))]
    (when (empty? defined)
      (throw (ex-info (str "neither the project " dir " nor the configuration defines :profiles")
                      {:breto/problem :unknown-profile :known []})))
    (when (or (seq more) (and (:clear opts) option-name))
      (throw (ex-info "profile takes PROFILE OPTION, PROFILE or nothing, and --clear at most PROFILE"
                      {:breto/problem :usage})))
    (when profile-name (options-of profile-name))
    (when (and option-name (not (get-in defined [profile-name option-name])))
      (throw (unknown-option profile-name option-name (get defined profile-name))))
    (when-not (or (:clear opts) option-name (:interactive? io))
      (throw (ex-info (str "profile needs PROFILE OPTION outside a terminal; the profiles are " (listing defined current))
                      {:breto/problem :usage})))
    (let [select (fn [selection p o]
                   (if (confirmed? ctx p o (get-in defined [p o])) (assoc selection p o) selection))
          selection (cond
                      (:clear opts) (if profile-name (dissoc current profile-name) {})
                      option-name (select current profile-name option-name)
                      :else (reduce (fn [selection p]
                                      (let [options (options-of p)
                                            choice (choose-option ctx p options (get selection p))]
                                        (cond (nil? choice) selection
                                              (= ::none choice) (dissoc selection p)
                                              (get options choice) (select selection p choice)
                                              :else (throw (unknown-option p choice options)))))
                                    current
                                    (if profile-name [profile-name] (sort (keys defined)))))]
      (profile/variables defined selection)
      (profile/write-selection! path selection)
      (if (seq selection)
        (run! println (for [[p o] (sort selection)] (str p "=" o)))
        (println "No profile selected."))
      (when (not= dir ((or (:getenv io) #(System/getenv %)) "BRETO_PROJECT"))
        (binding [*out* *err*]
          (println "Run eval \"$(breto env)\" to set the variables in this shell; the shell hook does so at its next prompt.")))
      0)))

(defn exec-tool
  "Runs the command `name` of the project's packages with `args` in the current
  directory, for the script linked into the project's bin directory when a file
  deciding the project's versions looks changed. Content that did not change
  only renews the stamp, unless the project pins a revoked version; anything
  else installs what is missing and links the project again. Returns the exit
  code of the command."
  [{:keys [config registry groups opts io] :as ctx} [name & args]]
  (let [start (or (:dir opts) ".")
        dir (project/find-dir start)
        proj (when dir (project groups registry dir))
        current (when dir (inputs/of-project proj))
        revoked? (some #(let [[package version] (batch/split-spec %)]
                          (package/revocation (get registry package) version))
                       (:specs proj))
        code (cond
               (nil? dir) 0
               (and (not revoked?)
                    (env/with-lock config dir
                      #(let [times (inputs/mtimes current)]
                         (when (and times (inputs/fresh? config dir current))
                           (inputs/touch! config dir current times)
                           true))))
               0
               (not (= :allowed (trust/status (trust-store ctx) groups dir)))
               (throw (ex-info (str "the project files of " dir " changed and are not allowed")
                               {:breto/problem :not-allowed :dir dir}))
               :else (let [{:keys [verdict code]} (prepared-project! ctx "exec" #(trust/status (trust-store ctx) groups %))]
                       (when verdict
                         (throw (ex-info (str "the project files of " dir " changed and are not allowed")
                                         {:breto/problem :not-allowed :dir dir})))
                       code))]
    (cond
      (nil? dir)
      (throw (ex-info (str "no " project/file-name " or " project/local-file-name " in "
                           (fs/absolutize start) " or above it")
                      {:breto/problem :no-project :dir (str (fs/absolutize start))}))
      (pos? code) code
      :else
      (let [entry (fs/path (env/bin-dir config dir) name)]
        (when-not (fs/exists? entry)
          (throw (ex-info (str "the project " dir " no longer links the command " name)
                          {:breto/problem :unknown-command :command name
                           :known (sort (map (comp str fs/file-name) (fs/list-dir (env/bin-dir config dir))))})))
        ((or (:exec io) run/exec!) {:command (into [(str entry)] args)
                                    :env {"BRETO_LINKED" "1"}
                                    :dir (fs/cwd)})))))

(defn- refresh-projects
  "Installs the versions the projects with an environment need and links
  each project's bin directory again, so a version a shared group moved to
  reaches every project, its open shells included. A project whose file no
  longer loads keeps its links and is reported. Returns the install results."
  [{:keys [config registry groups opts] :as ctx} command]
  (let [projects (for [environment (env/projects config)
                       :let [dir (:project environment)]]
                   (try (project groups registry dir)
                        (catch Exception e {:dir dir :problem (ex-message e)})))
        projects (doall projects)
        missing (distinct (for [p projects
                                :when (not (:problem p))
                                [spec targets] (try (project-targets config registry p) (catch Exception _ []))
                                :when (and (nil? targets) (second (batch/split-spec spec)))]
                            spec))
        results (when (seq missing)
                  (install-results ctx command (vec missing) (project-install opts)
                                   (mapcat :specs (remove :problem projects))))]
    (doseq [p projects]
      (if (:problem p)
        (println (str "[WARN] project " (:dir p) " keeps its links: " (:problem p)))
        (try
          (let [targets (project-targets config registry p)]
            (if (every? second targets)
              (link-project! ctx p)
              (println (str "[WARN] project " (:dir p) " keeps its links: "
                            (str/join ", " (map first (remove second targets))) " not installed"))))
          (catch Exception e
            (println (str "[WARN] project " (:dir p) " keeps its links: " (ex-message e)))))))
    (vec results)))

(defn- done
  "The packages of `results`, which a command installed before the rest."
  [results]
  (set (map :package results)))

(defn install-registries
  "Installs the releases of the published registries `names`, under sync the
  version the lock file lists, else the pinned or latest one. A latest release
  older than the active one is passed over, since whoever marks a release
  latest could otherwise bring back the revocations and lock hashes of an old
  signed one. Their checksums are signed, so on a host without cosign the
  built-in cosign comes first. Returns the install results."
  [{:keys [config opts registry io registry-results] :as ctx} command names]
  (let [path (:lockfile config)
        entries (when (and (= "sync" command) path (fs/exists? path)) (:entries (lockfile/read-lock path)))
        cosign? (and (seq names) (get registry "cosign") (nil? (signature/locate config (which io)))
                     (not ((done registry-results) "cosign")))]
    (install-results ctx command (cond->> (vec names) cosign? (into ["cosign"]))
                     (fn [name _]
                       (if-let [entry (get entries name)]
                         (merge (dissoc (lockfile/expectations (lockfile/hashes entry (get registry name))) :exclude-newer)
                                {:version (:version entry) :verify? (:verify opts true)})
                         (merge {:version (get-in config [:pins name]) :verify? (:verify opts true)
                                 :at-least (store/current-version config name)}
                                (locked ctx name)))))))

(defn- update-options
  "The install! options of a package under update: the version named, else the
  pinned one, and under --locked what the lock file holds."
  [{:keys [config opts] :as ctx}]
  (fn [name version]
    (merge {:version (or version (get-in config [:pins name])) :verify? (:verify opts true)} (locked ctx name))))

(defn- sync-options
  "The install! options of a package under sync: the version given, checked
  against its entry in `entries`, those of the lock file."
  [{:keys [opts registry]} entries]
  (fn [name version]
    (merge (when-let [entry (get entries name)] (lockfile/expectations (lockfile/hashes entry (get registry name))))
           {:version version :verify? (:verify opts true)})))

(defn- wanted-breto
  "The spec of breto when `command` with `args` installs it, else nil. A group
  that is not loaded and a lock file that does not read count as not naming
  breto; the command itself reports them."
  [{:keys [config groups]} command args]
  (try
    (if (= "sync" command)
      (when-let [version (when (:lockfile config) (get-in (lockfile/read-lock (:lockfile config)) [:entries "breto" :version]))]
        (str "breto@" version))
      (first (filter #(= "breto" (first (batch/split-spec %)))
                     (if (seq args) (groups/expand groups args) (:packages config)))))
    (catch clojure.lang.ExceptionInfo _ nil)))

(defn install-breto
  "Installs breto ahead of the other packages `command`, update or sync,
  installs, so that they can be checked by the version the run ends up with. The
  options are those the command itself would use. Returns the install results,
  nil when there is nothing to do: under a dry run, when the run does not
  install breto or no definition of it is loaded, and when :registry-results
  hold it already, which the process this one continues installed.

  cosign comes before breto on a host without one, since it checks breto's
  signature, but only when the run keeps it: gc and sync would remove it
  again otherwise."
  [{:keys [config registry io opts published registry-results] :as ctx} command args]
  (let [spec (when-not (:dry-run opts) (wanted-breto ctx command args))
        pkg (get registry "breto")]
    (when (and spec pkg (not (:unsupported pkg)) (not ((done registry-results) "breto")))
      (let [entries (when (= "sync" command) (:entries (lockfile/read-lock (:lockfile config))))
            cosign? (and (get registry "cosign") (nil? (signature/locate config (which io)))
                         (not ((done registry-results) "cosign"))
                         (or (seq published)
                             (some #{"cosign"} (if entries (keys entries) (map (comp first batch/split-spec) (concat args (:packages config)))))))
            version-of #(get-in entries [% :version])]
        (install-results ctx command (cond->> [spec] cosign? (into [(if-let [v (version-of "cosign")] (str "cosign@" v) "cosign")]))
                         (if entries (sync-options ctx entries) (update-options ctx)))))))

(defn breto-file
  "The program of the installed `version` of breto, or nil when it is missing."
  [config registry version]
  (get (install/bin-targets config (get registry "breto") version) "breto"))

(defn takeover-failed!
  "The results, one failed result, of a breto that did not take `command` over,
  with the :failed hook run. `data` holds :version and :program of that breto,
  its :exit code or start :error, and as :previous the :version and :file of
  the breto that ran until now."
  [{:keys [io] :as ctx} command data]
  (batch/run-batch io ["breto"]
                   (fn [_] (throw (ex-info (str "breto " (:version data) " did not take over breto " command)
                                           (assoc data :breto/problem :takeover-failed :package "breto"))))
                   (hook-listener ctx command)))

(defn- active-revoked
  "The installed packages whose active version is revoked."
  [{:keys [config registry]}]
  (filter #(when-let [pkg (get registry %)]
             (and (not (:unsupported pkg)) (package/revocation pkg (store/current-version config %))))
          (store/installed-packages config)))

(defn- retire-revoked
  "Deactivates every active version that is revoked, see install/retire!,
  returning a :deactivated result for each."
  [{:keys [config registry io] :as ctx}]
  (batch/run-batch io (vec (active-revoked ctx))
                   (fn [name]
                     (let [{:keys [version reason activated]} (install/retire! config io (get registry name))]
                       {:package name :version version :status :deactivated :reason reason :activated activated}))
                   (fn [_])))

(defn update
  "Updates the named packages, else the configured ones and then the projects
  with an environment, and deactivates every active version that is revoked.
  The published registries installed first come with their results under
  :registry-results."
  [{:keys [config opts registry-results] :as ctx} args]
  (let [results (install-results ctx "update" (vec (remove (comp (done registry-results) first batch/split-spec) (targets ctx args)))
                                 (update-options ctx))]
    (batch/finish! "update" (-> (vec registry-results) (into results) (into (when (empty? args) (refresh-projects ctx "update")))
                                (into (retire-revoked ctx))))))

(defn outdated
  "The packages whose latest release differs from the active version, or from
  the version a group or argument pins. Of a repository breto.pins names, the
  latest release is the newest a release manifest lists."
  [{:keys [config registry io opts] :as ctx} args]
  (let [progress (tracker ctx "outdated")]
    (batch/finish! "outdated"
                   (batch/run-batch io (targets ctx args)
                                    ((pacer ctx "outdated" progress (atom 0))
                                     (fn [spec]
                                       (progress {:type :stage :stage :resolve})
                                       (let [[name pinned] (batch/split-spec spec)
                                             active (or pinned (get-in config [:pins name]) (store/current-version config name))
                                             pkg (registry/lookup registry name)
                                             {latest :version pending :pending}
                                             (install/with-stage :resolve {:package name}
                                               #(if (:verify opts true)
                                                  (released/newest pkg io (install/activity config name active))
                                                  (source/newest pkg io)))]
                                         (cond-> {:package name :version latest :from active
                                                  :status (if (= latest active) :current :outdated)}
                                           pending (assoc :pending pending)))))
                                    progress))))

(defn- named-platforms
  "The platforms --platforms names, comma-separated or all, else the one
  breto runs for."
  [{:keys [config opts]}]
  (let [value (:platforms opts)
        names (cond (nil? value) [(platform/current config)]
                    (= "all" value) (sort platform/known)
                    :else (vec (distinct (remove str/blank? (str/split (str value) #",")))))]
    (when-let [unknown (seq (remove platform/known names))]
      (throw (ex-info (str "--platforms names " (str/join ", " unknown) ", which is none of all, "
                           (str/join ", " (sort platform/known)))
                      {:breto/problem :usage})))
    names))

(defn check
  "Checks the configured packages, those named, or with --all every package of
  the registries, against their latest release without downloading it, on
  the platforms --platforms names. For a repository breto.pins names, it
  downloads the release manifest, its signatures and the checksum file. A
  package checked for a platform it has no release for fails when it is
  named, and is passed over otherwise."
  [{:keys [registry opts io] :as ctx} args]
  (let [progress (tracker ctx "check")
        platforms (named-platforms ctx)
        names (if (:all opts)
                (sort (keys registry))
                (distinct (map (comp first batch/split-spec) (targets ctx args))))
        named (set (map (comp first batch/split-spec) args))
        io (assoc io :progress progress)
        results (vec (mapcat (fn [p]
                               (let [pkgs (into {} (for [n names
                                                         :let [pkg (package/for-platform (registry/lookup registry n) p)]
                                                         :when (or (named n) (not (:unsupported pkg)))]
                                                     [n pkg]))]
                                 (when (next platforms) (println (str "Checking " p ":")))
                                 (batch/run-batch io (sort (keys pkgs))
                                                  ((pacer ctx "check" progress (atom 0))
                                                   #(check/check-package io (get pkgs %)))
                                                  progress)))
                             platforms))]
    (batch/finish! "check" results)))

(defn list-installed
  "Every installed package with its versions, the active one marked with *,
  and a line for each revoked version with the reason."
  [{:keys [config registry]} _]
  (doseq [name (store/installed-packages config)]
    (let [active (store/current-version config name)
          installed (map :version (store/versions config name))
          versions (map #(str % (when (= % active) "*")) installed)]
      (println (str name "\t" (str/join " " versions)))
      (doseq [version installed
              :let [reason (package/revocation (get registry name) version)]
              :when reason]
        (println (str "\trevoked " version ": " reason)))))
  0)

(defn- previous! [config name]
  (let [active (store/current-version config name)
        installed (map :version (store/versions config name))]
    (or (when active (store/previous-version installed active))
        (throw (ex-info (str name " has no installed version older than " (or active "the active one"))
                        {:breto/problem :no-previous :package name :active active
                         :installed (vec (sort-by identity installed))})))))

(defn use-version
  "Activates VERSION of PKG, or with --previous the newest installed version
  older than the active one."
  [{:keys [config registry opts io]} [name version]]
  (let [version (if (:previous opts) (when name (previous! config name)) version)]
    (when-not (and name version)
      (throw (ex-info "use needs a package and a version, or a package and --previous" {:breto/problem :usage})))
    (let [warnings (install/use! config io (registry/lookup registry name) version)]
      (println (str "[OK] " name " " version " active"))
      (doseq [warning warnings]
        (println (str "[WARN] " name ": " warning))))
    (when (some #{name} (:packages config))
      (println (str "breto update activates the latest release again unless the config pins it: :pins {"
                    (pr-str name) " " (pr-str version) "}")))
    0))

(defn- claimed-links
  "Link path -> configured package, for the commands and extra links that
  configured packages own: those their definitions name, and the commands
  of the active version, which a :bin-dir package only lists once installed."
  [{:keys [config registry]}]
  (into {} (for [name (:packages config)
                 :let [pkg (get registry name)
                       version (store/current-version config name)
                       commands (concat (keys (:bins pkg))
                                        (when (and pkg version) (keys (install/bin-targets config pkg version))))]
                 link (concat (map #(str (fs/path (:bin-dir config) %)) commands)
                              (map #(str (fs/path (paths/expand-home (str %)))) (keys (:links pkg))))]
             [link name])))

(defn- uninstall-one
  "Removes package `name` with every link into it, or only reports what it
  would remove on a dry run. A link a configured package owns blocks removal:
  deleting the directory would leave that command dangling."
  [{:keys [config registry io] :as ctx} name dry-run?]
  (when-not (fs/directory? (store/package-dir config name))
    (throw (ex-info (str name " is not installed")
                    {:breto/problem :not-in-store :package name :store (:store config)
                     :installed (store/installed-packages config)})))
  (let [links (store/links-into config name (some-> (get registry name) :links keys))
        claimed (claimed-links ctx)
        blocking (for [link links
                       :let [owner (claimed (str link))]
                       :when (and owner (not= owner name))]
                   [link owner])]
    (when (seq blocking)
      (throw (ex-info (str name " still provides commands of configured packages")
                      {:breto/problem :prune-blocked :package name :blocking (vec blocking)})))
    (when-not dry-run?
      (store/uninstall! config name links))
    {:package name :status (if dry-run? :would-remove :removed) :links (vec links)}))

(defn- project-usage
  "{:versions :problems}: package name -> the versions some project uses, and
  why that may be incomplete. A project uses the versions its links point
  into and the versions its project files pin, and counts the packages its
  project files name with no version, which keeps them installed and leaves
  their versions to :keep. The projects are those with an environment and
  those in the directories :projects names. A project file that does not
  load, or a :projects command that fails, is a problem. A project using an
  invalid group throws the error of that group, since what it pins would go
  unprotected."
  [{:keys [config registry groups]}]
  (let [{:keys [dirs problems]} (projects/discover (:projects config))
        known (map :project (env/projects config))
        loaded (for [dir (distinct (map env/project-path (concat known dirs)))]
                 (try {:dir dir :specs (:specs (project groups registry dir))}
                      (catch Exception e
                        (when (groups/group-problem? e) (throw e))
                        {:dir dir :problem (str "the project " dir " does not load: " (ex-message e))})))
        declared (reduce (fn [acc spec]
                           (let [[name version] (batch/split-spec spec)]
                             (clojure.core/update acc name (fnil into #{}) (when version [version]))))
                         {}
                         (mapcat :specs loaded))]
    {:versions (merge-with into (env/used-versions config) declared)
     :problems (into (vec problems) (keep :problem loaded))}))

(defn- signature-tools
  "The packages breto keeps installed beside the configured ones: cosign,
  which `install-registries` installs on a host without one to check the
  signed checksums of the published registries, so that sync and gc do not
  remove what the next run installs again."
  [{:keys [published]}]
  (if (seq published) #{"cosign"} #{}))

(defn- warn-incomplete [problems action]
  (doseq [problem problems]
    (println (str "[WARN] " problem)))
  (when (seq problems)
    (println (str "[WARN] not every project could be read, so " action " no package this run"))))

(defn- environment-reason
  "Why gc removes the environment `e`, or nil when it keeps it."
  [config {:keys [project] :as e}]
  (cond (nil? project) "which records no project"
        (env/stale? e) (str "which has no " project/file-name " or " project/local-file-name " any more")
        (env/superseded? config e) (str "which the environment of " (env/project-path project) " replaces")))

(defn- remove-environments!
  "Removes the environments gc no longer keeps and what interrupted removals
  left, printing a line for each. The rest still go when one cannot be
  removed. Returns the results of those that failed, for the report."
  [config io dry-run?]
  (let [removing (if dry-run? "would remove " "[OK] removed ")
        failure (fn [what remove!]
                  (try (remove!) nil
                       (catch Exception e (batch/failure io what nil e))))
        leftovers (doall (for [leftover (env/leftovers config)]
                           (failure leftover
                                    #(do (when-not dry-run? (fs/delete-tree leftover))
                                         (println (str removing leftover))))))
        environments (doall (for [{:keys [dir project] :as e} (env/environments config)
                                  :when (environment-reason config e)
                                  :let [links (str "the links of " (or project dir))]]
                              (failure links
                                       #(when-let [reason (env/remove-if! dir (partial environment-reason config) dry-run?)]
                                          (println (if (= ::env/held reason)
                                                     (str "kept " links ", which another breto run is using")
                                                     (str removing links ", " reason)))))))]
    (remove nil? (concat leftovers environments))))

(defn gc
  "Deletes leftovers and all but the --keep most recent versions of each
  package, never the active one nor one a project uses, and every revoked
  version, after deactivating it when it is active. With :prune, packages the
  config no longer lists go too."
  [{:keys [config registry opts io] :as ctx} args]
  (let [keep (or (:keep opts) (:keep config))
        dry-run? (:dry-run opts)
        {used :versions problems :problems} (project-usage ctx)
        _ (if (and (:prune config) (empty? args))
            (warn-incomplete problems "gc uninstalls")
            ;; versions beyond :keep still go, so the user learns which
            ;; projects could not protect what they pin
            (when (seq problems)
              (doseq [problem problems]
                (println (str "[WARN] " problem)))
              (println "[WARN] not every project could be read, so gc may remove versions only those projects pin")))
        prune (when (and (:prune config) (empty? args) (empty? problems))
                (remove (some-fn used (signature-tools ctx))
                        (store/prune-candidates (store/installed-packages config) (:packages config))))
        unremoved (when (empty? args) (remove-environments! config io dry-run?))
        pruned (batch/run-batch io prune #(uninstall-one ctx % dry-run?) (fn [_]))
        failures (for [name (if (seq args) (targets ctx args) (remove (set prune) (store/installed-packages config)))
                       :let [pkg (get registry name)
                             active (store/current-version config name)
                             retiring? (and pkg (not (:unsupported pkg)) (package/revocation pkg active))
                             r (try
                                 (doseq [leftover (store/leftovers config name)]
                                   (when-not dry-run? (sealed/delete-tree! leftover))
                                   (println (str (if dry-run? "would remove " "[OK] removed ") leftover)))
                                 (when retiring?
                                   (println (if dry-run?
                                              (str "would deactivate " name " " active ", which is revoked")
                                              (report/deactivated-line (assoc (install/retire! config io pkg) :package name)))))
                                 (doseq [version (distinct
                                                  (concat (filter #(and (package/revocation pkg %) (or retiring? (not= active %)))
                                                                  (map :version (store/versions config name)))
                                                          (remove (get used name #{})
                                                                  (store/gc-candidates (store/versions config name)
                                                                                       (store/current-version config name) keep))))]
                                   (when-not dry-run? (store/remove-version! config name version))
                                   (println (str (if dry-run? "would remove " "[OK] removed ") name " " version)))
                                 nil
                                 (catch Exception e (batch/failure io name nil e)))]
                       :when r]
                   r)
        results (-> (vec unremoved) (into pruned) (into failures))]
    (cond (seq results) (batch/finish! "gc" results)
          ;; a dry run changed nothing, so the last real gc stays the one reported
          dry-run? 0
          :else (do (batch/save! "gc" []) 0))))

(defn sync-store
  "Makes the store match the lock file: installs and activates each locked
  version, checked against its locked hash, uninstalls every package the
  lock file does not list and no project uses, and deactivates every active
  version that is revoked. --dry-run lists the changes."
  [{:keys [config opts io registry registry-results] :as ctx} _]
  (let [path (or (:lockfile config)
                 (throw (ex-info "sync needs :lockfile in the config" {:breto/problem :no-lockfile :path nil})))
        _ (when-not (fs/exists? path)
            (throw (ex-info (str "there is no lock file at " path) {:breto/problem :no-lockfile :path (str path)})))
        entries (into (sorted-map) (:entries (lockfile/read-lock path)))
        {used :versions problems :problems} (project-usage ctx)
        _ (warn-incomplete problems "sync uninstalls")
        extra (when (empty? problems)
                (remove (-> (set (keys entries)) (into (keys used)) (into (signature-tools ctx)))
                        (store/installed-packages config)))]
    (if (:dry-run opts)
      (do (doseq [[name {:keys [version]}] entries
                  :when (not= version (store/current-version config name))]
            (println (str name " would change from " (or (store/current-version config name) "nothing") " to " version)))
          (doseq [name extra]
            (println (str name " would be removed")))
          (doseq [name (active-revoked ctx)]
            (println (str name " would be deactivated, since " (store/current-version config name) " is revoked")))
          0)
      (let [installed (install-results ctx "sync" (vec (for [[name {:keys [version]}] entries
                                                            :when (not ((done registry-results) name))]
                                                        (str name "@" version)))
                                       (sync-options ctx entries))
            removed (batch/run-batch io extra #(uninstall-one ctx % false) (fn [_]))]
        (batch/finish! "sync" (-> (vec registry-results) (into installed) (into removed) (into (refresh-projects ctx "sync"))
                                  (into (retire-revoked ctx))))))))

(defn uninstall [{:keys [config opts io] :as ctx} args]
  (when (empty? args)
    (throw (ex-info "uninstall needs at least one package" {:breto/problem :usage})))
  (batch/finish! "uninstall"
                 (batch/run-batch io (distinct (map (comp first batch/split-spec) (targets ctx args)))
                                  (fn [name]
                                    (when (and (some #{name} (:packages config)) (not (:force opts)))
                                      (throw (ex-info (str name " is still configured")
                                                      {:breto/problem :still-configured :package name})))
                                    (uninstall-one ctx name (:dry-run opts)))
                                  (fn [_]))))

(defn info [{:keys [registry groups]} [name]]
  (pprint/pprint (if (groups/group-name? name)
                   (let [packages (groups/expand groups [name])]
                     (assoc (get groups name) :packages packages))
                   (registry/lookup registry name)))
  0)

(defn validate
  "Checks the registry directory `dir` on its own, without downloading
  anything, and exits 1 when any definition or group in it has a problem."
  [_ [dir & more]]
  (when (or (nil? dir) (seq more))
    (throw (ex-info "validate needs one registry directory" {:breto/problem :usage})))
  (when-not (fs/directory? dir)
    (throw (ex-info (str dir " is no directory") {:breto/problem :usage})))
  (let [problems (registry/validate dir)
        files (count (fs/glob dir "*.edn"))]
    (run! #(println (str "[FAIL] " %)) problems)
    (if (seq problems)
      (do (println (str "[FAIL] " dir ": " (count problems) " problems in " files " files")) 1)
      (do (println (str "[OK] " dir ": " files " files are valid")) 0))))

(def ^:private inspect-cap
  "The largest archive breto draft downloads to find the command inside it.
  The builds a draft picked on 2026-12-02 were at most 23 MB (tectonic's
  darwin tar.gz); a larger archive is left to the reviewer."
  (* 128 1024 1024))

(defn- executables
  "The relative paths of the executable regular files in the archive `file`
  named `asset`, unpacked through breto.archive within its limits into a
  scratch directory that is deleted afterwards. Nothing in it runs."
  [file asset]
  (let [scratch (fs/create-temp-dir {:prefix "breto-draft-"})
        tree (fs/path scratch "tree")]
    (try
      (archive/unpack! file (package/archive-type asset) asset tree 0)
      (->> (fs/glob tree "**" {:hidden true})
           (filter #(and (fs/regular-file? % {:nofollow-links true}) (fs/executable? %)))
           (map #(str (fs/relativize tree %)))
           sort
           vec)
      (finally (sealed/delete-tree! scratch)))))

(defn- listing!
  "What inspecting the release asset `asset` of `repo` at `tag` found: the
  {:executables [...]} of an archive no larger than `inspect-cap`, checked
  against GitHub's digest when it has one, or the {:skipped reason} it was
  not inspected for."
  [io opts repo tag {:keys [name size digest]}]
  (cond
    (false? (:inspect opts)) {:skipped "--no-inspect"}
    (not (and (number? size) (<= size inspect-cap)))
    {:skipped (str "it is larger than " (quot inspect-cap (* 1024 1024)) " MiB")}
    :else
    (let [scratch (fs/create-temp-dir {:prefix "breto-draft-"})
          file (str (fs/path scratch name))
          url (str "https://github.com/" repo "/releases/download/" tag "/" name)]
      (try
        (binding [*out* *err*]
          (println (str "inspecting " name " (" (quot size 1024) " KiB)")))
        ((:download! io) url file)
        (let [expected (when (str/starts-with? (str digest) "sha256:") (subs digest (count "sha256:")))]
          (if (and expected (not= expected (checksum/digest "SHA-256" file)))
            {:skipped "the download does not match GitHub's digest"}
            {:executables (executables file name)}))
        (catch clojure.lang.ExceptionInfo e
          {:skipped (ex-message e)})
        (finally (sealed/delete-tree! scratch))))))

(defn- known-definitions
  "Every definition a draft must not duplicate, each {:name :source :file}:
  the .edn files of the registry directory `dir`, then the definitions of
  the loaded registries."
  [registry dir]
  (concat (when (and dir (fs/directory? dir))
            (for [file (sort (fs/glob dir "*.edn"))
                  :let [name (str (fs/strip-ext (fs/file-name file)))]
                  :when (not (groups/group-name? name))]
              {:name name :file (str file)
               :source (try (:source (edn-text/read-file (str file))) (catch Exception _ nil))}))
          (for [[name pkg] (sort-by key registry)]
            {:name name :source (:source pkg) :file "a configured registry"})))

(defn- latest-release
  "The API answer for the latest release of `repo`. GitHub answers 404 for
  a repository without a published release, pre-releases and drafts aside."
  [io repo]
  (try (github/api-json io (str "https://api.github.com/repos/" repo "/releases/latest"))
       (catch clojure.lang.ExceptionInfo e
         (if (= 404 (:status (ex-data e)))
           (throw (ex-info (str repo " has no published release")
                           {:breto/problem :no-github-release :repo repo} e))
           (throw e)))))

(defn- draft-problems
  "What breto validate reports about the definition `text` of `package`,
  read from a scratch registry directory holding only it."
  [package text]
  (let [scratch (fs/create-temp-dir {:prefix "breto-draft-"})]
    (try (spit (str (fs/path scratch (str package ".edn"))) text)
         (registry/validate (str scratch))
         (finally (sealed/delete-tree! scratch)))))

(defn draft
  "Drafts the definition of the package of the GitHub repository OWNER/REPO
  from its latest release and prints it, or writes it to --out. It refuses
  a package that --dir, the directory of --out or a configured registry
  already defines, by name or by its repository."
  [{:keys [registry opts io]} [repo & more]]
  (when (or (nil? repo) (seq more) (not (re-matches #"[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+" repo)))
    (throw (ex-info "draft needs one GitHub repository, as OWNER/REPO" {:breto/problem :usage})))
  (let [out (:out opts)
        dir (or (:dir opts) (some-> out fs/absolutize fs/parent str))
        package (or (:name opts) (draft/package-name repo))]
    (when-not (re-matches #"[a-z0-9][a-z0-9._+-]*" package)
      (throw (ex-info (str "draft names the package " (pr-str package) "; pass --name with lower-case letters, digits, . _ + or -")
                      {:breto/problem :usage})))
    (when (and out (fs/exists? out {:nofollow-links true}))
      (throw (ex-info (str out " exists already; draft writes only a new file") {:breto/problem :usage})))
    (when-let [found (draft/existing (known-definitions registry dir) package repo)]
      (throw (ex-info (str (:name found) " is defined already, in " (:file found))
                      {:breto/problem :already-defined :package (:name found) :file (:file found)
                       :by (:by found) :repo repo})))
    (let [info (github/repo-info io repo)
          repo-name (or (:full_name info) repo)
          _ (when (not= (str/lower-case repo-name) (str/lower-case repo))
              (when-let [found (draft/existing (known-definitions registry dir) package repo-name)]
                (throw (ex-info (str (:name found) " is defined already, in " (:file found))
                                {:breto/problem :already-defined :package (:name found) :file (:file found)
                                 :by (:by found) :repo repo-name}))))
          release (latest-release io repo-name)
          tag (:tag_name release)
          listings (into {} (for [asset (draft/chosen-assets release package)
                                  :let [found (listing! io opts repo-name tag asset)]
                                  :when found]
                              [(:name asset) found]))
          result (draft/draft {:repo-name repo-name :repo info :release release :package package :listings listings})]
      (when-not (some #(= :platforms (first %)) (:entries result))
        (throw (ex-info (str repo-name " " tag ": no release asset fits linux or darwin on x86_64 or aarch64")
                        {:breto/problem :no-matching-assets :repo repo-name :tag tag
                         :assets (vec (sort (map :name (:assets release)))) :todos (:todos result)})))
      (let [text (draft/render result)
            problems (draft-problems package text)]
        (when (seq problems)
          (throw (ex-info (str "the draft of " package " is invalid: " (str/join "; " problems))
                          {:breto/problem :invalid-package :package package :problems problems})))
        (if out
          (do (spit out text)
              (println (str "[OK] wrote the draft of " package " from " repo-name " " tag " to " out)))
          (print text))
        (flush)
        0))))

(defn show-report
  "The saved reports of `commands`, or of every command. With --brief, only
  the latest of them in a few short lines, as a notification shows it."
  [{:keys [opts]} commands]
  (let [runs (cond->> (report/load-runs) (seq commands) (filter #((set commands) (:command %))))]
    (cond
      (empty? runs)
      (do (println (if (seq commands)
                     (str "No run of " (str/join ", " commands) " recorded yet in " (report/state-path))
                     (str "No run recorded yet in " (report/state-path))))
          0)

      (:brief opts) (do (println (report/brief (last runs) {})) 0)

      :else (do (doseq [run runs]
                  (println (report/heading run))
                  (println (report/render run))
                  (println))
                0))))

(defn doctor [{:keys [config-path config registry groups io load-error]} _]
  (let [checks (concat (when load-error [(doctor/load-check load-error)])
                       (doctor/run-checks config-path config (or registry {}) groups io))]
    (println (doctor/render checks))
    (if (some #(= :fail (:level %)) checks) 1 0)))

(defn- lock-entry
  "The lock entry of an installed version: the module hashes of a package
  built with go, else the download hash and asset, with the cut-off a
  package from PyPI was resolved with."
  [config name version]
  (let [{:keys [sha256 hash-kind asset sum modules exclude-newer]} (store/read-meta config name version)]
    (if sum
      (cond-> {:version version :sum sum}
        modules (assoc :modules modules))
      (cond-> {:version version}
        sha256 (assoc :sha256 sha256)
        hash-kind (assoc :hash-kind hash-kind)
        asset (assoc :asset asset)
        exclude-newer (assoc :exclude-newer exclude-newer)))))

(defn- foreign-hash
  "The lock result for `spec` on `platform`, hashing the download breto would
  install there and comparing it with `previous`, the hashes an existing
  entry gives that platform."
  [{:keys [config io opts]} pkg version previous]
  (checksum/known-kind! previous (:name pkg) version {:platform (:platform pkg)})
  (let [{:keys [sha256 warnings] :as found} (install/download-hash! config io pkg version {:manifest? (:verify opts true)})
        hashes (dissoc found :warnings)]
    (when (and (:sha256 previous) (not= (str/lower-case (:sha256 previous)) (str/lower-case sha256)))
      (throw (ex-info (str (:name pkg) " " version " for " (:platform pkg) " differs from the lock file: expected "
                           (:sha256 previous) ", got " sha256)
                      {:breto/problem :checksum-mismatch :package (:name pkg) :version version :stage :verify
                       :asset (:asset hashes) :expected (:sha256 previous) :actual sha256 :origin :lockfile})))
    (cond-> {:package (:name pkg) :version version :status :current :platform (:platform pkg) :hashes hashes}
      warnings (assoc :warnings warnings))))

(defn- in-directory
  "A predicate telling whether one of the files given lies in the directory
  `dir`, both by their real paths."
  [dir]
  (let [dir (str (fs/canonicalize dir))]
    (fn [files]
      (some #(when-let [parent (fs/parent %)] (= dir (str (fs/canonicalize parent)))) files))))

(defn own-groups
  "The entries of `groups` with a file in the directory `dir`, whose pinned
  versions `lock` records there."
  [groups dir]
  (let [here? (in-directory dir)]
    (filter (fn [[_ {:keys [files]}]] (here? files)) groups)))

(defn lock
  "Writes breto.lock in the registry directory `dir`: the hash of every
  version a group defined there pins, for each platform --platforms names,
  by default the one breto runs for. The versions are installed first,
  beside the active ones, and the downloads of other platforms are verified
  and hashed without being installed. Each one an existing entry lists must
  match it, so a release that changed upstream fails instead of being locked
  anew; an entry of a kind this breto cannot verify, for any named platform,
  fails the command before any request, and so does a group with a file in
  `dir` that does not load, whose entries would be dropped. The hashes of platforms not named stay. Entries of versions no group
  pins any more are dropped. --check only reports whether the file is up to
  date."
  [{:keys [config groups registry opts io] :as ctx} [dir & more]]
  (when (or (nil? dir) (seq more))
    (throw (ex-info "lock needs one registry directory" {:breto/problem :usage})))
  (let [dir (str (fs/canonicalize dir))
        path (str (fs/path dir registry/lock-file-name))
        _ (when-let [e (some (fn [[_ e]] (when ((in-directory dir) (:files (ex-data e))) e)) (groups/broken groups))]
            (throw e))
        own (own-groups groups dir)
        _ (when (and (empty? own) (seq (fs/glob dir "@*.edn")))
            (throw (ex-info (str dir " holds groups, and none of them is loaded from a registry of the configuration")
                            {:breto/problem :not-a-registry :dir dir})))
        specs (filterv #(second (batch/split-spec %)) (groups/expand groups (map key own)))
        platforms (named-platforms ctx)
        here (platform/current config)
        shared? #(contains? package/neutral-kinds (package/source-kind %))
        pkg-of #(registry/lookup registry (first (batch/split-spec %)))
        local (filterv #(let [pkg (pkg-of %)]
                          (or (shared? pkg) (and (some #{here} platforms) (not (:unsupported pkg)))))
                       specs)
        before (lockfile/read-lock path)
        ;; checked for every named platform up front, so that a refusal on one
        ;; comes before the downloads of the others
        unknown (into {} (for [spec specs
                               p platforms
                               :let [pkg (package/for-platform (pkg-of spec) p)
                                     hashes (lockfile/hashes (get (:entries before) spec) pkg)]
                               :when (and (not (:unsupported pkg)) (checksum/unknown-kind? hashes))]
                           [spec [hashes pkg]]))
        refused (when (seq unknown)
                  (batch/run-batch io (vec (sort (keys unknown)))
                                   (fn [spec]
                                     (let [[hashes pkg] (unknown spec)]
                                       (checksum/known-kind! hashes (:name pkg) (second (batch/split-spec spec))
                                                             {:platform (:platform pkg)})))
                                   (tracker ctx "lock")))
        specs (if refused [] specs)
        local (if refused [] local)
        results (install-results ctx "lock" local (fn [_ version] {:version version :activate? false :verify? (:verify opts true)
                                                                   :relock-modules? true}))
        foreign (for [spec specs
                      p platforms
                      :when (not= p here)
                      :let [pkg (package/for-platform (pkg-of spec) p)]
                      :when (not (or (shared? pkg) (:unsupported pkg)))]
                  [spec pkg])
        labelled (into {} (for [[spec pkg] foreign] [(str spec " for " (:platform pkg)) [spec pkg]]))
        foreign-results (batch/run-batch io (mapv (fn [[spec pkg]] (str spec " for " (:platform pkg))) foreign)
                                         (fn [label]
                                           (let [[spec pkg] (labelled label)]
                                             (foreign-hash ctx pkg (second (batch/split-spec spec))
                                                           (lockfile/hashes (get (:entries before) spec) pkg))))
                                         (tracker ctx "lock"))
        all-results (-> (vec refused) (into results) (into foreign-results))
        failed? (some #(= :failed (:status %)) all-results)
        local? (set local)
        entries (into {} (for [spec specs
                               :let [[name version] (batch/split-spec spec)
                                     pkg (pkg-of spec)
                                     entry (cond-> (dissoc (get (:entries before) spec) :version)
                                             (local? spec) (lockfile/with-hashes pkg (dissoc (lock-entry config name version) :version)))
                                     entry (reduce (fn [e {:keys [hashes platform]}]
                                                     (lockfile/with-hashes e (package/for-platform pkg platform) hashes))
                                                   entry
                                                   (filter #(and (:hashes %) (= name (:package %)) (= version (:version %))) foreign-results))]]
                           [spec entry]))
        text (lockfile/render {:header (:header before) :entries entries})
        current? (and (fs/exists? path) (= text (slurp path)))]
    (when-not failed?
      (batch/save! "lock" all-results))
    (cond
      failed? (batch/finish! "lock" all-results)
      current? (do (println (str "[OK] " path " is up to date")) 0)
      (:check opts) (do (println (str "[ERROR] " path " is out of date; run breto lock " dir)) 1)
      :else (do (lockfile/write-text! path text)
                (println (str "[OK] wrote " path " with " (count specs) " versions"
                              (when (< 1 (count platforms)) (str " for " (str/join ", " platforms)))))
                0))))

(defn- decide!
  "Records the user's decision `decide` about the project at or above --dir
  and prints what it covers."
  [{:keys [groups opts] :as ctx} decide verb]
  (let [start (or (:dir opts) ".")
        dir (or (project/find-dir start)
                (throw (ex-info (str "no " project/file-name " or " project/local-file-name " in "
                                     (fs/absolutize start) " or above it")
                                {:breto/problem :no-project :dir (str (fs/absolutize start))})))
        covered (decide (trust-store ctx) groups dir)
        present (filter fs/exists? covered)]
    (println (str verb " " (text/printable dir) ": " (str/join ", " (map (comp text/printable str) present))))
    0))

(defn allow
  "Allows the project at or above --dir with the content its files hold now,
  so breto env and the shell hook act on it until one of them changes."
  [ctx _]
  (decide! ctx trust/allow! "allowed"))

(defn deny
  "Denies the project at or above --dir with the content its files hold now,
  so breto env and the shell hook leave it alone without asking until one of
  them changes."
  [ctx _]
  (decide! ctx trust/deny! "denied"))
