;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.env
  "Per-project versions. The project files of a directory or one of its
  parents list packages, with versions where the project needs them. The
  commands of those versions, and the project's own commands, are linked
  into a bin directory of the project's own, which goes in front of PATH
  while working on it."
  (:require [babashka.fs :as fs]
            [breto.filelock :as filelock]
            [breto.project :as project]
            [briko.shell :as shell]
            [breto.store :as store]
            [briko.digest :as bdigest]
            [briko.fs :as bfs]
            [clojure.string :as str]))

(defn project-path
  "The path identifying the project at `project-dir`: absolute and with every
  symlink resolved, so each spelling of one directory, such as /home/x and
  /var/home/x where /home links to /var/home, names one project."
  [project-dir]
  (str (fs/canonicalize project-dir)))

(defn env-dir
  "The directory holding the links of the project at `project-dir`, named by a
  hash of its canonical path."
  [{:keys [env-dir]} project-dir]
  (fs/path env-dir (subs (bdigest/sha256-hex (project-path project-dir)) 0 16)))

(defn bin-dir [config project-dir]
  (fs/path (env-dir config project-dir) "bin"))

(defn with-lock
  "Runs `f` holding the lock of the environment of the project at
  `project-dir`, so runs that link the same project, such as several tools
  started at once in a fresh checkout, take turns: what one run links and the
  stamp it writes describe the same project files, and no run removes a file
  another is still writing, and gc removes no environment a run is linking.
  Linking takes moments, so a run waits for the lock without saying so."
  [config project-dir f]
  (filelock/with-lock (env-dir config project-dir) (fn [_]) f))

(defn selection-path
  "The file holding which option of each profile the project at
  `project-dir` uses, beside its links and so out of version control."
  [config project-dir]
  (fs/path (env-dir config project-dir) "profiles.edn"))

(defn home
  "The link to the version directory of `package` that the project at
  `project-dir` uses. Its path stays the same when the version changes, so an
  exported variable pointing at it never goes stale."
  [config project-dir package]
  (fs/path (env-dir config project-dir) "homes" package))

(defn- hold-exactly!
  "Makes `dir` hold exactly `links`, link name -> target, each replaced
  atomically."
  [dir links]
  (fs/create-dirs dir)
  (doseq [existing (fs/list-dir dir)
          :when (not (or (contains? links (str (fs/file-name existing))) (store/staged? existing)))]
    (fs/delete-if-exists existing))
  (doseq [[link target] links]
    (store/link! (fs/path dir link) target)))

(defn homes-dir
  "The directory of the project's links to its packages' version directories."
  [config project-dir]
  (fs/path (env-dir config project-dir) "homes"))

(defn targets-dir
  "The directory of the project's links to the commands of its packages, which
  its tool scripts run and which keep those versions from being collected."
  [config project-dir]
  (fs/path (env-dir config project-dir) "targets"))

(defn link-targets!
  "Makes the targets directory of `project-dir` hold exactly `targets`, command
  -> file in the store, and returns command -> link."
  [config project-dir targets]
  (let [dir (targets-dir config project-dir)]
    (hold-exactly! dir targets)
    (into {} (for [name (keys targets)] [name (str (fs/path dir name))]))))

(defn- write-script!
  "Writes `text` as the executable file `path`, replacing it atomically.
  Where the umask removes permissions that cannot be added back safely, or
  the file system keeps others, it fails as :script-mode."
  [path text]
  (try
    (bfs/atomic-write! path text {:mode "rwxr-xr-x" :fsync? false})
    (catch clojure.lang.ExceptionInfo e
      (throw (if (= ::bfs/not-posix (:type (ex-data e)))
               (ex-info (ex-message e) {:breto/problem :script-mode :file path} e)
               e)))))

(defn- write-scripts!
  "Makes the directory `subdir` of the project at `project-dir` hold exactly
  `scripts`, name -> script text, each executable and replaced atomically, and
  returns name -> path for linking them into the bin directory."
  [config project-dir subdir scripts]
  (let [dir (fs/path (env-dir config project-dir) subdir)]
    (fs/create-dirs dir)
    (doseq [existing (fs/list-dir dir)
            :when (not (or (contains? scripts (str (fs/file-name existing))) (store/staged? existing)))]
      (fs/delete-if-exists existing))
    (into {} (for [[name text] scripts
                   :let [path (str (fs/path dir name))]]
               (do (write-script! path text)
                   [name path])))))

(defn write-commands!
  "The scripts running the project's own commands; see write-scripts!."
  [config project-dir scripts]
  (write-scripts! config project-dir "commands" scripts))

(defn write-tools!
  "The scripts running the commands of the project's packages; see
  write-scripts!."
  [config project-dir scripts]
  (write-scripts! config project-dir "tools" scripts))

(defn record!
  "Records in the environment of `project-dir` which project it belongs to,
  making the directory. The caller holds the environment's lock."
  [config project-dir]
  (let [dir (env-dir config project-dir)]
    (fs/create-dirs dir)
    (bfs/atomic-write! (str (fs/path dir "project")) (project-path project-dir) {:fsync? false})))

(defn recorded?
  "Whether the environment of `project-dir` records that project."
  [config project-dir]
  (let [record (fs/path (env-dir config project-dir) "project")]
    (and (fs/regular-file? record)
         (= (project-path project-dir) (str/trim (slurp (str record)))))))

(defn link!
  "Makes the bin directory of `project-dir` hold exactly `links`, link name ->
  target, its homes directory exactly `homes`, package -> version directory,
  and records which project it belongs to. The bin directory's modification
  time is the time of the run, so a shell hook can tell whether the project
  file changed since."
  ([config project-dir links] (link! config project-dir links {}))
  ([config project-dir links homes]
   (let [dir (env-dir config project-dir)
         bin (fs/path dir "bin")]
     (record! config project-dir)
     (hold-exactly! (homes-dir config project-dir) homes)
     (hold-exactly! bin links)
     (fs/set-last-modified-time bin (java.nio.file.attribute.FileTime/from (java.time.Instant/now)))
     (str bin))))

(defn- outside-projects
  "The entries of `path` that are no bin directory of a project, without
  blanks and repeats."
  [{:keys [env-dir]} path]
  (let [root (str (fs/absolutize env-dir) "/")]
    (distinct (remove #(or (str/blank? %) (str/starts-with? % root))
                      (str/split (or path "") #":")))))

(defn path-value
  "`path` with the bin directories of every project and repeated entries
  removed and `bin` put in front, so entering another project replaces the
  previous one's entry."
  [config bin path]
  (str/join ":" (distinct (cons bin (outside-projects config path)))))

(defn path-outside
  "`path` with the bin directories of every project and repeated entries
  removed."
  [config path]
  (str/join ":" (outside-projects config path)))

(defn system-dirs
  "The entries of `path` that are directories the user cannot write to, in
  order: those the system manages, which hold what a user did not install."
  [config path]
  (filter #(and (fs/directory? %) (not (fs/writable? %))) (outside-projects config path)))

(defn only-path
  "PATH holding just `bins`, in order, and then the system directories of
  `path`."
  [config bins path]
  (str/join ":" (distinct (concat (remove nil? bins) (system-dirs config path)))))

(defn declared-dir
  "The bin directory of the packages the configuration declares, beside the
  directories of the projects."
  [{:keys [env-dir]}]
  (fs/path (fs/parent env-dir) "declared" "bin"))

(defn declared-bin!
  "Makes the declared bin directory hold exactly `links`, command -> target,
  and returns its path."
  [config links]
  (let [dir (declared-dir config)]
    (hold-exactly! dir links)
    (str dir)))

(def ^:private restore-sh
  "Gives each variable the previous breto env set its value from before that
  run back, or unsets it. The names come through a command substitution,
  which sh, bash and zsh all split into words; zsh leaves an unquoted
  parameter whole unless SH_WORD_SPLIT is set."
  (str "for __breto_var in $(printf '%s' \"${BRETO_ENV_VARS-}\"); do\n"
       "  if eval \"[ -n \\\"\\${__breto_saved_$__breto_var+x}\\\" ]\"; then\n"
       "    eval \"export $__breto_var=\\\"\\$__breto_saved_$__breto_var\\\"; unset __breto_saved_$__breto_var\"\n"
       "  else\n"
       "    unset \"$__breto_var\"\n"
       "  fi\n"
       "done\n"
       "unset __breto_var\n"))

(def ^:private restore-fish
  (str "for __breto_var in (string split --no-empty ' ' -- \"$BRETO_ENV_VARS\");\n"
       "  set --local __breto_saved __breto_saved_$__breto_var;\n"
       "  if set --query $__breto_saved;\n"
       "    set --global --export $__breto_var $$__breto_saved; set --erase $__breto_saved;\n"
       "  else;\n"
       "    set --erase $__breto_var;\n"
       "  end;\n"
       "end;\n"
       "set --erase __breto_var;\n"))

(defn- env-file-line
  "`k` set to `v` in a GitHub Actions environment file, through a delimiter
  the value does not contain when it spans lines."
  [k v]
  (if (str/includes? v "\n")
    (let [delimiter (first (remove #(str/includes? v %) (map #(str "BRETO_EOF_" %) (range))))]
      (str k "<<" delimiter "\n" v "\n" delimiter))
    (str k "=" v)))

(defn exports
  "The shell code that sets PATH to `path`, BRETO_PROJECT to `project-dir`,
  BRETO_ENV_BIN to `bin`, BRETO_ENV_FILES to the colon-separated `files` the
  project's packages come from, and the variables in `vars`, for :sh (also
  bash and zsh) or :fish. :github prints the lines of a GitHub Actions
  environment file instead and leaves PATH to $GITHUB_PATH. The variables of a project entered before get
  their earlier values back first, and the values the new ones replace are
  saved, exported so that a child shell can restore them as well;
  BRETO_ENV_VARS names them."
  ([shell path project-dir bin files] (exports shell path project-dir bin files {}))
  ([shell path project-dir bin files vars]
   (let [names (str/join " " (sort (keys vars)))]
     (case shell
       :github (str/join "\n" (for [[k v] (concat (sort vars)
                                                    [["BRETO_ENV_VARS" names] ["BRETO_PROJECT" project-dir]
                                                     ["BRETO_ENV_BIN" bin] ["BRETO_ENV_FILES" (str/join ":" files)]])]
                                 (env-file-line k (str v))))
       :fish (str restore-fish
                  (apply str (for [[k v] (sort vars)]
                               (str "set --query " k "; and set --global --export __breto_saved_" k " $" k ";\n"
                                    (shell/export-fish k (str v)) ";\n")))
                  "set --global --export BRETO_ENV_VARS " (shell/quote-fish (str names)) ";\n"
                  "set --global --export PATH " (str/join " " (map shell/quote-fish (str/split path #":"))) ";\n"
                  "set --global --export BRETO_PROJECT " (shell/quote-fish (str project-dir)) ";\n"
                  "set --global --export BRETO_ENV_BIN " (shell/quote-fish (str bin)) ";\n"
                  "set --global --export BRETO_ENV_FILES " (shell/quote-fish (str/join ":" files)) ";")
       (str restore-sh
            (apply str (for [[k v] (sort vars)]
                         (str "if [ -n \"${" k "+x}\" ]; then export __breto_saved_" k "=\"$" k "\"; fi\n"
                              (shell/export-sh k (str v)) "\n")))
            "export BRETO_ENV_VARS=" (shell/quote-sh (str names)) "\n"
            "export PATH=" (shell/quote-sh (str path)) "\n"
            "export BRETO_PROJECT=" (shell/quote-sh (str project-dir)) "\n"
            "export BRETO_ENV_BIN=" (shell/quote-sh (str bin)) "\n"
            "export BRETO_ENV_FILES=" (shell/quote-sh (str/join ":" files)))))))

(defn leaving
  "The shell code that leaves any project: the variables a project replaced
  get their earlier values back, PATH becomes `path` and the variables naming
  the project are unset. :github needs none, since a job enters one project."
  [shell path]
  (case shell
    :github ""
    :fish (str restore-fish
               "set --global --export PATH " (str/join " " (map shell/quote-fish (str/split path #":"))) ";\n"
               "set --erase BRETO_ENV_VARS BRETO_PROJECT BRETO_ENV_BIN BRETO_ENV_FILES;")
    (str restore-sh
         "export PATH=" (shell/quote-sh (str path)) "\n"
         "unset BRETO_ENV_VARS BRETO_PROJECT BRETO_ENV_BIN BRETO_ENV_FILES")))

(defn environment
  "The environment directory `dir`: {:dir :project :bin}, :project nil when
  its record is missing."
  [dir]
  (let [record (fs/path dir "project")]
    {:dir (str dir)
     :project (try (when (fs/regular-file? record) (str/trim (slurp (str record))))
                   (catch java.io.FileNotFoundException _ nil))
     :bin (str (fs/path dir "bin"))}))

(def ^:private removed-prefix
  "Starts the name an environment gets while it is deleted, which is no hash
  of a project path."
  ".removed-")

(defn- removed? [dir]
  (str/starts-with? (str (fs/file-name dir)) removed-prefix))

(defn leftovers
  "What removals that were interrupted left of environments. The caller holds
  the store lock, under which environments are removed."
  [{:keys [env-dir]}]
  (if (and env-dir (fs/directory? env-dir))
    (map str (sort (filter removed? (fs/list-dir env-dir))))
    []))

(defn environments
  "Every project bin directory: {:dir :project :bin}, :project nil when its
  record is missing."
  [{:keys [env-dir]}]
  (if (and env-dir (fs/directory? env-dir))
    (for [dir (sort (fs/list-dir env-dir))
          :when (and (fs/directory? dir) (not (removed? dir)))]
      (environment dir))
    []))

(defn remove-if!
  "Removes the environment directory `dir` when `reason`, a function of the
  environment read again holding its lock, gives a reason, and returns it;
  nil when there is none or `dir` is gone, and ::held while another run holds
  the lock, which gc never waits for. The directory is renamed before it is
  deleted, so a run linking the project meanwhile makes a new one and loses
  nothing to the deletion. With `dry-run?` the reason is given without taking
  the lock, and nothing is written."
  [dir reason dry-run?]
  (if dry-run?
    (reason (environment dir))
    (let [result (filelock/when-free
                  dir
                  (fn []
                    (when-let [why (reason (environment dir))]
                      (let [removed (fs/path (fs/parent dir) (str removed-prefix (random-uuid)))]
                        (fs/move dir removed {:atomic-move true})
                        (fs/delete-tree removed))
                      why)))]
      (case result
        ::filelock/held ::held
        ::filelock/gone nil
        result))))

(defn stale?
  "Whether the project of an environment no longer has a project file."
  [{:keys [project]}]
  (not (and project (seq (project/files project)))))

(defn superseded?
  "Whether the environment `e` is named by a spelling of its project's path
  other than the canonical one while the environment the canonical path names
  exists, which then holds the project's links."
  [config {:keys [dir project]}]
  (boolean
   (when project
     (let [canonical (env-dir config project)]
       (and (not= (str (fs/file-name dir)) (str (fs/file-name canonical)))
            (fs/directory? canonical))))))

(defn projects
  "The environments whose project still has a project file, one for each
  project: the one its canonical path names when several spellings of the
  path have one."
  [config]
  (->> (environments config)
       (remove stale?)
       (remove #(superseded? config %))
       (group-by #(project-path (:project %)))
       vals
       (map first)
       (sort-by :dir)))

(defn used-versions
  "Package name -> the set of versions some project's links point into, for
  the projects that still have a project file, each counted by its canonical
  environment."
  [{:keys [store] :as config}]
  (let [store (str (fs/absolutize store) "/")]
    (reduce (fn [acc link]
              (let [target (str (fs/read-link link))]
                (if (str/starts-with? target store)
                  (let [[name version] (str/split (subs target (count store)) #"/")]
                    (if (and name version) (update acc name (fnil conj #{}) version) acc))
                  acc)))
            {}
            (for [env (projects config)
                  dir [(:bin env) (str (fs/path (:dir env) "homes")) (str (fs/path (:dir env) "targets"))]
                  :when (fs/directory? dir)
                  link (fs/list-dir dir)
                  :when (fs/sym-link? link)]
              link))))
