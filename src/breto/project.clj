;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.project
  "The project files of a directory: .breto.edn, shared with everyone working
  on the project, and .breto.local.edn, kept out of version control for the
  settings of one machine. Both may list :packages, set :env, define
  :commands and :profiles and adjust the :limits of commands; the local file
  is read over the shared one. The groups a project names contribute their own :env and
  :commands beneath the project's."
  (:require [babashka.fs :as fs]
            [breto.command :as command]
            [breto.edn-text :as edn-text]
            [breto.proc :as proc]
            [breto.profile :as profile]
            [breto.registry :as registry]
            [briko.paths :as paths]
            [briko.process :as bprocess]
            [clojure.string :as str]))

(def file-name ".breto.edn")

(def local-file-name ".breto.local.edn")

(def file-names
  "The names of the project files, shared before local, the order the local
  file is read over the shared one in."
  [file-name local-file-name])

(defn candidates
  "The absolute paths both project files of `dir` would have, existing or
  not, shared before local."
  [dir]
  (mapv #(str (fs/absolutize (fs/path dir %))) file-names))

(def ^:private keys-allowed #{:packages :env :commands :profiles :limits :menu :on-enter})

(defn- has-file? [dir]
  (some fs/regular-file? (candidates dir)))

(defn find-dir
  "The nearest directory at `dir` or above it holding a project file, or nil.
  The current directory is named as the shell names it, by PWD when that is
  the same directory, so that a project reached through a symlink keeps the
  name the env hook gives it. The search never climbs above the home
  directory, and stops at a directory, reached through any links, that is
  not the user's own or that others may write, so a project file planted in
  /tmp or above a checkout cannot speak for a directory below it; see
  briko.paths/find-up. A project file there that others may write, or
  another user owns, is refused rather than read."
  ([dir] (find-dir dir (System/getenv) (System/getProperty "user.dir")))
  ([dir env cwd]
   (let [pwd (get env "PWD")
         start (if (and (= "." (str dir)) pwd (fs/absolute? pwd) (fs/exists? pwd) (fs/same-file? pwd cwd))
                 pwd
                 (.resolve (fs/path cwd) (str dir)))
         found (paths/find-up (str (fs/normalize start)) (paths/files-named file-names)
                              {:getenv #(get env %)
                               :getprop #(if (= "user.dir" %) (str cwd) (System/getProperty %))})]
     (when-let [{:keys [file problem]} (first (:refused found))]
       (throw (ex-info (str file " is " (case problem
                                          :group-writable "writable by its group"
                                          :world-writable "writable by everyone"
                                          :foreign-owner "owned by another user"
                                          (name problem))
                            ", so breto does not read it")
                       {:breto/problem :untrusted-project-file :file file :reason problem})))
     (:dir found))))

(defn- glob-dirs
  "The directories matching the glob `pattern`, an absolute path whose
  components after the first one holding *, ?, [ or { are matched against
  what exists."
  [pattern]
  (let [parts (str/split pattern #"/")
        fixed (take-while #(not (re-find #"[*?\[{]" %)) parts)
        rest-parts (drop (count fixed) parts)
        root (str/join "/" fixed)
        root (if (str/blank? root) "/" root)]
    (cond (empty? rest-parts) (when (fs/directory? root) [root])
          (fs/directory? root) (->> (fs/glob root (str/join "/" rest-parts) {:hidden true})
                                    (filter fs/directory?)
                                    (map str))
          :else [])))

(defn discover
  "The directories holding a project file among those `projects` names, each
  once whatever path names it: every directory matching a glob in :dirs, and
  every line the :command prints. Returns {:dirs :problems}, a problem for a
  command that fails, so a caller that deletes what no project uses can tell
  a failed listing from an empty one."
  [{:keys [dirs command]}]
  (let [listed (when (seq command)
                 (try
                   (let [{:keys [exit out err]} (proc/run-command command)]
                     (if (zero? exit)
                       {:dirs (remove str/blank? (map str/trim (str/split-lines out)))}
                       {:problems [(str (str/join " " command) " exited with " exit
                                        (when-not (str/blank? err) (str ": " (str/trim err))))]}))
                   (catch Exception e
                     {:problems [(str (str/join " " command) " could not run: " (ex-message e))]})))
        candidates (concat (mapcat (comp glob-dirs paths/expand-home) dirs) (:dirs listed))]
    {:dirs (->> candidates
                (filter #(and (fs/absolute? %) (fs/directory? %) (has-file? %)))
                (map #(str (fs/canonicalize %)))
                distinct
                sort
                vec)
     :problems (vec (:problems listed))}))

(defn files
  "The project files of `dir` that exist, shared before local."
  [dir]
  (filterv fs/regular-file? (candidates dir)))

(defn problems
  "What is wrong with the project or group data `data`, read from `label`."
  [data]
  (let [{:keys [packages env commands profiles limits menu on-enter]} data]
    (cond-> []
      (not (map? data)) (conj "a project file holds a map")
      (and (map? data) (seq (remove keys-allowed (keys data))))
      (conj (str "unknown keys " (str/join ", " (map pr-str (sort (remove keys-allowed (keys data)))))
                 "; a project file has :packages, :env, :commands, :profiles, :limits, :menu and :on-enter"))
      (and (some? packages) (not (and (vector? packages) (every? #(and (string? %) (not (str/blank? %))) packages))))
      (conj ":packages must be a vector of PKG, PKG@VERSION or @GROUP")
      (some? env) (into (command/env-problems env))
      (and (some? commands) (not (map? commands))) (conj ":commands maps names to commands")
      (map? commands) (into (mapcat (fn [[k v]] (command/problems k v)) commands))
      (some? profiles) (into (profile/problems profiles))
      (and (some? limits) (not (and (map? limits) (every? string? (keys limits)))))
      (conj ":limits maps command names to limits or false")
      (map? limits) (into (mapcat (fn [[k v]] (when-not (false? v)
                                                (map #(str "limits of " k ": " %) (command/limits-problems v))))
                                  limits))
      (and (some? menu) (not (boolean? menu))) (conj ":menu is true or false")
      (and (some? on-enter) (not (string? on-enter))) (conj ":on-enter names a command"))))

(defn read-file
  "The project data in the file `path`, validated."
  [path]
  (let [data (try (edn-text/read-file path)
                  (catch RuntimeException e
                    (throw (ex-info (str path " is not valid EDN: " (ex-message e))
                                    {:breto/problem :invalid-project :file (str path)
                                     :problems [(str "not valid EDN: " (ex-message e))]}))))]
    (when-let [ps (seq (problems data))]
      (throw (ex-info (str path ": " (str/join "; " ps))
                      {:breto/problem :invalid-project :file (str path) :problems (vec ps)})))
    data))

(defn merge-packages
  "The specs of `shared` with those of `local` over them: a local spec of a
  package or group the shared list names takes its place, and the others
  follow."
  [shared local]
  (let [key-of #(first (str/split % #"@(?=[^@]*$)" 2))
        key-of #(if (str/starts-with? % "@") % (key-of %))
        local-by (into {} (map (juxt key-of identity)) local)
        replaced (mapv #(get local-by (key-of %) %) shared)
        present (set (map key-of shared))]
    (into replaced (remove #(present (key-of %)) local))))

(defn- merge-groups
  "The :env and :commands of the groups `names`, in the order they are
  reached. Two groups giving one variable or command different values is an
  error, since neither has the better claim."
  [groups names]
  (let [used (registry/reached-groups groups names)
        _ (doseq [group-name used
                  :let [ps (problems (select-keys (get groups group-name) [:env :commands]))]
                  :when (seq ps)]
            (throw (ex-info (str "invalid group " group-name ": " (str/join "; " ps))
                            {:breto/problem :invalid-package :package group-name
                             :files (get-in groups [group-name :files]) :problems (vec ps)})))
        conflict (fn [what k owners]
                   (throw (ex-info (str "the groups " (str/join " and " owners) " define the " what " " k " differently")
                                   {:breto/problem :env-conflict :variable k :packages (vec owners)})))
        gather (fn [field what]
                 (reduce (fn [acc group-name]
                           (reduce (fn [acc [k v]]
                                     (if-let [[owner value] (get acc k)]
                                       (if (= value v) acc (conflict what k [owner group-name]))
                                       (assoc acc k [group-name v])))
                                   acc
                                   (get-in groups [group-name field])))
                         {}
                         used))]
    {:env (update-vals (gather :env "variable") second)
     :commands (update-vals (gather :commands "command") second)
     :files (registry/group-files groups names)}))

(defn- merge-limits
  "The :limits of `shared` with those of `local` over them, per command and
  per resource; false drops the limits of a command."
  [shared local]
  (merge-with (fn [a b] (if (and (map? a) (map? b)) (merge a b) b)) shared local))

(defn ignored-by-git?
  "Whether git ignores `file`: true or false inside a work tree, nil outside
  one or without git."
  [file]
  (try
    (let [{:keys [exit]} (bprocess/run ["git" "check-ignore" "--quiet" (str (fs/file-name file))]
                                       {:dir (str (fs/parent file))})]
      (case (long exit) 0 true 1 false nil))
    (catch Exception _ nil)))

(defn load-project
  "The project of `dir`: {:dir :files :packages :specs :env :commands :menu
  :on-enter :profiles :warnings}, the specs with groups expanded, :files the
  project files and the group files the project draws on, :env and
  :commands the groups' with the project's own over them, :limits the
  project files' adjustments of the commands' limits, and :profiles those of
  the local file over those of the shared one. `ignored?` tells whether git
  ignores a file, as ignored-by-git? does; a local file inside a work tree
  that git does not ignore is warned about."
  ([groups dir] (load-project groups dir ignored-by-git?))
  ([groups dir ignored?]
   (let [dir (str (fs/absolutize dir))
         shared-file (fs/path dir file-name)
         local-file (fs/path dir local-file-name)
         shared (when (fs/regular-file? shared-file) (read-file shared-file))
         local (when (fs/regular-file? local-file) (read-file local-file))
         _ (when-not (or shared local)
             (throw (ex-info (str "no " file-name " or " local-file-name " in " dir)
                             {:breto/problem :no-project :dir dir})))
         names (merge-packages (:packages shared []) (:packages local []))
         from-groups (merge-groups groups names)
         commands (merge (:commands from-groups) (:commands shared) (:commands local))
         limits (merge-limits (:limits shared) (:limits local))]
     {:dir dir
      :files (vec (concat (files dir) (:files from-groups)))
      :packages names
      :specs (registry/expand groups names)
      :env (merge (:env from-groups) (:env shared) (:env local))
      :commands commands
      :limits limits
      :profiles (profile/merge-profiles (:profiles shared) (:profiles local))
      :menu (get local :menu (get shared :menu true))
      :on-enter (get local :on-enter (:on-enter shared))
      :warnings (cond-> (vec (for [name (sort (keys limits)) :when (not (contains? commands name))]
                               (str "the :limits of " name " name no command of the project")))
                  (and local (false? (ignored? local-file)))
                  (conj (str local-file " is not ignored by git, so its host-local settings may be committed;"
                             " add " local-file-name " to .gitignore")))})))

(defn command-for
  "The command `name` of `project` resolved for `platform`: its :platforms
  entry over it, and the project's :limits for it over both, resource by
  resource, where false drops the limits. Nil when the project has no such
  command."
  [project name platform]
  (when-let [command (get-in project [:commands name])]
    (let [entry (get-in command [:platforms platform])
          override (get-in project [:limits name])
          limits (when-not (false? override)
                   (merge (:limits command) (:limits entry) override))]
      (cond-> (merge (dissoc command :platforms :limits) (dissoc entry :limits))
        (seq limits) (assoc :limits limits)))))

(defn run-order
  "The commands to run for `name`, its :depends first, each once, depth
  first, in the order the dependencies are listed."
  [project name platform]
  (letfn [(walk [[order seen] path n]
            (let [command (or (command-for project n platform)
                              (throw (ex-info (str "no command " n " in the project"
                                                   (when (seq path) (str ", which " (peek path) " depends on")))
                                              {:breto/problem :unknown-command :command n
                                               :known (sort (keys (:commands project)))})))]
              (when (some #{n} path)
                (throw (ex-info (str "the command " n " depends on itself: " (str/join " -> " (conj path n)))
                                {:breto/problem :invalid-project :problems [(str n " depends on itself")]})))
              (if (seen n)
                [order seen]
                (let [[order seen] (reduce #(walk %1 (conj path n) %2) [order seen] (:depends command))]
                  [(conj order [n command]) (conj seen n)]))))]
    (first (walk [[] #{}] [] name))))
