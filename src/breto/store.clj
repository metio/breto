;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.store
  (:require [babashka.fs :as fs]
            [breto.filelock :as filelock]
            [breto.sealed :as sealed]
            [breto.share :as share]
            [clojure.edn :as edn]
            [briko.fs :as bfs]
            [briko.paths :as paths]
            [briko.version :as version]
            [clojure.string :as str]))

(def ^:private current-link "current")

(defn segment!
  "`s` when it is usable as one directory name in the store, else throws. A
  name like .. or one with a slash would put a package or version outside of
  its directory, where deleting it deletes something else."
  [kind s]
  (when-not (and (string? s)
                 (re-matches #"[^/\x00-\x1f]+" s)
                 (not (str/starts-with? s "."))
                 (= s (str/trim s)))
    (throw (ex-info (str "unusable " (name kind) " " (pr-str s))
                    {:breto/problem :unsafe-name :kind kind :value (str s)})))
  s)

(defn package-dir [{:keys [store]} name]
  (fs/path store (segment! :package name)))

(defn version-dir [config name version]
  (fs/path (package-dir config name) (segment! :version version)))

(defn installed-packages [{:keys [store]}]
  (if (fs/directory? store)
    (->> (fs/list-dir store)
         (filter fs/directory?)
         (map (comp str fs/file-name))
         sort)
    []))

(declare read-meta)

(defn- installed-millis
  "The install time recorded in a version's metadata, as epoch milliseconds,
  or nil when there is none that parses."
  [config name version]
  (when-let [installed (:installed (read-meta config name version))]
    (try (.toEpochMilli (java.time.Instant/parse installed))
         (catch Exception _ nil))))

(defn versions
  "Installed versions of package `name`, most recently installed first. Hidden
  entries are staging directories and symlinks are activation markers. The
  install time is the `:installed` instant of the version's metadata; the
  directory's mtime stands in for a version installed without one, although
  activation changes it when it writes into the version."
  [config name]
  (let [dir (package-dir config name)]
    (if (fs/directory? dir)
      (->> (fs/list-dir dir)
           (filter #(fs/directory? % {:nofollow-links true}))
           (remove #(str/starts-with? (str (fs/file-name %)) "."))
           (map (fn [p]
                  (let [version (str (fs/file-name p))]
                    {:version version
                     :modified (or (installed-millis config name version)
                                   (.toMillis (fs/last-modified-time p)))})))
           (sort-by :modified >))
      [])))

(defn installed?
  "Whether `version` is installed with every one of `paths` present. A
  directory missing one of them is treated as not installed."
  [config name version paths]
  (let [dir (version-dir config name version)]
    (and (fs/directory? dir)
         (every? #(fs/exists? (fs/path dir %)) paths))))

(defn current-version
  "The active version of `name`: the target of its `current` link."
  [config name]
  (let [current (fs/path (package-dir config name) current-link)]
    (when (fs/sym-link? current)
      (str (fs/file-name (fs/read-link current))))))

(defn staged?
  "Whether `path` is a file or link another breto process is still preparing:
  briko.fs's staging name, or the `.<name>.<uuid>.breto` name an earlier
  breto staged under, which a breto of that release still running beside
  this one writes."
  [path]
  (let [file-name (str (fs/file-name path))]
    (or (bfs/staged? path)
        (and (str/starts-with? file-name ".") (str/ends-with? file-name ".breto")))))

(defn link!
  "Points `link` at `target`, swapping out the link, or the file, at its place
  in one rename, and creates its directory. Links are rebuilt by the next
  install or env, so the directory is not forced to disk."
  [link target]
  (fs/create-dirs (fs/parent (fs/path link)))
  (bfs/replace-symlink! (str link) (str target) {:replace-file? true :fsync? false}))

(defn- points-into?
  "Whether `link` is a symlink whose target lies in `dir`. Both sides are
  canonicalised, so a link made under another spelling of the store counts,
  and canonicalising tolerates a missing tail, so a link whose target is gone
  counts too."
  [dir link]
  (and (fs/sym-link? link)
       (fs/starts-with? (fs/canonicalize (fs/path (fs/parent link) (fs/read-link link)))
                        (fs/canonicalize dir))))

(defn share-links-into
  "The man page, completion and desktop entry links that point into the store
  directory of `name`."
  [config name]
  (let [dir (package-dir config name)]
    (->> (share/link-dirs config)
         (filter fs/directory?)
         (mapcat fs/list-dir)
         (filter #(points-into? dir %))
         (map str)
         sort)))

(defn link-share!
  "Links the man pages, completions and desktop entry of `version` of `pkg`
  and removes the package's links whose target is gone. A file that breto
  did not link is left alone; returns a sentence for each."
  [config pkg version]
  (let [dir (package-dir config (:name pkg))
        wanted (share/links config pkg (version-dir config (:name pkg) version) (fs/path dir current-link))]
    (doseq [link (share-links-into config (:name pkg))
            :when (not (fs/exists? link))]
      (fs/delete link))
    (doall
     (for [[link target] wanted
           :let [taken? (and (fs/exists? link {:nofollow-links true}) (not (points-into? dir link)))]
           :when (or taken? (do (link! link target) false))]
       (str link " exists and was not linked by breto, so " (:name pkg) " leaves it alone")))))

(defn activate!
  "Makes `version` the one that `current`, the binaries, any extra links, the
  man pages, the completions and the desktop entry of the package resolve to. Links in the bin
  directory to commands `version` lacks are removed. A command or link may
  replace a link into the store, so the package listed last wins, but
  nothing else. Returns warnings about the files left in the way and about a
  desktop entry that could not be written or removed."
  [config {:keys [name links] :as pkg} bin-paths version]
  (let [dir (package-dir config name)
        current (fs/path dir current-link)
        extra (set (map #(paths/expand-home (str %)) (keys links)))
        claim! (fn [link target]
                 (if (and (fs/exists? link {:nofollow-links true}) (not (points-into? (fs/parent dir) link)))
                   (str link " exists and was not linked by breto, so " name " leaves it alone")
                   (do (link! link target) nil)))
        _ (link! current version)
        desktop-warning (share/write-desktop! config pkg (version-dir config name version) current bin-paths
                                              #(fs/path (:bin-dir config) %))]
    (when (fs/directory? (:bin-dir config))
      (doseq [link (fs/list-dir (:bin-dir config))
              :when (and (points-into? dir link)
                         (not (contains? bin-paths (str (fs/file-name link))))
                         (not (extra (str link))))]
        (fs/delete link)))
    (-> (vec (keep identity (concat [desktop-warning]
                                    (for [[link path] bin-paths]
                                      (claim! (fs/path (:bin-dir config) link) (fs/path current path)))
                                    (for [[link path] links]
                                      (claim! (fs/path (paths/expand-home (str link))) (fs/path current path))))))
        (into (link-share! config pkg version)))))

(defn previous-version
  "The newest of `versions` older than `active`, or nil."
  [versions active]
  (->> versions
       (filter #(version/older? % active))
       (sort version/compare)
       last))

(defn gc-candidates
  "Versions to delete when keeping the `keep` most recent; the active version
  is never a candidate."
  [versions current keep]
  (->> versions
       (drop keep)
       (map :version)
       (remove #{current})))

(defn- meta-file [config name version]
  (fs/path (package-dir config name) (str ".meta-" (segment! :version version) ".edn")))

(defn write-meta!
  "Records what is known about an installed version, such as the hash of the
  download it came from, beside its directory."
  [config name version m]
  (bfs/atomic-write! (fs/absolutize (meta-file config name version)) (pr-str m)))

(defn read-meta [config name version]
  (let [file (meta-file config name version)]
    (when (fs/exists? file)
      (edn/read-string (slurp (str file))))))

(defn remove-version! [config name version]
  (sealed/delete-tree! (version-dir config name version))
  (fs/delete-if-exists (meta-file config name version)))

(defn- resolves-into? [dir link]
  (and (fs/sym-link? link)
       (fs/starts-with? (fs/canonicalize (fs/path (fs/parent link) (fs/read-link link))) dir)))

(defn links-into
  "The links in the bin directory, among `extra-links`, and among the man page
  and completion links that resolve into the store directory of `name`,
  whatever definition created them."
  [config name extra-links]
  (let [dir (fs/canonicalize (package-dir config name))
        bin-dir (:bin-dir config)]
    (->> (concat (->> (concat (when (fs/directory? bin-dir) (fs/list-dir bin-dir))
                              (map #(fs/path (paths/expand-home (str %))) extra-links))
                      (filter #(resolves-into? dir %))
                      (map str))
                 (share-links-into config name))
         distinct
         sort)))

(defn deactivate!
  "Deletes `links` and the `current` link of `name`, leaving its installed
  versions in place with none of them active."
  [config name links]
  (run! fs/delete links)
  (fs/delete-if-exists (fs/path (package-dir config name) current-link)))

(defn uninstall!
  "Deletes `links`, then the store directory of `name`. Links go first so none
  is left pointing at a deleted file."
  [config name links]
  (run! fs/delete links)
  (sealed/delete-tree! (package-dir config name)))

(defn prune-candidates
  "Installed packages the configuration does not list."
  [installed configured]
  (remove (set configured) installed))

(def work-prefix ".work-")

(defn hold!
  "Locks the work directory `dir` until the returned channel is closed."
  [dir]
  (filelock/hold! dir))

(defn abandoned?
  "Whether no running process holds the work directory `dir`. One without a
  lock file counts only once it is an hour old, since its install may be
  about to take the lock."
  [dir]
  (if (fs/exists? (fs/path dir filelock/lock-file))
    (not (filelock/held? dir))
    (< (.toMillis (fs/last-modified-time dir))
       (- (System/currentTimeMillis) (* 60 60 1000)))))

(defn leftovers
  "Work directories in the store directory of `name` that no running install
  holds, left behind by an install that was killed. Staging directories of
  older breto versions sit beside them and carry no lock."
  [config name]
  (let [dir (package-dir config name)]
    (if (fs/directory? dir)
      (->> (fs/list-dir dir)
           (filter #(re-find #"^\.(work|staging)-" (str (fs/file-name %))))
           (filter abandoned?)
           (map str)
           sort)
      [])))

(defn with-store-lock
  "Runs `f` holding the lock of the store, so two breto runs never change it at
  once. When another run holds it, `on-wait` is called with that run's process
  id and `f` runs once the lock is free."
  [{:keys [store]} on-wait f]
  (filelock/with-lock store on-wait f))
