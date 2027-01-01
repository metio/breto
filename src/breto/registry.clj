;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.registry
  "Package definitions, one EDN file per package, read from the :registries
  directories. A breto binary carries the definitions of its release, which
  come before every directory. Groups are breto.groups."
  (:require [babashka.fs :as fs]
            [breto.cargo :as cargo]
            [breto.catalog :as catalog]
            [breto.edn-text :as edn-text]
            [breto.groups :as groups]
            [breto.package :as package]
            [breto.platform :as platform]
            [clojure.string :as str]))

(defn- read-file [[label file-name read]]
  (let [name (str (fs/strip-ext file-name))
        form (try (edn-text/read-text (read))
                  (catch java.io.IOException e
                    (throw (catalog/invalid "package" name [label] e)))
                  (catch RuntimeException e
                    (throw (ex-info (str "invalid package " (pr-str name) ": " label " is not valid EDN: " (ex-message e))
                                    {:breto/problem :invalid-package :package name :files [label]
                                     :problems [(str "not valid EDN: " (ex-message e))]}))))]
    (when-not (map? form)
      (throw (ex-info (str "invalid package " (pr-str name) ": " label " holds no map but " (pr-str form))
                      {:breto/problem :invalid-package :package name :files [label]
                       :problems [(str "holds no map but " (pr-str form))]})))
    (assoc form :name name ::files [label])))

(defn- normalize
  "The validated definition for `platform`, or an error naming the files it
  came from."
  [platform {files ::files :as pkg}]
  (try (package/normalize (dissoc pkg ::files) platform)
       (catch Exception e
         (throw (catalog/invalid "package" (:name pkg) files e)))))

(defn- origin
  "Where a definition's releases come from: its :source without the keys that
  only refine the lookup."
  [{:keys [source]}]
  (when (map? source) (not-empty (select-keys source package/source-kinds))))

(defn- layer
  "`pkg` merged over the definition `earlier` of the same name. A definition
  with :replace true stands alone. One whose :source names another project
  is a different tool under the same name, and merging the two would mix
  their keys, so it is refused. The :revoked maps of both are merged, so an
  overlay cannot drop a revocation without :replace true."
  [earlier pkg]
  (cond
    (nil? earlier) (dissoc pkg :replace)
    (:replace pkg) (dissoc pkg :replace)
    (and (origin pkg) (not= (origin earlier) (origin pkg)))
    (let [files (into (vec (::files earlier)) (::files pkg))]
      (throw (ex-info (str "conflicting package " (pr-str (:name pkg)) ": " (last files)
                           " has a different :source than " (str/join ", " (butlast files)))
                      {:breto/problem :invalid-package :package (:name pkg) :files files
                       :problems [(str (last files) " defines " (pr-str (origin pkg)) " while "
                                       (str/join ", " (butlast files)) " define " (pr-str (origin earlier))
                                       "; rename one of the files, or set :replace true in the later one"
                                       " to replace the earlier definition instead of merging over it")]})))
    :else (cond-> (-> (merge earlier pkg) (assoc ::files (into (vec (::files earlier)) (::files pkg))))
            (and (map? (:platforms earlier)) (map? (:platforms pkg)))
            (assoc :platforms (merge-with merge (:platforms earlier) (:platforms pkg)))
            (and (map? (:revoked earlier)) (map? (:revoked pkg)))
            (assoc :revoked (merge (:revoked earlier) (:revoked pkg))))))

(defn- layered
  "[definitions failed] after the catalog entry `entry` is read and merged
  over the definition of its name. A definition that does not read or merge,
  whatever that throws, is broken: the error goes under its name in `failed`, and a later file of
  that name merges over nothing it could trust, unless it stands alone with
  :replace true."
  [[acc failed] [label file-name :as entry]]
  (let [name (str (fs/strip-ext file-name))]
    (try (let [pkg (read-file entry)]
           (if (and (contains? failed name) (not (:replace pkg)))
             [acc failed]
             [(update acc name layer pkg) (dissoc failed name)]))
         (catch Exception e
           [(dissoc acc name)
            (assoc failed name (catalog/invalid "package" name (conj (vec (get-in acc [name ::files])) label) e))]))))

(defn load-registry
  "Package definitions from `builtin`, the files built into breto, and `dirs`,
  keyed by name. A definition in a later directory is merged over the one
  before it, so an overlay can change a single key of an upstream package, or
  replaces it with :replace true. An overlay's :platforms entries are merged
  key by key into those of the definition it is merged over. Every definition is resolved
  for `platform`. With `wanted`, a set of package names, only their files are
  read: a registry holds thousands of definitions, and reading one costs
  milliseconds, so a command that knows the packages it needs reads those.

  A definition that does not load is left out, and its error is kept in the
  metadata, where `broken` reads it and `lookup` throws it. A registry
  release can use a definition form that only a newer breto reads, and
  refusing the whole registry for it would also refuse the install of that
  newer breto. The metadata also holds the names of all definitions, read or
  not, which `lookup` offers for an unknown name; they are listed only then."
  ([builtin dirs platform] (load-registry builtin dirs platform nil))
  ([builtin dirs platform wanted]
   (let [keep? (if wanted
                 #(contains? wanted (str (fs/strip-ext %)))
                 (complement groups/group-name?))
         [merged failed] (reduce layered [{} (sorted-map)] (catalog/entries builtin dirs keep?))
         [resolved failed] (reduce-kv (fn [[acc failed] name pkg]
                                        (try [(assoc acc name (normalize platform pkg)) failed]
                                             (catch Exception e
                                               [acc (assoc failed name e)])))
                                      [{} failed]
                                      merged)]
     (with-meta resolved
       {::broken failed
        ::names (delay (sort (distinct (map (fn [[_ file-name]] (str (fs/strip-ext file-name)))
                                            (catalog/entries builtin dirs (complement groups/group-name?))))))}))))

(defn broken
  "The definitions `registry` left out because they do not load: package
  name -> the error that loading it threw, sorted by name."
  [registry]
  (or (::broken (meta registry)) (sorted-map)))

(defn- sample-version
  "A version `pkg` can render a release for without asking upstream."
  [pkg]
  (if (get-in pkg [:source :git])
    (cargo/git-version (apply str (repeat 40 "0")) "2026-01-02T03:04:05Z")
    "1.2.3"))

(defn- release-problems
  "What is wrong with the release the resolved definition `pkg` renders at a
  sample version: a download or checksum that is not fetched over https, or
  a command path that leaves the install directory."
  [pkg]
  (let [version (sample-version pkg)
        at (package/at pkg version)
        fetched (update-vals (package/fetched-vars at) #(if (:json %) "https://example.org/fetched" "20260101"))
        {:keys [url bins checksum-url]} (package/artifact at {:tag (str (:tag-prefix at) version) :version version
                                                              :fetched fetched})
        where (str (:name pkg) ": ")]
    (cond-> []
      (not (str/starts-with? url "https://"))
      (conj (str where "the download " url " is not fetched over https"))
      (and checksum-url (not (str/starts-with? checksum-url "https://")))
      (conj (str where "the checksum " checksum-url " is not fetched over https"))
      (not (or (seq bins) (= :tree (:layout at))))
      (conj (str where "it links no command"))
      (some #(or (str/starts-with? % "/") (str/includes? % "..")) (vals bins))
      (conj (str where "a command path leaves the install directory")))))

(defn validate
  "The problems of the registry directory `dir` on its own, one line each,
  without downloading anything: a file that cannot be read or is not valid EDN, a definition
  that is invalid on one of the platforms, renders an unusable release or
  links nothing on every platform, a group that is invalid or contains
  itself, and a group that pins a version a definition in `dir` revokes."
  [dir]
  (let [read (for [entry (catalog/entries nil [dir] (complement groups/group-name?))]
               (try {:pkg (read-file entry)}
                    (catch Exception e {:problem (ex-message e)})))
        packages (keep :pkg read)
        per-platform (for [pkg packages
                           p platform/known]
                       (try (let [resolved (normalize p pkg)]
                              {:name (:name pkg) :platform p :supported? (not (:unsupported resolved))
                               :problems (when-not (:unsupported resolved) (release-problems resolved))})
                            (catch Exception e
                              {:name (:name pkg) :platform p
                               :problems [(ex-message (catalog/invalid "package" (:name pkg) (::files pkg) e))]})))
        located (for [[problem results] (group-by first (for [r per-platform, problem (:problems r)]
                                                          [problem (:platform r)]))
                      :let [platforms (map second results)]]
                  (if (= (count platforms) (count platform/known))
                    problem
                    (str problem " (on " (str/join ", " (sort platforms)) ")")))
        unsupported (for [[name results] (group-by :name per-platform)
                          :when (not-any? :supported? results)
                          :when (every? (comp empty? :problems) results)]
                      (str name " has a release on no platform"))
        groups (groups/load-groups [dir])
        group-problems (distinct (concat (map ex-message (vals (groups/broken groups)))
                                         (keep #(try (groups/expand groups [%]) nil
                                                     (catch Exception e (ex-message e)))
                                               (sort (keys groups)))))
        defined (into {} (map (juxt :name identity)) packages)
        revoked (for [[group-name {:keys [members]}] (sort-by key groups)
                      spec members
                      :let [name (groups/package-of spec)
                            version (when (not= name spec) (subs spec (inc (count name))))
                            pkg (get defined name)]
                      :when (and version pkg)
                      :let [reason (some #(try (package/revocation (normalize % pkg) version)
                                               (catch Exception _ nil))
                                         (sort platform/known))]
                      :when reason]
                  (str "the group " group-name " pins " spec ", which is revoked: " reason))]
    (vec (concat (keep :problem read) located unsupported group-problems revoked))))

(defn lookup
  "The definition of `name`. A definition that did not load throws its own
  error, so a command naming it fails as it would have while loading."
  [registry name]
  (or (get registry name)
      (when-let [e (get (broken registry) name)]
        (throw (ex-info (ex-message e) (ex-data e) e)))
      (throw (ex-info (str "unknown package " name)
                      {:breto/problem :unknown-package :package name
                       :known (or (some-> (::names (meta registry)) deref) (sort (keys registry)))}))))

(def lock-file-name "breto.lock")

(defn load-locks
  "The entries of the breto.lock files of `dirs`, keyed by PKG@VERSION. An
  entry in a later directory replaces one of the same key."
  [dirs read-lock]
  (->> dirs
       (map #(fs/path % lock-file-name))
       (filter fs/regular-file?)
       (map #(:entries (read-lock (str %))))
       (apply merge {})))
