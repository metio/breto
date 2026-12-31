;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.lockfile
  "The lock file: the active version and download hash of each configured
  package, one package per line so changes read well in version control.
  Comment lines at the top of an existing file, such as a license header,
  are kept when it is rewritten. The hashes of a download that differs by
  platform are under :platforms, one entry per platform; a package built or
  resolved on the machine has one set at the top level for all. A package
  built with go records the h1: hash of its module as :sum, and of each extra
  module it links in under :modules, with the version it was built from."
  (:require [babashka.fs :as fs]
            [breto.edn-text :as edn-text]
            [breto.package :as package]
            [breto.store :as store]
            [briko.fs :as bfs]
            [clojure.string :as str]))

(defn- split-header
  "The leading comment and blank lines of `text`, and the rest."
  [text]
  (let [lines (str/split-lines (or text ""))
        header (take-while #(or (str/blank? %) (str/starts-with? (str/triml %) ";")) lines)]
    [(str/join "\n" header) (str/join "\n" (drop (count header) lines))]))

(defn parse
  "{:header text :entries {name entry}} from the text of a lock file."
  [text]
  (let [[header body] (split-header text)
        entries (if (str/blank? body) {} (edn-text/read-text body))]
    (when-not (map? entries)
      (throw (ex-info "the lock file does not hold a map" {:breto/problem :lockfile-format})))
    {:header header :entries entries}))

(defn read-lock
  "The lock file at `path`; a missing file is an empty one."
  [path]
  (if (fs/exists? path)
    (let [invalid (fn [e]
                    (ex-info (str "the lock file " path " is not valid EDN: " (ex-message e))
                             {:breto/problem :lockfile-format :path (str path) :error (ex-message e)}))]
      (try (parse (slurp (str path)))
           (catch clojure.lang.ExceptionInfo e
             (throw (if (edn-text/refusal? e)
                      (invalid e)
                      (ex-info (ex-message e) (assoc (ex-data e) :path (str path))))))
           (catch RuntimeException e (throw (invalid e)))))
    {:header "" :entries {}}))

(defn- shared? [pkg]
  (or (nil? pkg) (contains? package/neutral-kinds (package/source-kind pkg))))

(def ^:private hash-keys [:sha256 :hash-kind :sum :modules :asset :exclude-newer])

(defn- migrated
  "`entry` with hashes at its top level moved to linux-x86_64 when `pkg`
  differs by platform: lock files written before every platform had its own
  entry kept the hashes of linux-x86_64 there."
  [entry pkg]
  (if (and (not (shared? pkg)) (some #(contains? entry %) hash-keys))
    (-> (apply dissoc entry hash-keys)
        (update-in [:platforms "linux-x86_64"] #(merge (select-keys entry hash-keys) %)))
    entry))

(defn hashes
  "The keys of `entry` that pin the download of `pkg` on the platform it was
  resolved for, or nil."
  [entry pkg]
  (if (shared? pkg)
    (not-empty (dissoc entry :platforms))
    (get-in (migrated entry pkg) [:platforms (:platform pkg)])))

(defn with-hashes
  "`entry` with `hashes` as the keys pinning the download of `pkg` on its
  platform, keeping those of the other platforms."
  [entry pkg hashes]
  (if (shared? pkg)
    (merge (select-keys entry [:version :platforms]) hashes)
    (assoc-in (migrated (or entry {}) pkg) [:platforms (:platform pkg)] hashes)))

(defn expectations
  "The install! options that make an install check the lock file `hashes`."
  [{:keys [sha256 hash-kind sum modules exclude-newer]}]
  (cond-> {}
    hash-kind (assoc :hash-kind hash-kind)
    sha256 (assoc :expect-sha256 sha256)
    sum (assoc :expect-sum sum)
    modules (assoc :expect-modules modules)
    exclude-newer (assoc :exclude-newer exclude-newer)))

(defn- modules-text [modules]
  (str "{" (str/join " " (for [[path {:keys [version sum]}] (sort-by key modules)]
                           (str (pr-str path) " {:version " (pr-str version) " :sum " (pr-str sum) "}")))
       "}"))

(defn- fields [{:keys [version sha256 hash-kind sum modules asset exclude-newer]}]
  (str/join " " (remove nil? [(when version (str ":version " (pr-str version)))
                              (when sha256 (str ":sha256 " (pr-str sha256)))
                              (when hash-kind (str ":hash-kind " (pr-str hash-kind)))
                              (when sum (str ":sum " (pr-str sum)))
                              (when (seq modules) (str ":modules " (modules-text modules)))
                              (when asset (str ":asset " (pr-str asset)))
                              (when exclude-newer (str ":exclude-newer " (pr-str exclude-newer)))])))

(defn- entry-line [name {:keys [platforms] :as entry}]
  (str (pr-str name) " {"
       (str/join " " (remove str/blank?
                             [(fields entry)
                              (when (seq platforms)
                                (str ":platforms {"
                                     (str/join " " (for [[p hashes] (sort-by key platforms)]
                                                     (str (pr-str p) " {" (fields hashes) "}")))
                                     "}"))]))
       "}"))

(defn render [{:keys [header entries]}]
  (let [lines (map (fn [[name entry]] (entry-line name entry)) (sort-by key entries))]
    (str (when-not (str/blank? header) (str header "\n"))
         "{" (str/join "\n " lines) "}\n")))

(defn snapshot
  "The entries for the configured `names` given the store: the active version
  of each with the hash, or module sum, recorded when it was installed,
  placed for the platform `registry` resolves its package for. A package not
  active here keeps its old entry unless that version is revoked, and the
  hash of a version installed before hashes were recorded stays. The kind of a
  hash comes from wherever the hash does. Another platform's hashes stay
  while the version does. A package `registry` does not define keeps its old
  entry as it is: only the definition tells whether its hashes differ by
  platform."
  ([config names old] (snapshot config nil names old))
  ([config registry names old]
   (into {}
         (keep (fn [name]
                 (let [active (store/current-version config name)
                       previous (get old name)
                       pkg (get registry name)]
                   (cond
                     (and registry (nil? pkg))
                     (when previous [name previous])

                     active
                     (let [{:keys [sha256 hash-kind sum modules asset exclude-newer]} (store/read-meta config name active)
                           kept-entry (when (= active (:version previous)) previous)
                           kept (hashes kept-entry pkg)]
                       [name (with-hashes (assoc (or kept-entry {}) :version active) pkg
                               (cond-> {}
                                 (or sha256 (:sha256 kept)) (assoc :sha256 (or sha256 (:sha256 kept)))
                                 (if sha256 hash-kind (:hash-kind kept)) (assoc :hash-kind (if sha256 hash-kind (:hash-kind kept)))
                                 (or sum (:sum kept)) (assoc :sum (or sum (:sum kept)))
                                 (if sum modules (:modules kept)) (assoc :modules (if sum modules (:modules kept)))
                                 (or asset (:asset kept)) (assoc :asset (or asset (:asset kept)))
                                 (or exclude-newer (:exclude-newer kept)) (assoc :exclude-newer (or exclude-newer (:exclude-newer kept)))))])
                     (and previous (not (package/revocation pkg (:version previous))))
                     [name previous]))))
         names)))

(defn write-text!
  "Replaces the lock file at `path` with `text` in one rename. A symbolic link
  at `path` is followed and its target replaced, so a lock file kept in
  another checkout and linked into place goes on receiving the updates."
  [path text]
  (bfs/atomic-write! (fs/absolutize path) text {:symlink :follow}))

(defn write!
  "Rewrites the lock file at `path` from the store, keeping its header. The
  file is replaced in one rename, and left alone when its content would not
  change, so a command that changed nothing leaves no trace in a checkout.
  Returns whether it wrote the file."
  ([path config] (write! path config nil))
  ([path config registry]
   (let [{:keys [header entries]} (read-lock path)
         text (render {:header header :entries (snapshot config registry (:packages config) entries)})]
     (when-not (and (fs/exists? path) (= text (slurp (str path))))
       (fs/create-dirs (fs/parent (fs/absolutize path)))
       (write-text! path text)
       true))))

(defn locked-entry
  "The entry of `name` for an install from the lock file at `path`."
  [path name]
  (when-not (fs/exists? path)
    (throw (ex-info (str "there is no lock file at " path)
                    {:breto/problem :no-lockfile :path (str path)})))
  (or (get (:entries (read-lock path)) name)
      (throw (ex-info (str name " is not in the lock file " path)
                      {:breto/problem :not-locked :package name :path (str path)}))))
