;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.install
  (:require [briko.version :as version]
            [babashka.fs :as fs]
            [breto.archive :as archive]
            [breto.cargo :as cargo]
            [breto.checksum :as checksum]
            [breto.coursier :as coursier]
            [breto.github :as github]
            [breto.ghcup :as ghcup]
            [breto.golang :as golang]
            [breto.npm :as npm]
            [breto.openpgp :as openpgp]
            [breto.platform :as platform]
            [breto.pypi :as pypi]
            [breto.released :as released]
            [breto.report :as report]
            [breto.sealed :as sealed]
            [breto.log :as log]
            [breto.package :as package]
            [breto.share :as share]
            [breto.signature :as signature]
            [breto.source :as source]
            [breto.store :as store]
            [breto.texlive :as texlive]
            [clojure.string :as str]))

(defn- kept-resolution
  "The mismatch `e` of the resolution `file` that breto built for `name` at
  `version`, after copying the file to the state directory, where it outlives
  the work directory for a comparison with the locked one."
  [name version file e]
  (let [dir (fs/path (report/state-dir) "resolutions" (str name "@" version))
        kept (fs/path dir (fs/file-name file))]
    (fs/create-dirs dir)
    (fs/copy file kept {:replace-existing true})
    (ex-info (ex-message e) (assoc (ex-data e) :kept (str kept)) e)))

(defn resolve-release
  "The tag and version to install: the requested `version`, or the newest one
  neither `:skip` nor `:revoked` names. Every install and every lock file
  hash resolves its release here, so a revoked version fails before anything
  of it is downloaded. Of a repository breto.pins names, the newest one is the
  newest a release manifest lists, given the :active version and whether it
  was :recorded? as listed, see breto.released/newest; `:manifest? false`
  leaves the manifests out."
  ([pkg io version] (resolve-release pkg io version nil))
  ([pkg io version {:keys [manifest?] :or {manifest? true} :as opts}]
   (package/revoked! pkg version)
   (let [release (cond
                   version {:tag (package/tag-of-version (package/at pkg version) version) :version version}
                   manifest? (released/newest pkg io opts)
                   :else (source/newest pkg io))]
     (package/revoked! pkg (:version release))
     (if (:fetched release)
       release
       (source/fetch-vars (package/at pkg (:version release)) io release)))))

(defn activity
  "What `resolve-release` needs to know of the active `version` of the package
  `name`, nil when there is none: the version, and whether a release manifest
  listed it when it was installed."
  [config name version]
  {:active version
   :recorded? (boolean (when version (:manifest (store/read-meta config name version))))})

(defn github-asset?
  "Whether `artifact` is an asset of a GitHub release of `pkg`, so the
  GitHub API knows its digest."
  [pkg artifact]
  (when-let [repo (get-in pkg [:source :github])]
    (str/starts-with? (:url artifact) (str "https://github.com/" repo "/releases/download/"))))

(defn- listed-hash
  "The hash the checksum document `text` of `artifact` gives its asset: the
  value at the artifact's :checksum-path of a JSON document, the one match of
  its :checksum-match in a text document, else its entry in a checksum
  listing, which in a `signed?` document must name the asset."
  ([artifact text] (listed-hash artifact text false))
  ([artifact text signed?]
   (let [{:keys [asset url checksum-url checksum-path checksum-match]} artifact]
     (or (cond
           checksum-path (checksum/json-expected checksum-url text checksum-path)
           checksum-match (checksum/text-expected checksum-url text checksum-match asset)
           :else (checksum/expected text asset url {:named? signed?}))
         (throw (ex-info (cond
                           checksum-path (str "no hash for " asset " at " (pr-str checksum-path) " in " checksum-url)
                           checksum-match (str "nothing in " checksum-url " matches the checksum pattern for " asset)
                           :else (str "no entry for " asset " in " checksum-url))
                         (cond-> {:breto/problem :checksum-entry-missing :url checksum-url :asset asset
                                  :entries (when-not (or checksum-path checksum-match) (checksum/listed-names text))}
                           checksum-match (assoc :pattern checksum-match))))))))

(defn expected-hash
  "The hash a download must match: the digest GitHub recorded for a release
  asset, else the entry in the package's checksum file, else nil. A failed
  GitHub lookup only falls through when a checksum file can stand in."
  [pkg io release artifact]
  (or (when (github-asset? pkg artifact)
        (try
          (github/asset-digest (github/release io (get-in pkg [:source :github]) (:tag release))
                               (:asset artifact))
          (catch clojure.lang.ExceptionInfo e
            (when-not (:checksum-url artifact)
              (throw e)))))
      (when-let [url (:checksum-url artifact)]
        (listed-hash artifact ((:get-text io) url {})))))

(defn- unstartable
  "The program an IOException of babashka.process or java.lang.ProcessBuilder
  says could not start, or nil when it reports something else."
  [e]
  (second (re-find #"^Cannot run program \"([^\"]*)\"" (str (ex-message e)))))

(defn with-stage
  "Runs `f`, adding `stage` and `context` to anything it throws. Data from the
  failure itself wins, so the innermost stage is the one reported. Any other
  IOException is a file operation that failed, except one saying a program
  could not start."
  [stage context f]
  (try
    (f)
    (catch clojure.lang.ExceptionInfo e
      (throw (ex-info (ex-message e) (merge context {:stage stage} (ex-data e)) e)))
    (catch java.io.IOException e
      (throw
       (if-let [program (unstartable e)]
         (ex-info (str program " could not start: " (ex-message e))
                  (merge context {:stage stage :breto/problem :cannot-start :program program :error (ex-message e)})
                  e) (ex-info (str (or (ex-message e) (.getName (class e))))
                      (merge context {:stage stage :breto/problem :filesystem
                                      :exception (.getName (class e)) :path (ex-message e)})
                      e))))))

(defn- staged
  "Reports `stage` to the progress callback of `io`, if any, then runs `f`
  within it."
  [io stage context f]
  (when-let [progress (:progress io)]
    (progress {:type :stage :stage stage}))
  (with-stage stage context f))

(defn- signed-checksum!
  "Downloads the checksum file a signature covers into `work`, so the bytes
  cosign checks are the ones the expected hash is read from."
  [io artifact work context]
  (let [file (fs/path work ".checksums")]
    (staged io :verify context #((:download! io) (:checksum-url artifact) file))
    file))

(defn- which [io]
  (or (:which io) #(some-> (fs/which %) str)))

(defn- now-seconds
  "The current time in seconds, from the io's :now when it has one."
  [io]
  ((or (:now io) #(quot (System/currentTimeMillis) 1000))))

(defn- verify-signature!
  "Checks the release's signature over `target`, returning :checked: an
  OpenPGP signature in process against the key the definition pins, a
  sigstore bundle with cosign. Without any cosign, a package that provides
  cosign itself is installed on its checksum alone and :bootstrap is
  returned; any other package with a sigstore signature fails."
  [config io pkg artifact target work context]
  (let [sig (:signature artifact)
        bundle (fs/path work ".bundle.sigstore.json")
        cosign (when-not (:openpgp sig) (signature/locate config (which io)))]
    (staged io :signature context
      #(cond
         (:openpgp sig)
         (let [file (fs/path work ".signature.asc")
               {:keys [key fingerprint]} (:openpgp sig)]
           ((:download! io) (:bundle-url sig) file)
           (openpgp/verify! key fingerprint (fs/read-all-bytes file) target (now-seconds io)
                            (assoc context :signed (str (fs/file-name target)) :bundle-url (:bundle-url sig)))
           :checked)

         cosign
         (do ((:download! io) (:bundle-url sig) bundle)
             (signature/verify! (:run io) cosign sig target bundle
                                (assoc context :signed (str (fs/file-name target)) :bundle-url (:bundle-url sig)))
             :checked)

         (signature/provides-cosign? artifact)
         :bootstrap

         :else
         (throw (ex-info (str (or (:cosign config) "cosign") " is not installed, so the signature of " (:name pkg)
                              " cannot be checked")
                         (assoc context :breto/problem :signature-tool :cosign (or (:cosign config) "cosign")
                                :missing true :bin-dir (:bin-dir config))))))))

(defn- fetch!
  "Downloads and verifies the artifact into `work`, returning the file and
  whether a signature was verified. `listed` is what breto.released/listed!
  returned for the release; its hash holds whatever the definition says of
  :verify. A release that needs a manifest and comes without `listed` is
  refused unless `manifest?` is false, so no caller can leave the lookup out."
  [config pkg io release artifact work {:keys [verify? manifest? listed]} context]
  (when (and manifest? (not listed) (released/required io pkg release))
    (throw (ex-info (str (:name pkg) " " (:version release) " was not looked up in the release manifests")
                    (assoc context :stage :verify :breto/problem :manifest-unchecked))))
  (let [file (fs/path work (:asset artifact))
        sig (:signature artifact)
        outcome (volatile! nil)]
    (staged io :download context #((:download! io) (:url artifact) file))
    (when listed
      (staged io :verify context
        #(checksum/verify! file (:asset artifact)
                           (released/asset-hash! io listed (:asset artifact) (fs/path work ".manifest-checksums")))))
    (when verify?
      (let [checksums (when (= :checksum (:of sig)) (signed-checksum! io artifact work context))
            signature (when (and sig (not (map? (:of sig))))
                        (verify-signature! config io pkg artifact (or checksums file) work
                                           (assoc context :signed-what (if checksums :checksum :asset))))]
        (vreset! outcome signature)
        (when (or checksums (not listed))
          (staged io :verify context
            #(if-let [want (if checksums
                             (listed-hash artifact (slurp (str checksums)) true)
                             (expected-hash pkg io release artifact))]
               (checksum/verify! file (:asset artifact) want)
               (throw (ex-info (str (:name pkg) ": nothing to verify " (:asset artifact)
                                    " against; GitHub has no digest for it and the package names no :checksum."
                                    " Mark the release {:verify false} in :history, or use --no-verify once.")
                               {:breto/problem :no-checksum :package (:name pkg) :asset (:asset artifact)})))))))
    {:file file :signed? (= :checked @outcome) :bootstrap? (= :bootstrap @outcome)}))

(defn- listed!
  "What a release manifest lists for `release` of `pkg`, or nil when it needs
  none. Throws when it needs one and is not listed."
  [io pkg release context]
  (when-let [required (with-stage :verify context #(released/required io pkg release))]
    (staged io :verify context #(released/listed! io pkg (:version release) required))))

(defn download-hash!
  "Downloads and verifies the release `version` of `pkg` without placing it,
  returning {:sha256 :asset}. This is how a lock file pins the download of a
  platform other than the one breto runs on. A signature over a file inside
  the archive is checked when that platform installs it, since this one
  does not unpack it. `:manifest? false` skips the release manifest a pinned
  repository needs, and :warnings then says so."
  ([config io pkg version] (download-hash! config io pkg version nil))
  ([config io pkg version {:keys [manifest?] :or {manifest? true}}]
   (let [context {:package (:name pkg) :repo (package/repo pkg) :source (:source pkg) :platform (:platform pkg)}
         _ (when (:unsupported pkg)
             (throw (ex-info (str (:name pkg) " has no release for " (:platform pkg))
                             (assoc context :stage :resolve :breto/problem :unsupported-platform
                                    :supported (:supported pkg)))))
         release (staged io :resolve context #(resolve-release pkg io version {:manifest? manifest?}))
         pkg (package/at pkg (:version release))
         artifact (package/artifact pkg release)
         context (assoc context :version (:version release) :tag (:tag release) :asset (:asset artifact)
                        :url (:url artifact) :checksum-url (:checksum-url artifact))
         listed (when manifest? (listed! io pkg release context))
         package-dir (store/package-dir config (:name pkg))
         _ (fs/create-dirs package-dir)
         work (fs/create-temp-dir {:dir package-dir :prefix store/work-prefix})
         lock (store/hold! work)]
     (try
       (let [{:keys [file]} (if (= :texlive (package/source-kind pkg))
                              (staged io :verify context
                                #(texlive/manifest! io pkg work (:verify pkg true) (now-seconds io) context))
                              (fetch! config pkg io release artifact work
                                      {:verify? (:verify pkg true) :manifest? manifest? :listed listed} context))]
         (cond-> {:sha256 (checksum/digest "SHA-256" file) :asset (:asset artifact)}
           (and (not manifest?) (released/skipped? io pkg release)) (assoc :warnings [released/skipped-warning])))
       (finally
         (sealed/delete-tree! work)
         (.close lock))))))

(defn- record-upstream-hash!
  "Records the hash upstream publishes for an installed version that has none
  yet, which is the hash its verified download had to match. Returns it, or
  nil when there is none or the lookup fails, so a later run tries again."
  [config pkg io release artifact]
  (let [meta (store/read-meta config (:name pkg) (:version release))]
    (when-not (:sha256 meta)
      (when-let [sha256 (try (expected-hash pkg io release artifact)
                             (catch Exception e
                               (log/debug "no upstream hash for" (:name pkg) (:version release) (ex-message e))
                               nil))]
        (store/write-meta! config (:name pkg) (:version release)
                           (merge meta {:sha256 sha256 :asset (:asset artifact) :sha256-source :upstream}))
        sha256))))

(defn- record-download-hash!
  "Records the hash of a fresh download of the asset of an installed version
  that has no hash yet and whose upstream publishes none, so the lock file
  pins the bytes this machine trusts. Returns it, or nil when the download
  fails, so a later run tries again."
  [config pkg io release artifact manifest? context]
  (let [meta (store/read-meta config (:name pkg) (:version release))
        package-dir (store/package-dir config (:name pkg))]
    (when-not (:sha256 meta)
      (let [work (fs/create-temp-dir {:dir package-dir :prefix store/work-prefix})
            lock (store/hold! work)]
        (try
          (let [{:keys [file]} (fetch! config pkg io release artifact work {:manifest? manifest?} context)
                sha256 (checksum/digest "SHA-256" file)]
            (store/write-meta! config (:name pkg) (:version release)
                               (merge meta {:sha256 sha256 :asset (:asset artifact) :sha256-source :download}))
            sha256)
          (catch Exception e
            (log/debug "could not download" (:asset artifact) "to hash it:" (ex-message e))
            nil)
          (finally
            (sealed/delete-tree! work)
            (.close lock)))))))

(defn- tree-file!
  "`path` below `root` when it resolves to a regular file inside `root`,
  following links within it; throws :path-missing otherwise, so a link in an
  archive cannot make breto read or chmod a file outside of it."
  [pkg artifact root path]
  (let [file (fs/path root path)]
    (when-not (share/inside-file? root file)
      (throw (ex-info (str (:name pkg) ": " path " is not in " (:asset artifact))
                      {:breto/problem :path-missing :package (:name pkg) :path path
                       :asset (:asset artifact) :strip (:strip pkg)
                       :listing (archive/listing root 200)})))
    file))

(defn- keep-share-files!
  "Copies the man pages, shipped completions and desktop icon of `pkg` from
  `unpacked` to the same paths under `dest`. A completion file or icon the
  definition names must exist; a man page glob may match nothing."
  [pkg artifact unpacked dest]
  (doseq [path (share/shipped-files pkg)]
    (tree-file! pkg artifact unpacked path))
  ;; a link in the archive that leads out of it is skipped, so a man page
  ;; glob never copies a file of this machine into the store
  (doseq [pattern (share/kept-files pkg)
          file (fs/glob unpacked pattern)
          :when (share/inside-file? unpacked file)
          :let [target (fs/path dest (fs/relativize unpacked file))]]
    (fs/create-dirs (fs/parent target))
    (fs/copy file target {:replace-existing true})))

(defn- share!
  "Generates the completions of the active `version` that a command prints,
  then links its man pages and completions. Returns the warnings of both."
  [config io pkg version]
  (let [command (share/command pkg)
        program (when command (fs/path (:bin-dir config) command))
        generated (when (and (:run-hook io) program (fs/executable? program))
                    (share/generate! config pkg program (store/version-dir config (:name pkg) version) (:run-hook io)))]
    (concat generated (store/link-share! config pkg version))))

(defn- place!
  "Copies what `pkg` keeps from the unpacked archive into `dest`."
  [{:keys [layout] :as pkg} artifact unpacked dest]
  (if (= :tree layout)
    (do (fs/move unpacked dest)
        (doseq [path (share/shipped-files pkg)]
          (tree-file! pkg artifact dest path)))
    (do (fs/create-dirs dest)
        (doseq [[path stored] (package/stored-files pkg artifact)]
          (fs/copy (tree-file! pkg artifact unpacked path) (fs/path dest stored)))
        (keep-share-files! pkg artifact unpacked dest)))
  (doseq [path (distinct (vals (package/bin-paths pkg artifact)))]
    (fs/set-posix-file-permissions (tree-file! pkg artifact dest path) "rwxr-xr-x")))

(defn- installed-bin-paths
  "Command name -> path inside the version directory: the :bins of the
  definition, plus every executable file in its :bin-dir. Commands found in
  :bin-dir differ between versions, so they are read from the installed
  version rather than from the definition."
  [config pkg artifact version]
  (let [static (package/bin-paths pkg artifact)
        dir (when-let [bin-dir (:bin-dir pkg)]
              (fs/path (store/version-dir config (:name pkg) version) bin-dir))]
    (merge (when (and dir (fs/directory? dir))
             (into {} (for [file (fs/list-dir dir)
                            :when (and (fs/regular-file? file) (fs/executable? file))
                            :let [command (str (fs/file-name file))]
                            :when (not (str/starts-with? command "."))]
                        [command (str (:bin-dir pkg) "/" command)])))
           static)))

(defn- npm-meta!
  "The metadata `meta` of `version` of `pkg` in the store. For a package from
  npm whose package-lock.json in the store still hashes to what `meta`
  recorded, :lock-hashes adds every hash a lock entry may hold for that file,
  see breto.npm/lock-hashes. Metadata recorded with the hash of the file as
  npm wrote it gets the hash without deprecation messages, so the lock
  entries written from it no longer change when a dependency is deprecated."
  [config pkg version meta]
  (let [file (fs/path (store/version-dir config (:name pkg) version) "package-lock.json")
        recorded (some-> (:sha256 meta) str/lower-case)
        [resolution :as hashes] (when (and recorded (= :npm (package/source-kind pkg)) (fs/regular-file? file))
                                  (npm/lock-hashes file))]
    (if (some #{recorded} hashes)
      (let [meta (assoc meta :sha256 resolution)]
        (when (not= resolution recorded)
          (store/write-meta! config (:name pkg) version meta))
        (assoc meta :lock-hashes (set hashes)))
      meta)))

(defn install!
  "Installs `pkg` at `version` (latest when nil) and activates it unless
  `:activate?` is false. The download is verified unless `verify?` is false
  or the definition for that version says `:verify false`; `expect-sha256`,
  from a lock file, must match it in any case, and for a :pypi or :npm
  package it is the hash of the resolved requirements or package-lock.json,
  resolved with the lock file's `exclude-newer` cut-off, the latter without
  its deprecation messages or as npm wrote it, see breto.npm/lock-hashes,
  and for a :coursier
  package that of the listing of its resolved jars. Returns {:version v
  :installed? bool :verified? bool :sha256 hex}, the hash only for a fresh
  install, :signed? when a signature was checked, :bootstrap? when cosign
  itself was installed before any cosign could check it, and :hash-recorded?
  :upstream or :download when an installed version without a recorded hash
  got upstream's, or, when upstream publishes none, that of a fresh download. Failures carry the stage and release they happened in.
  With `at-least`, a latest release older than that version is passed over
  for it, with a warning. A lock expectation whose `hash-kind` this breto does
  not know is refused before any request. A release that needs a release
  manifest is refused unless one lists it, whatever the definition says of
  :verify; only `verify?` false skips that, with a warning. An installed
  version no manifest is recorded for is then fetched anew, unless it is the
  active one and stays for want of a newer listed one. :pending names a newer
  release that waits for its manifest, see breto.released/newest."
  [config io pkg {:keys [version at-least activate? verify? expect-sha256 expect-sum expect-modules relock-modules? exclude-newer hash-kind go uv npm cargo ghcup coursier perl] :or {activate? true verify? true}}]
  (let [context {:package (:name pkg) :repo (package/repo pkg) :source (:source pkg)}
        _ (when (:unsupported pkg)
            (throw (ex-info (str (:name pkg) " has no release for " (:platform pkg))
                            (assoc context :stage :resolve :breto/problem :unsupported-platform
                                   :platform (:platform pkg) :supported (:supported pkg)))))
        _ (checksum/known-kind! {:hash-kind hash-kind} (:name pkg) version context)
        manifest? verify?
        release (staged io :resolve context
                  #(resolve-release pkg io version (assoc (activity config (:name pkg) (store/current-version config (:name pkg)))
                                                          :manifest? manifest?)))
        {:keys [kept? pending]} release
        passed-over (when (and (nil? version) at-least (version/older? (:version release) at-least))
                      (:version release))
        release (if passed-over (staged io :resolve context #(resolve-release pkg io at-least)) release)
        version (:version release)
        pkg (package/at pkg version)
        verify? (and verify? (:verify pkg true))
        artifact (package/artifact pkg release)
        context (assoc context :version version :tag (:tag release) :asset (:asset artifact)
                       :url (:url artifact) :checksum-url (:checksum-url artifact)
                       :repo (package/repo pkg) :source (:source pkg))
        package-dir (store/package-dir config (:name pkg))
        bin-paths (package/bin-paths pkg artifact)
        in-place? (#{:ghcup :texlive} (package/source-kind pkg))
        platform (or (:platform pkg) (platform/detect))
        recorded (store/read-meta config (:name pkg) version)
        wanted-modules (golang/wanted-modules pkg)
        ;; under breto lock, a module whose pin the definition moved is
        ;; locked anew, while the hashes of the modules it kept must match
        expect-modules (if relock-modules?
                         (not-empty (into {} (filter (fn [[path {v :version}]] (= v (get wanted-modules path)))) expect-modules))
                         expect-modules)
        _ (when (and (= :go (package/source-kind pkg)) (not relock-modules?) (or expect-modules (and expect-sum (seq wanted-modules))))
            (when-let [problems (seq (golang/module-problems expect-modules wanted-modules))]
              (throw (ex-info (str (:name pkg) " " version " is built from other modules than the lock file pins: " (str/join "; " problems))
                              (assoc context :stage :verify :breto/problem :checksum-mismatch :problems (vec problems) :origin :lockfile)))))
        ;; a lock expectation the metadata cannot answer, as after a crash
        ;; between placing a version and recording it, is checked against a
        ;; fresh download instead of passing unchecked; so is one the
        ;; metadata answers with a hash of a kind only a newer breto knows
        unconfirmed? (boolean (or (if expect-sum (nil? (:sum recorded)) (and expect-sha256 (or (nil? (:sha256 recorded)) (checksum/unknown-kind? recorded))))
                                  (some (fn [path] (nil? (get-in recorded [:modules path :sum]))) (keys expect-modules))))
        ;; a build linked other module versions, placed other prebuilt
        ;; addons, or resolved other extras, than the definition names now
        rebuilt? (boolean (and recorded
                               (case (package/source-kind pkg)
                                 :go (not= wanted-modules (into (sorted-map) (map (fn [[path {v :version}]] [path v])) (:modules recorded)))
                                 :npm (npm/addons-moved? pkg (:addons recorded))
                                 :pypi (pypi/extras-moved? pkg (:extras recorded))
                                 false)))
        fresh? (or (not (store/installed? config (:name pkg) version
                                          (concat (vals bin-paths) (share/shipped-files pkg))))
                   (and in-place? (nil? recorded))
                   unconfirmed?
                   rebuilt?
                   (and manifest? (not kept?) (nil? (:manifest recorded))
                        (some? (with-stage :verify context #(released/required io pkg release)))))
        listed (when (and fresh? manifest?) (listed! io pkg release context))
        _ (when-not fresh?
            (let [meta (npm-meta! config pkg version (store/read-meta config (:name pkg) version))]
              (staged io :verify context
                #(doseq [[want have] (into [[expect-sum (:sum meta)]
                                            [expect-sha256 (when-not expect-sum
                                                             (if (some #{(some-> expect-sha256 str/lower-case)} (:lock-hashes meta))
                                                               expect-sha256
                                                               (:sha256 meta)))]]
                                           (for [[path {:keys [sum]}] expect-modules]
                                             [sum (get-in meta [:modules path :sum])]))
                         :when (and want have (not= (str/lower-case want) (str/lower-case have)))]
                   (throw (ex-info (str (:name pkg) " " version " in the store differs from the lock file: expected " want ", got " have)
                                   (assoc context :breto/problem :checksum-mismatch :asset (:asset artifact)
                                          :expected want :actual have :origin :lockfile)))))
              (with-stage :place context
                #(when-not (sealed/sealed? (store/version-dir config (:name pkg) version))
                   (sealed/seal! (store/version-dir config (:name pkg) version))))))
        {:keys [sha256 signed? bootstrap? narrowed]} (when fresh?
                 (with-stage :place context #(fs/create-dirs package-dir))
                 (let [work (fs/create-temp-dir {:dir package-dir :prefix store/work-prefix})
                       lock (store/hold! work)]
                   (try
                     (let [{:keys [file as-written signed? bootstrap? sum modules addons built exclude-newer] :as fetched}
                           (case (package/source-kind pkg)
                             :go (staged io :download context #(golang/build! io pkg release artifact work go expect-sum expect-modules context))
                             :pypi (let [{:keys [file unpacked exclude-newer]}
                                         (staged io :download context
                                           #(pypi/build! io pkg release work uv (or (:python pkg) (:python config "3.13"))
                                                         (:python-dir config) exclude-newer context))]
                                     {:file file :built unpacked :exclude-newer exclude-newer})
                             :npm (let [{:keys [file lock unpacked exclude-newer addons]}
                                        (staged io :download context
                                          #(npm/build! io pkg release work npm exclude-newer (pypi/now) context))]
                                    {:file file :as-written lock :built unpacked :exclude-newer exclude-newer :addons addons})
                             :coursier (let [{:keys [file unpacked]}
                                             (staged io :build context #(coursier/build! io pkg release work coursier context))]
                                         {:file file :built unpacked})
                             :texlive (let [_ (texlive/perl! pkg perl context)
                                            fetched (staged io :download context
                                                      #(texlive/fetch! io pkg platform work verify? (now-seconds io) context))]
                                        (assoc fetched :signed? verify?))
                             (fetch! config pkg io release artifact work {:verify? verify? :manifest? manifest? :listed listed} context))
                           sha256 (checksum/digest "SHA-256" file)
                           unpacked (fs/path work "unpacked")
                           staging (fs/path work "staged")]
                       ;; a lock entry written before breto left npm's deprecation
                       ;; messages out holds the hash of the file as npm wrote it
                       (when (and expect-sha256 (not sum)
                                  (not (and as-written (= (str/lower-case expect-sha256) (checksum/digest "SHA-256" as-written)))))
                         (staged io :verify context
                           #(try (checksum/verify! file (:asset artifact) expect-sha256 :lockfile)
                                 (catch clojure.lang.ExceptionInfo e
                                   (throw (if (and built (= :checksum-mismatch (:breto/problem (ex-data e))))
                                            (kept-resolution (:name pkg) version (or as-written file) e)
                                            e))))))
                       (let [narrowed (when-not (or built in-place?)
                                        (staged io :unpack context
                                          #(archive/unpack! file (:archive artifact) (:asset artifact) unpacked (:strip pkg))))
                             built (or built
                                       (when (= :cargo (package/source-kind pkg))
                                         (staged io :build context
                                           #(cargo/build! io pkg release unpacked work cargo context))))
                             inner (get-in artifact [:signature :of :file])
                             file-signature (when (and verify? inner (not built))
                                              (verify-signature! config io pkg artifact
                                                                 (with-stage :signature context #(tree-file! pkg artifact unpacked inner))
                                                                 work (assoc context :signed-what :file)))
                             signed? (or signed? (= :checked file-signature))
                             bootstrap? (or bootstrap? (= :bootstrap file-signature))
                             dest (store/version-dir config (:name pkg) version)]
                         (when in-place?
                           (staged io :build context
                             #(let [old (sealed/set-aside! dest (fs/path work "replaced"))]
                                (try
                                    (if (= :texlive (package/source-kind pkg))
                                      (let [installer (fs/path work "installer")]
                                        (archive/unpack! (:installer-archive fetched) :tar "install-tl-unx.tar.gz" installer 1)
                                        (texlive/install! io pkg release (assoc fetched :installer installer) dest work perl platform context))
                                      (ghcup/install! io pkg release file (:url artifact)
                                                      ((:get-text io) ghcup/metadata-url {}) dest work ghcup context))
                                    (doseq [path (vals bin-paths)]
                                      (tree-file! pkg artifact dest path))
                                    (catch Throwable e
                                      (sealed/delete-tree! dest)
                                      (sealed/restore! old dest)
                                      (throw e))))))
                         (staged io :place context
                           #(do (when-not in-place?
                                  (place! pkg artifact (or built unpacked) staging)
                                  ;; An installed version stays in place until its
                                  ;; replacement is ready; the old tree then goes
                                  ;; into the work directory, whose cleanup deletes
                                  ;; it, so no command waits on that deletion.
                                  (let [old (sealed/set-aside! dest (fs/path work "replaced"))]
                                    (try
                                      (fs/move staging dest {:atomic-move true})
                                      (catch Throwable e
                                        (sealed/restore! old dest)
                                        (throw e)))))
                                (sealed/seal! dest)
                                (store/write-meta! config (:name pkg) version
                                                   (cond-> {:sha256 sha256 :asset (:asset artifact) :verified (boolean (or verify? listed)) :signed signed?
                                                             :installed (str (java.time.Instant/now))}
                                                     sum (assoc :sum sum)
                                                     modules (assoc :modules modules)
                                                     addons (assoc :addons addons)
                                                     (seq (pypi/extras pkg)) (assoc :extras (pypi/extras pkg))
                                                     exclude-newer (assoc :exclude-newer exclude-newer)
                                                     listed (assoc :manifest (:sequence listed))
                                                     bootstrap? (assoc :signature-bootstrap true)))))
                         {:sha256 sha256 :signed? signed? :bootstrap? bootstrap? :narrowed narrowed}))
                     (finally
                       (sealed/delete-tree! work)
                       (.close lock)
                       (when (empty? (fs/list-dir package-dir))
                         (fs/delete package-dir))))))]
    (let [warnings (cond->> (when activate?
                              (staged io :activate context
                                #(-> (vec (store/activate! config pkg (installed-bin-paths config pkg artifact version) version))
                                     (into (share! config io pkg version)))))
                     (seq narrowed) (cons (archive/narrowed-warning narrowed))
                     (and fresh? (not manifest?) (released/skipped? io pkg release)) (cons released/skipped-warning)
                     passed-over (cons (str "the latest release " passed-over " is older than the active " version
                                            ", which stays")))
          recorded (when-not (or fresh? (#{:go :pypi :npm :coursier :texlive} (package/source-kind pkg)))
                     (if verify?
                       (some-> (record-upstream-hash! config pkg io release artifact) (and :upstream))
                       (some-> (record-download-hash! config pkg io release artifact manifest? context) (and :download))))]
      (cond-> {:version version :installed? fresh? :verified? (boolean (and fresh? (or verify? listed)))}
        sha256 (assoc :sha256 sha256)
        signed? (assoc :signed? true)
        bootstrap? (assoc :bootstrap? true)
        recorded (assoc :hash-recorded? recorded)
        pending (assoc :pending pending)
        (seq warnings) (assoc :warnings (vec (distinct warnings)))))))

(defn bin-targets
  "Command name -> the file in the store that `version` of `pkg` runs, or nil
  when that version is not installed completely."
  [config pkg version]
  (let [pkg (package/at pkg version)
        artifact (package/artifact pkg {:tag (package/tag-of-version pkg version) :version version})
        dir (store/version-dir config (:name pkg) version)]
    (when (store/installed? config (:name pkg) version (vals (package/bin-paths pkg artifact)))
      (update-vals (installed-bin-paths config pkg artifact version) #(str (fs/path dir %))))))

(defn use!
  "Activates an already installed version that is not revoked, generates
  the completions its command prints that it lacks and links its man pages
  and completions. Returns the warnings."
  [config io pkg version]
  (package/revoked! pkg version)
  (let [pkg (package/at pkg version)
        artifact (package/artifact pkg {:tag (package/tag-of-version pkg version) :version version})
        bin-paths (installed-bin-paths config pkg artifact version)]
    (when-not (store/installed? config (:name pkg) version (vals (package/bin-paths pkg artifact)))
      (throw (ex-info (str (:name pkg) " " version " is not installed")
                      {:breto/problem :not-installed :package (:name pkg) :version version
                       :installed (mapv :version (store/versions config (:name pkg)))})))
    (into (vec (store/activate! config pkg bin-paths version)) (share! config io pkg version))))

(defn retire!
  "Deactivates the active version of `pkg` when it is revoked: activates the
  newest installed version that is not, else removes the `current` link and
  every link into the package, so none of its commands runs. Returns
  {:version :reason :activated}, :activated nil without a replacement, or nil
  when the active version is not revoked."
  [config io pkg]
  (let [name (:name pkg)
        active (store/current-version config name)]
    (when-let [reason (package/revocation pkg active)]
      (let [replacement (->> (store/versions config name)
                             (map :version)
                             (remove #(package/revocation pkg %))
                             (filter #(bin-targets config pkg %))
                             (sort version/compare)
                             last)]
        (if replacement
          (use! config io pkg replacement)
          (store/deactivate! config name (store/links-into config name (keys (:links pkg)))))
        {:version active :reason reason :activated replacement}))))
