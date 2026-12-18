;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.texlive
  "TeX Live of one past year, installed from the frozen tlnet-final
  repository of that year on a CTAN historic mirror. TeX Live signs two
  checksum files there: that of the installer, install-tl-unx.tar.gz, and
  that of its package database, texlive.tlpdb, which lists the SHA-512 of
  every package container. breto checks both signatures against the key the
  definition pins, downloads the database and the installer and checks them
  against those checksums, then downloads every container the selected
  scheme and collections need and checks each against the database. The
  verified files form a local repository, and install-tl installs from it
  into the version directory: it fetches nothing itself, needs no gpg, and
  checks every container against the database once more before unpacking
  it. It runs with a perl that breto installed, and needs tar on the host.

  The lock file records the hash of the manifest, the two signed checksums,
  so a lock pins the installer and the database, and through the database
  every container."
  (:require [babashka.fs :as fs]
            [breto.checksum :as checksum]
            [breto.openpgp :as openpgp]
            [breto.platform :as platform]
            [breto.proc :as proc]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(def default-mirror
  "A CTAN mirror keeping the historic TeX Live releases, below which
  systems/texlive/YEAR/tlnet-final holds the frozen repository of a year."
  "https://ftp.math.utah.edu/pub/tex/historic")

(def default-scheme "scheme-basic")

(def ^:private archs
  "The TeX Live name of the binaries each platform installs."
  {"linux-x86_64" "x86_64-linux" "linux-aarch64" "aarch64-linux"
   "darwin-x86_64" "universal-darwin" "darwin-aarch64" "universal-darwin"})

(defn arch
  "The TeX Live architecture of a breto platform, or nil."
  [platform]
  (archs (str platform)))

(def required-packages
  "Packages install-tl installs whatever the scheme, from its
  InstallExtraRequiredPackages."
  ["texlive-scripts" "kpathsea" "hyphen-base"])

(defn repository
  "The URL of the tlnet-final repository of the :texlive year in `source`."
  [{:keys [texlive mirror]}]
  (str (str/replace (or mirror default-mirror) #"/+$" "") "/systems/texlive/" texlive "/tlnet-final"))

(def ^:private signed-files
  "The files whose checksum TeX Live signs, by path in the repository."
  [["install-tl-unx.tar.gz" "install-tl-unx.tar.gz"] ["texlive.tlpdb" "tlpkg/texlive.tlpdb"]])

(def manifest-name "texlive.sha512")

(defn manifest
  "The manifest text for the SHA-512 `hashes` of the signed files, by name,
  in a fixed order, so its hash depends on those hashes alone."
  [hashes]
  (apply str (for [[name] signed-files] (str (hashes name) "  " name "\n"))))

(defn manifest!
  "Downloads the checksum files of the installer and of the package
  database into `work` and, when `verify?`, their signatures, which must
  verify against the key `pkg` pins at `now`, in seconds. Writes the
  manifest and returns {:file :hashes}."
  [io pkg work verify? now context]
  (let [repo (repository (:source pkg))
        {:keys [key fingerprint]} (get-in pkg [:signature :openpgp])
        dir (fs/path work "signed")]
    (fs/create-dirs dir)
    (let [hashes (into {} (for [[name path] signed-files]
                            (let [sums (fs/path dir (str name ".sha512"))
                                  asc (fs/path dir (str name ".sha512.asc"))
                                  url (str repo "/" path ".sha512")]
                              ((:download! io) url sums)
                              (when verify?
                                ((:download! io) (str url ".asc") asc)
                                (openpgp/verify! key fingerprint (fs/read-all-bytes asc) sums now
                                                 (assoc context :signed (str name ".sha512") :bundle-url (str url ".asc"))))
                              [name (or (let [h (checksum/expected (slurp (str sums)) name)]
                                          (when (= 128 (count h)) h))
                                        (throw (ex-info (str "no SHA-512 for " name " in " url)
                                                        (assoc context :breto/problem :checksum-entry-missing :url url :asset name
                                                               :entries (checksum/listed-names (slurp (str sums)))))))])))
          file (fs/path work manifest-name)]
      (spit (str file) (manifest hashes))
      {:file file :hashes hashes})))

(defn read-tlpdb
  "The packages of the package database at `file`: name to its :depends and
  the :checksum of its container, if it has one. File lists, descriptions
  and the doc and source containers are skipped."
  [file]
  (with-open [r (io/reader (str file))]
    (loop [[line & more :as lines] (line-seq r) current nil db {}]
      (cond
        (empty? lines) db
        (or (str/blank? line) (str/starts-with? line " ")) (recur more current db)
        :else
        (let [[k v] (str/split line #" " 2)]
          (case k
            "name" (recur more v (assoc db v {:depends []}))
            "depend" (recur more current (update-in db [current :depends] conj v))
            "containerchecksum" (recur more current (assoc-in db [current :checksum] (str/lower-case v)))
            (recur more current db)))))))

(defn check-release!
  "Refuses a package database that is not the frozen database of `year`.
  TeX Live signs the checksum of every year's database and of each daily
  snapshot with one key, and the signed file does not name the year, so
  only the database's own 00texlive.config tells a mirror's substitute
  from the release asked for."
  [db year context]
  (let [depends (set (:depends (db "00texlive.config")))
        releases (sort (keep #(second (re-matches #"release/(.*)" %)) depends))]
    (when-not (and (= [(str year)] releases) (depends "frozen/1"))
      (throw (ex-info (cond
                        (not= [(str year)] releases)
                        (str "the signed TeX Live package database is "
                             (if (seq releases) (str "of release/" (str/join ", release/" releases)) "of no release")
                             ", not of " year)
                        :else (str "the signed TeX Live package database of " year " is not frozen"))
                      (assoc context :breto/problem :texlive-release :year (str year)
                             :releases (vec releases) :frozen? (boolean (depends "frozen/1"))))))))

(defn- valid-name? [name]
  (boolean (re-matches #"[A-Za-z0-9][A-Za-z0-9._+-]*" name)))

(defn selection
  "The packages install-tl installs for `scheme`, the extra `collections`
  and the TeX Live architecture `arch`, as its calc_depends computes them:
  the scheme and its dependencies, the required packages and every
  dependency, a NAME.ARCH dependency as the package for `arch` when the
  database has one, Windows packages never, and a package the database
  lacks left out. Sorted."
  [db scheme collections arch]
  (when-not (db scheme)
    (throw (ex-info (str "the TeX Live package database has no scheme " scheme)
                    {:breto/problem :texlive-selection :missing [scheme]})))
  (when-let [missing (seq (remove db collections))]
    (throw (ex-info (str "the TeX Live package database has no " (str/join ", " missing))
                    {:breto/problem :texlive-selection :missing (vec missing)})))
  (loop [todo (concat [scheme] collections required-packages) seen #{}]
    (if-let [[name & more] (seq todo)]
      (if (or (seen name) (not (db name)))
        (recur more seen)
        (recur (concat more (keep (fn [dep]
                                    (cond (str/ends-with? dep ".ARCH") (str (subs dep 0 (- (count dep) 5)) "." arch)
                                          (str/ends-with? dep ".windows") nil
                                          :else dep))
                                  (:depends (db name))))
               (conj seen name)))
      (vec (sort seen)))))

(defn collections
  "The collections the profile selects: those of the scheme and the extra
  ones, in order, once each."
  [db scheme extra]
  (vec (distinct (concat (filter #(str/starts-with? % "collection-") (:depends (db scheme))) extra))))

(defn fetch!
  "Downloads into `work` the manifest, the package database, the installer
  and every container the definition's selection needs for `platform`, each
  checked against the signed hash above it, with the signatures checked
  only when `verify?`. Returns {:file, the manifest, :repository, the local
  repository, :installer-archive, the installer's tarball, :collections}."
  [io pkg platform work verify? now context]
  (let [{:keys [file hashes]} (manifest! io pkg work verify? now context)
        source (:source pkg)
        repo (repository source)
        local (fs/path work "repository")
        tlpdb (fs/path local "tlpkg" "texlive.tlpdb")
        installer (fs/path work "install-tl-unx.tar.gz")
        arch (or (arch platform) (throw (ex-info (str "TeX Live has no binaries for " platform)
                                                 (assoc context :breto/problem :unsupported-platform :platform platform))))]
    (fs/create-dirs (fs/parent tlpdb))
    (fs/create-dirs (fs/path local "archive"))
    ((:download! io) (str repo "/tlpkg/texlive.tlpdb") tlpdb)
    (checksum/verify! tlpdb "texlive.tlpdb" (hashes "texlive.tlpdb"))
    (let [db (read-tlpdb tlpdb)
          _ (check-release! db (:texlive source) context)
          scheme (:scheme source default-scheme)
          names (selection db scheme (:collections source []) arch)]
      (when-let [bad (seq (remove valid-name? names))]
        (throw (ex-info (str "the TeX Live package database names packages breto cannot store: " (str/join ", " bad))
                        (assoc context :breto/problem :texlive-selection :invalid (vec bad)))))
      (doseq [name names
              :let [want (:checksum (db name))]
              :when want
              :let [container (str name ".tar.xz")
                    dest (fs/path local "archive" container)]]
        ((:download! io) (str repo "/archive/" container) dest)
        (checksum/verify! dest container want))
      ((:download! io) (str repo "/install-tl-unx.tar.gz") installer)
      (checksum/verify! installer "install-tl-unx.tar.gz" (hashes "install-tl-unx.tar.gz"))
      {:file file :repository local :installer-archive installer
       :collections (collections db scheme (:collections source []))})))

(defn profile
  "The install-tl profile installing `collections` of `scheme` for `arch`
  into `dest`: no documentation or sources, formats built, no changes to
  PATH, the desktop or file associations, and the per-user trees in the
  places a TeX Live of `year` installed by hand uses."
  [dest year arch scheme collections]
  (str/join "\n"
            (concat [(str "selected_scheme " scheme)
                     (str "TEXDIR " dest)
                     (str "TEXMFLOCAL " dest "/texmf-local")
                     (str "TEXMFSYSCONFIG " dest "/texmf-config")
                     (str "TEXMFSYSVAR " dest "/texmf-var")
                     "TEXMFHOME ~/texmf"
                     (str "TEXMFCONFIG ~/.texlive" year "/texmf-config")
                     (str "TEXMFVAR ~/.texlive" year "/texmf-var")
                     (str "binary_" arch " 1")
                     "instopt_adjustpath 0"
                     "instopt_adjustrepo 0"
                     "instopt_letter 0"
                     "instopt_portable 0"
                     "instopt_write18_restricted 1"
                     "tlpdbopt_autobackup 0"
                     "tlpdbopt_create_formats 1"
                     "tlpdbopt_desktop_integration 0"
                     "tlpdbopt_file_assocs 0"
                     "tlpdbopt_install_docfiles 0"
                     "tlpdbopt_install_srcfiles 0"
                     "tlpdbopt_post_code 1"]
                    (map #(str % " 1") collections)
                    [""])))

(def unset-variables
  "Variables of the caller's environment that would change where install-tl
  installs or which files the TeX programs it runs read."
  ["TEXLIVE_INSTALL_PREFIX" "TEXLIVE_INSTALL_TEXDIR" "TEXLIVE_INSTALL_TEXMFLOCAL"
   "TEXLIVE_INSTALL_TEXMFSYSCONFIG" "TEXLIVE_INSTALL_TEXMFSYSVAR" "TEXLIVE_INSTALL_TEXMFHOME"
   "TEXLIVE_INSTALL_TEXMFCONFIG" "TEXLIVE_INSTALL_TEXMFVAR" "TEXLIVE_INSTALL_ENV_NOCHECK"
   "TEXLIVE_INSTALL_NO_CONTEXT_CACHE" "TEXLIVE_INSTALL_NO_DISKCHECK" "TEXLIVE_INSTALL_NO_RESUME"
   "TEXLIVE_INSTALL_NO_WELCOME" "TEXLIVE_INSTALL_PAPER" "TEXLIVE_PREFER_OWN"
   "TEXMFHOME" "TEXMFVAR" "TEXMFCONFIG" "TEXMFLOCAL" "TEXMFSYSVAR" "TEXMFSYSCONFIG" "TEXMFCNF" "TEXINPUTS"])

(defn arguments
  "The install-tl command line for the local repository and profile."
  [installer repository profile-file]
  [(str (fs/path installer "install-tl")) "-repository" (str repository) "-profile" (str profile-file)
   "-no-verify-downloads" "-no-interaction"])

(defn perl!
  "Throws :perl-missing when no `perl` is installed to run the installer."
  [pkg perl context]
  (when-not perl
    (throw (ex-info (str (:name pkg) " is installed with TeX Live's installer, which needs perl, and no relocatable-perl is installed;"
                         " install relocatable-perl first")
                    (assoc context :breto/problem :perl-missing)))))

(defn install!
  "Installs the TeX Live that `fetch!` assembled in `fetched`, with the
  installer unpacked into :installer, into `dest` with `perl`, the path of
  a perl command."
  [io pkg release fetched dest work perl platform context]
  (perl! pkg perl context)
  (let [source (:source pkg)
        arch (arch platform)
        profile-file (fs/path work "texlive.profile")
        home (fs/path work "home")
        tmp (fs/path work "tmp")
        args (arguments (:installer fetched) (:repository fetched) profile-file)
        run (or (:run-in io) proc/run-in)]
    (fs/create-dirs home)
    (fs/create-dirs tmp)
    (spit (str profile-file) (profile (str dest) (:version release) arch (:scheme source default-scheme) (:collections fetched)))
    (let [{:keys [exit out err]} (run {:command (cons perl args)
                                       :env {"PATH" (str (fs/parent perl) ":" (or (System/getenv "PATH") "/usr/bin:/bin"))
                                             "HOME" (str home) "TMPDIR" (str tmp) "LC_ALL" "C"}
                                       :unset unset-variables
                                       :dir work})]
      (when-not (zero? exit)
        (throw (ex-info (str "install-tl for TeX Live " (:version release) " failed: "
                             (let [text (str/trim (str (if (str/blank? err) out err)))]
                               (subs text (max 0 (- (count text) 2000)))))
                        (assoc context :breto/problem :texlive-failed :command (vec (cons "perl" args))
                               :output (str/trim (str err out))))))
      (when-not (fs/directory? (fs/path dest "bin" arch))
        (throw (ex-info (str "install-tl finished without installing bin/" arch)
                        (assoc context :breto/problem :texlive-failed :output (str/trim (str err out)))))))))

(defn supported-platforms []
  (sort (filter archs platform/known)))
