;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.package
  (:require [breto.cargo :as cargo]
            [breto.command :as command]
            [breto.coursier :as coursier]
            [breto.document :as document]
            [breto.ghcup :as ghcup]
            [breto.npm :as npm]
            [breto.openpgp :as openpgp]
            [breto.platform :as platform]
            [breto.signature :as signature]
            [breto.template :as template]
            [breto.texlive :as texlive]
            [briko.version :as version]
            [clojure.string :as str]))

(def ^:private archive-suffixes
  [[".tar.gz" :tar] [".tgz" :tar] [".tar.xz" :tar] [".txz" :tar]
   [".tar.bz2" :tar] [".tbz2" :tar] [".tar.zst" :tar] [".tzst" :tar] [".tar" :tar] [".zip" :zip]
   [".crate" :tar] [".gz" :gz] [".bz2" :bz2] [".zst" :zst]])

(defn archive-type
  "The unpack method for a downloaded file, judged by its name. Anything that is
  not a known archive is the binary itself."
  [file-name]
  (or (some (fn [[suffix type]] (when (str/ends-with? file-name suffix) type))
            archive-suffixes)
      :raw))

(defn unpacked-name
  "The name a single compressed file is decompressed under: its own name
  without the compression suffix. Other files keep their name."
  [file-name]
  (if-let [suffix ({:gz ".gz" :bz2 ".bz2" :zst ".zst"} (archive-type file-name))]
    (subs file-name 0 (- (count file-name) (count suffix)))
    file-name))

(def source-kinds #{:github :gitlab :forgejo :gitea :text :json :go :pypi :npm :cargo :ghcup :coursier :texlive})

(defn source-kind [{:keys [source]}]
  (let [kinds (when (map? source) (filter source-kinds (keys source)))]
    (when (= 1 (count kinds))
      (first kinds))))

(defn rolling?
  "A rolling release lives under one fixed tag, such as `nightly`, and carries
  each build as a separate asset with the version in its name."
  [{:keys [source]}]
  (some? (:tag source)))

(defn repo [{:keys [source]}]
  (or (:github source) (:gitlab source) (:forgejo source) (:gitea source) (:go source)))

(defn file-name [path]
  (subs path (inc (or (str/last-index-of path "/") -1))))

(defn go-escape
  "A module path as the Go module proxy spells it: every capital letter as !
  and its lower case."
  [module]
  (str/replace module #"[A-Z]" #(str "!" (str/lower-case %))))

(defn go-package
  "The package `go install` builds for a :go source: its :package, else the
  module itself."
  [{:keys [source]}]
  (or (:package source) (:go source)))

(defn go-binary
  "The name `go install` gives the binary of `package`: its last path
  element, or the one before when that is a major version such as v2."
  [package]
  (let [parts (str/split package #"/")]
    (if (and (next parts) (re-matches #"v\d+" (last parts)))
      (last (butlast parts))
      (last parts))))

(defn- go-path?
  "Whether `s` is a module or package path breto may write into a generated
  go.mod or main.go: slash-separated elements of letters, digits and
  `-._~`, none of them `.` or `..`. Quotes, spaces and backslashes cannot
  occur, so a path cannot break out of its Go string literal."
  [s]
  (and (string? s)
       (re-matches #"[A-Za-z0-9._~-]+(/[A-Za-z0-9._~-]+)*" s)
       (not-any? #{"." ".."} (str/split s #"/"))))

(defn- go-version?
  "Whether `s` is an exact module version: a semantic version with its v,
  such as v0.2.4, a pre-release or pseudo-version, or +incompatible. Queries
  such as latest, a branch or a version prefix are not exact."
  [s]
  (and (string? s)
       (re-matches #"v(0|[1-9]\d*)\.(0|[1-9]\d*)\.(0|[1-9]\d*)(-[0-9A-Za-z.-]+)?(\+incompatible)?" s)))

(defn- inside-module? [path module]
  (or (= path module) (str/starts-with? path (str module "/"))))

(defn go-generation-problems
  "What is wrong with the keys of a :go `source` that generate a main
  package: :modules pins each extra module to an exact version, :main names
  the package whose :call function, Main by default, the generated main
  calls, and :imports the packages linked in for their side effects. Every
  package lies in a pinned module, so go never looks a module up by itself,
  and every extra module provides one of them."
  [{:keys [go modules main imports call] :as source}]
  (let [generating? (some #(contains? source %) [:modules :main :imports :call])
        roots (when (map? modules) (cons go (keys modules)))
        packages (cons main imports)]
    (if-not generating?
      []
      (cond-> []
        (not (and (map? modules) (seq modules)
                  (every? go-path? (keys modules)) (every? go-version? (vals modules))
                  (not (contains? modules go))))
        (conj ":source :modules maps each extra module path to an exact version such as \"v0.2.4\", other than the :go module")

        (not (go-path? go))
        (conj ":source :go names a module path of letters, digits and -._~ when it generates a main package")

        (contains? source :package)
        (conj ":source :package and :modules exclude each other: :modules builds a generated main package")

        (not (go-path? main))
        (conj ":source :main names the package whose function the generated main package calls")

        (not (or (nil? imports) (and (vector? imports) (every? go-path? imports))))
        (conj ":source :imports lists package paths")

        (not (or (nil? call) (and (string? call) (re-matches #"[A-Z][A-Za-z0-9_]*" call))))
        (conj ":source :call names an exported function, such as Main")

        (and roots (every? go-path? packages) (every? go-path? roots)
             (not-every? (fn [p] (some #(inside-module? p %) roots)) packages))
        (conj ":source :main and :imports name packages inside the :go module or one of :modules")

        (and roots (every? go-path? packages)
             (not-every? (fn [m] (some #(inside-module? % m) packages)) (keys modules)))
        (conj ":source :modules names a module none of :main and :imports is inside")))))

(defn- relative-path?
  "Whether `s` is a path or glob inside the release: relative, without .."
  [s]
  (and (string? s) (not (str/blank? s)) (not (str/starts-with? s "/"))
       (not-any? #{".."} (str/split s #"/"))))

(def ^:private npm-name
  "A package name on the npm registry, which may be scoped."
  #"(@[a-z0-9][a-z0-9._~-]*/)?[a-z0-9][a-z0-9._~-]*")

(defn- addon-valid?
  "Whether `addon` pins a prebuilt native addon: the exact :version of its
  package, the https :url of the asset, a template that names the {target},
  the relative path :file of the addon inside the package, and :sha256, the
  hash of the asset of each target, named PLATFORM-ARCH-ABI like
  darwin-arm64-137 or linux-musl-x64-127."
  [{:keys [version url file sha256] :as addon}]
  (and (map? addon)
       (= #{:version :url :file :sha256} (set (keys addon)))
       (string? version) (re-matches #"[0-9A-Za-z.+-]+" version)
       (string? url) (str/starts-with? url "https://") (str/includes? url "{target}")
       (relative-path? file) (not (re-find #"[*?\[]" file))
       (map? sha256) (seq sha256)
       (every? (fn [[target hash]]
                 (and (string? target) (re-matches #"[a-z0-9]+(-[a-z0-9]+)*-[0-9]+" target)
                      (string? hash) (re-matches #"[0-9a-fA-F]{64}" hash)))
               sha256)))

(defn- npm-addon-problems
  "What is wrong with the :addons of an :npm `source`, which maps the name of
  each package in the resolution whose native addon breto places to its pin."
  [{:keys [addons] :as source}]
  (cond
    (not (contains? source :addons)) []
    (not (and (map? addons) (seq addons)
              (every? #(and (string? %) (re-matches npm-name %)) (keys addons))
              (every? addon-valid? (vals addons))))
    [(str ":source :addons maps an npm package name to {:version V :url \"https://…/{target}.br\" :file \"build/Release/x.node\""
          " :sha256 {\"darwin-arm64-137\" HEX …}}, a SHA-256 for each PLATFORM-ARCH-ABI target")]
    :else []))

(defn- completions-valid? [completions]
  (and (map? completions)
       (every? (fn [[k v]]
                 (case k
                   :command (and (string? v) (re-matches #"[^/.][^/]*" v))
                   (:bash :zsh :fish) (or (relative-path? v)
                                          (and (map? v)
                                               (every? #{:args :env} (keys v))
                                               (every? string? (:args v []))
                                               (map? (:env v {}))
                                               (every? string? (mapcat identity (:env v {})))))
                   false))
               completions)))

(defn- desktop-valid?
  "Whether `desktop` describes a desktop entry: a :name, and optionally a
  :comment, :categories and :mime-types, an :icon inside the release, the
  :command it starts with its :args, whether it runs in a :terminal, and the
  :wm-class of its windows."
  [desktop]
  (let [text? #(and (string? %) (not (str/blank? %)))
        items? (fn [pattern v] (and (vector? v) (every? #(and (string? %) (re-matches pattern %)) v)))]
    (and (map? desktop)
         (every? #{:name :comment :categories :mime-types :icon :command :args :terminal :wm-class} (keys desktop))
         (text? (:name desktop))
         (every? #(or (nil? %) (text? %)) [(:comment desktop) (:wm-class desktop)])
         (items? #"[A-Za-z0-9-]+" (:categories desktop []))
         (items? #"[^\s;/]+/[^\s;/]+" (:mime-types desktop []))
         (or (nil? (:icon desktop)) (relative-path? (:icon desktop)))
         (or (nil? (:command desktop)) (and (string? (:command desktop)) (re-matches #"[^/.][^/]*" (:command desktop))))
         (and (vector? (:args desktop [])) (every? string? (:args desktop [])))
         (boolean? (:terminal desktop false)))))

(defn- tests-valid?
  "Whether `tests` is a vector of tests, each a non-empty vector of argument
  strings or a map of those :args with an optional :timeout in seconds, :env
  and :expect text."
  [tests]
  (and (vector? tests)
       (every? (fn [test]
                 (let [{:keys [args timeout env expect] :as t} (if (map? test) test {:args test})]
                   (and (every? #{:args :timeout :env :expect} (keys t))
                        (vector? args) (seq args) (every? string? args) (not (str/blank? (first args)))
                        (or (nil? timeout) (pos-int? timeout))
                        (or (nil? env) (and (map? env) (every? string? (mapcat identity env))))
                        (or (nil? expect) (and (string? expect) (not (str/blank? expect)))))))
               tests)))

(def ^:private reserved-vars #{:name :tag :version :repo :asset :install-dir :install-dirs :home :homes})

(defn- checksum-pattern-valid?
  "Whether `pattern` is a regular expression once its placeholders are
  filled, which happens only when a release is known."
  [pattern]
  (and (string? pattern) (not (str/blank? pattern))
       (try (re-pattern (str/replace pattern #"\{[a-z-]+\}" "x")) (catch Exception _ false))))

(defn- vars-valid? [vars]
  (and (map? vars)
       (every? (fn [[k v]]
                 (and (keyword? k) (re-matches #"[a-z-]+" (name k)) (not (reserved-vars k))
                      (map? v)
                      (or (and (= 1 (count v)) (string? (:match v)) (try (re-pattern (:match v)) (catch Exception _ false)))
                          (and (= 1 (count v)) (vector? (:replace v)) (= 2 (count (:replace v))) (every? string? (:replace v)))
                          (and (= #{:text :match} (set (keys v))) (string? (:text v)) (string? (:match v))
                               (try (re-pattern (:match v)) (catch Exception _ false)))
                          (and (= #{:json :path} (set (keys v))) (string? (:json v)) (document/path-valid? (:path v))))))
               vars)))

(defn- env-valid? [env]
  (and (map? env)
       (every? (fn [[k v]]
                 (and (string? k) (re-matches #"[A-Za-z_][A-Za-z0-9_]*" k)
                      (not (command/refused-env-name? k))
                      (string? v)))
               env)))

(defn- signed-part-valid?
  "Whether `of` names what a signature covers: the asset, the checksum
  file, which needs :checksum, or a file inside an archive asset."
  [pkg of]
  (and (or (contains? #{nil :asset :checksum} of)
           (and (map? of) (= #{:file} (set (keys of))) (relative-path? (:file of))
                (not (#{:raw :gz :bz2 :zst} (archive-type (str (:asset pkg)))))))
       (or (not= :checksum of) (:checksum pkg))))

(defn- openpgp-problems
  "What is wrong with an OpenPGP :signature: its shape, and a :key that does
  not parse, has another fingerprint or binds no key that may sign."
  [{:keys [signature] :as pkg}]
  (let [{:keys [openpgp bundle of]} signature
        {:keys [fingerprint key]} openpgp
        texlive? (= :texlive (source-kind pkg))]
    (cond
      (not (and (map? openpgp) (= #{:fingerprint :key} (set (keys openpgp))) (string? fingerprint) (string? key)))
      [":signature {:openpgp {:fingerprint FINGERPRINT :key KEY}} names the primary key's fingerprint and holds the armored public key"]

      (not (or texlive?
               (and (every? #{:openpgp :bundle :of} (keys signature)) (string? bundle) (signed-part-valid? pkg of))))
      [":signature {:openpgp …} needs :bundle, the detached signature file, and an optional :of: :asset, :checksum, which needs :checksum, or {:file path} inside an archive asset"]

      :else
      (when-let [problem (openpgp/key-problem key fingerprint)]
        [(str ":signature :openpgp :key cannot serve: " problem)]))))

(defn- problems [{:keys [name asset url layout bins source] :as pkg}]
  (cond-> []
    (not (string? name))
    (conj ":name must be a string")

    (nil? (source-kind pkg))
    (conj (str ":source must have exactly one of " (str/join ", " (sort source-kinds))))

    (and (= :json (source-kind pkg))
         (not (and (vector? (:version source)) (seq (:version source))
                   (every? #(or (keyword? %) (string? %) (nat-int? %)) (:version source)))))
    (conj ":source {:json URL} needs :version, a path of keys and indices to the version, e.g. [:releases 0 :version]")

    (and (contains? source :match)
         (not (and (= :text (source-kind pkg)) (string? (:match source))
                   (try (re-pattern (:match source)) (catch Exception _ false)))))
    (conj ":source :match is a regular expression for a :text source, whose first group, or else whole match, is the tag")

    (and (contains? source :newest)
         (not (and (= :text (source-kind pkg)) (:match source) (boolean? (:newest source)))))
    (conj ":source :newest true makes a :text source take the newest of all the tags its :match finds")

    (and (:tag source) (not= :github (source-kind pkg)))
    (conj ":source :tag is only supported for :github")

    (and (= :go (source-kind pkg))
         (not (and (string? (:go source)) (re-matches #"[^\s@]+" (:go source))
                   (or (nil? (:package source))
                       (and (string? (:package source))
                            (or (= (:package source) (:go source))
                                (str/starts-with? (:package source) (str (:go source) "/"))))))))
    (conj ":source {:go MODULE} names a module path, and its :package, when given, a package inside that module")

    (and (= :go (source-kind pkg))
         (contains? source :tags)
         (not (and (vector? (:tags source))
                   (seq (:tags source))
                   (every? #(and (string? %) (re-matches #"[A-Za-z0-9_.]+" %)) (:tags source)))))
    (conj ":source {:go MODULE :tags [...]} lists build tags, as letters, digits, dots and underscores")

    (= :go (source-kind pkg))
    (into (go-generation-problems source))

    (and (= :pypi (source-kind pkg))
         (not (and (string? (:pypi source)) (re-matches #"[A-Za-z0-9][A-Za-z0-9._-]*" (:pypi source)))))
    (conj ":source {:pypi NAME} names a project on PyPI")

    (and (contains? source :extras)
         (not (and (= :pypi (source-kind pkg))
                   (vector? (:extras source))
                   (seq (:extras source))
                   (every? #(and (string? %) (re-matches #"[A-Za-z0-9]([A-Za-z0-9._-]*[A-Za-z0-9])?" %)) (:extras source)))))
    (conj ":source :extras lists extras of a :pypi project, such as [\"charset-normalizer\"]")

    (and (= :npm (source-kind pkg))
         (not (and (string? (:npm source))
                   (re-matches npm-name (:npm source)))))
    (conj ":source {:npm NAME} names a package on the npm registry, such as prettier or @biomejs/biome")

    (and (contains? source :addons) (not= :npm (source-kind pkg)))
    (conj ":source :addons pins prebuilt native addons of an :npm source")

    (= :npm (source-kind pkg))
    (into (npm-addon-problems source))

    (and (= :cargo (source-kind pkg))
         (not (and (string? (:cargo source)) (re-matches #"[A-Za-z0-9][A-Za-z0-9_-]{0,63}" (:cargo source)))))
    (conj ":source {:cargo NAME} names a crate on crates.io")

    (and (contains? source :git)
         (not (and (= :cargo (source-kind pkg)) (string? (:git source))
                   (re-matches #"[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+" (:git source)))))
    (conj ":source :git names the GitHub repository OWNER/REPO a :cargo crate is built from")

    (and (= :coursier (source-kind pkg))
         (not (and (string? (:coursier source)) (re-matches #"[A-Za-z0-9_.-]+:[A-Za-z0-9_.-]+" (:coursier source))
                   (or (nil? (:main source)) (and (string? (:main source)) (re-matches #"[A-Za-z_$][\w$.]*" (:main source))))
                   (or (nil? (:java-opts source)) (and (vector? (:java-opts source)) (every? string? (:java-opts source)))))))
    (conj ":source {:coursier \"GROUP:ARTIFACT\"} names a module on Maven Central, with an optional :main class and :java-opts vector")

    (and (= :ghcup (source-kind pkg)) (not (contains? ghcup/tools (:ghcup source))))
    (conj ":source {:ghcup TOOL} names a tool ghcup installs: cabal, ghc, hls or stack")

    (and (= :texlive (source-kind pkg))
         (not (and (string? (:texlive source)) (re-matches #"20\d\d" (:texlive source))
                   (every? #{:texlive :scheme :collections :mirror} (keys source))
                   (or (nil? (:scheme source)) (and (string? (:scheme source)) (re-matches #"scheme-[a-z0-9-]+" (:scheme source))))
                   (or (nil? (:collections source))
                       (and (vector? (:collections source))
                            (every? #(and (string? %) (re-matches #"collection-[a-z0-9-]+" %)) (:collections source))))
                   (or (nil? (:mirror source)) (and (string? (:mirror source)) (re-matches #"https://[^\s?#]+" (:mirror source)))))))
    (conj ":source {:texlive YEAR} names a past TeX Live year such as \"2025\", with an optional :scheme such as \"scheme-basic\", :collections such as [\"collection-latexextra\"] and an https :mirror of CTAN's historic tree")

    (and (= :texlive (source-kind pkg))
         (not (and (map? (:signature pkg)) (= #{:openpgp} (set (keys (:signature pkg)))))))
    (conj ":source {:texlive YEAR} needs :signature {:openpgp {:fingerprint FINGERPRINT :key KEY}}, the key TeX Live signs its checksums with")

    (not (or (nil? (:python pkg)) (and (string? (:python pkg)) (re-matches #"\d+\.\d+" (:python pkg)))))
    (conj ":python is a Python version such as \"3.13\"")

    (and (rolling? pkg) (not (str/includes? (str asset) "{version}")))
    (conj ":asset of a rolling release must contain {version}")

    (and (rolling? pkg) (some #(str/includes? (str asset) (str "{" (clojure.core/name %) "}")) (keys (:vars pkg))))
    (conj ":asset of a rolling release cannot use :vars, which derive from a version it does not know yet")

    (not (string? asset))
    (conj ":asset must be a template string")

    (and (not (#{:github :forgejo :gitea} (source-kind pkg))) (not (string? url)))
    (conj ":url is required unless the source is :github, :forgejo or :gitea")

    (not (#{:binary :tree} layout))
    (conj ":layout must be :binary or :tree")

    (not (map? bins))
    (conj ":bins must map link names to paths")

    (and (= :binary layout) (empty? bins))
    (conj ":bins must name at least one binary for the :binary layout")

    (and (map? bins)
         (not (every? (fn [[link path]]
                        (and (string? link) (re-matches #"[^/.][^/]*" link)
                             (string? path) (not (str/starts-with? path "/"))
                             (not-any? #{".."} (str/split path #"/"))))
                      bins)))
    (conj ":bins must map plain command names to relative paths inside the release, without ..")

    (not (and (sequential? (:skip pkg [])) (every? string? (:skip pkg []))))
    (conj ":skip must be a vector of version strings")

    (not (and (map? (:revoked pkg {}))
              (every? (fn [[version reason]] (and (string? version) (string? reason) (not (str/blank? reason))))
                      (:revoked pkg {}))))
    (conj ":revoked must map version strings to the reason each one is revoked")

    (not (boolean? (:verify pkg true)))
    (conj ":verify must be true or false")

    (and (contains? pkg :bin-dir)
         (not (and (= :tree layout) (relative-path? (:bin-dir pkg)))))
    (conj ":bin-dir needs the :tree layout and is a relative path inside the release, without ..")

    (not (vars-valid? (:vars pkg {})))
    (conj ":vars maps placeholder keywords other than :name, :tag, :version, :repo, :asset, :install-dir, :install-dirs, :home and :homes to {:match REGEX} or {:replace [FROM TO]}, applied to the version, or {:text URL :match REGEX}, matched in a document, or {:json URL :path [path]}, the value at a path in a JSON or YAML document")

    (not (env-valid? (:env pkg {})))
    (conj ":env maps environment variable names to template strings, other than PATH, BRETO_* and the names breto.command/refused-env-names lists")

    (not (map? (:commands pkg {})))
    (conj ":commands maps names to commands")

    (map? (:commands pkg {}))
    (into (mapcat (fn [[name definition]] (command/problems name definition)) (:commands pkg)))

    (not (string? (:description pkg "")))
    (conj ":description must be a string")

    (and (contains? pkg :superseded-by) (not (and (string? (:superseded-by pkg)) (not (str/blank? (:superseded-by pkg))))))
    (conj ":superseded-by must name the package that replaces this one")

    (not (and (sequential? (:man pkg [])) (every? relative-path? (:man pkg []))))
    (conj ":man must be a vector of relative paths or globs inside the release, without ..")

    (not (tests-valid? (:tests pkg [])))
    (conj ":tests is a vector of tests, each a vector of a command and its arguments or {:args [...] :timeout SECONDS :env {...} :expect TEXT}")

    (and (contains? pkg :desktop) (not (desktop-valid? (:desktop pkg))))
    (conj ":desktop is {:name TEXT} with optional :comment, :categories and :mime-types vectors, an :icon path inside the release, the :command it starts and its :args, :terminal true or false, and :wm-class")

    (not (completions-valid? (:completions pkg {})))
    (conj ":completions maps :bash, :zsh or :fish to a relative path inside the release or to {:args [...] :env {...}}, and :command to a command name")

    (not (let [checksum (:checksum pkg)]
           (or (nil? checksum) (string? checksum)
               (and (map? checksum) (= #{:json :hash} (set (keys checksum))) (string? (:json checksum))
                    (document/path-valid? (:hash checksum)))
               (and (map? checksum) (= #{:text :match} (set (keys checksum))) (string? (:text checksum))
                    (checksum-pattern-valid? (:match checksum))))))
    (conj ":checksum is a checksum file name or URL, {:json URL :hash [path]} with a path of keys, indices and field selectors to the hash, or {:text URL :match REGEX} whose first group, or else whole match, is the hash")

    (and (:signature pkg) (not (get-in pkg [:signature :openpgp]))
         (let [{:keys [bundle identity identity-regexp issuer of]} (:signature pkg)]
           (not (and (string? bundle) (string? issuer)
                     (or (string? identity) (string? identity-regexp))
                     (signed-part-valid? pkg of)))))
    (conj ":signature needs :bundle, :issuer and :identity or :identity-regexp; :of is :asset, :checksum, which needs :checksum, or {:file path} inside an archive asset")

    (and (map? (:signature pkg)) (not (get-in pkg [:signature :openpgp]))
         (contains? (:signature pkg) :repository)
         (not (signature/repository-valid? (get-in pkg [:signature :repository]))))
    (conj ":signature :repository is the GitHub repository whose workflow run signed, as OWNER/NAME")

    (get-in pkg [:signature :openpgp])
    (into (openpgp-problems pkg))))

(defn superseded-warning
  "The warning for a package whose definition names a successor, or nil."
  [{:keys [superseded-by]}]
  (when superseded-by
    (str "superseded by " superseded-by ", which breto install " superseded-by " installs; its commands may have other names")))

(defn- cargo-defaults
  "What a :cargo source fills in: the crate's download, checked against the
  checksum its index lists, and the binary named like the package. A crate
  built from :git downloads the archive of its commit, which nothing upstream
  lists a checksum for, so the commit in its URL is what pins the source and
  a lock file records the archive's hash."
  [pkg]
  (let [crate (get-in pkg [:source :cargo])
        git (get-in pkg [:source :git])]
    (merge (if git
             {:tag-prefix "" :strip 1 :verify false
              :asset (str crate "-{commit}.tar.gz")
              :url (cargo/archive-url git)
              :vars (merge {:commit {:match cargo/commit-match}} (:vars pkg))}
             {:tag-prefix "" :strip 1
              :asset (str crate "-{version}.crate")
              :url (cargo/download-url crate)
              :checksum {:json (cargo/index-url crate) :hash [{"vers" "{version}"} "cksum"]}})
           (when (nil? (:bins pkg))
             {:bins {(:name pkg) (str "bin/" (:name pkg))}}))))

(defn- ghcup-defaults
  "What a :ghcup source fills in: the generic bindist ghcup's metadata
  lists for `platform`, checked against the hash listed
  beside it, and where its commands are once ghcup has installed it."
  [pkg platform]
  (let [tool (get-in pkg [:source :ghcup])
        download (ghcup/download-path tool platform)]
    (merge {:tag-prefix "" :layout :tree
            :asset (str tool "-{version}-bindist")
            :url "{bindist}"
            :checksum {:json ghcup/metadata-url :hash (conj download "dlHash")}
            :vars (merge {:bindist {:json ghcup/metadata-url :path (conj download "dlUri")}} (:vars pkg))}
           (when-not (or (:bins pkg) (:bin-dir pkg))
             (ghcup/layout tool)))))

(defn- texlive-defaults
  "What a :texlive source fills in: the checksum file of the package
  database of its year's repository as the release breto checks exists, and
  every command in the binaries directory of `platform`."
  [pkg platform]
  (merge {:tag-prefix "" :layout :tree
          :asset texlive/manifest-name
          :url (str (texlive/repository (:source pkg)) "/tlpkg/texlive.tlpdb.sha512")}
         (when-not (or (:bins pkg) (:bin-dir pkg))
           {:bins {} :bin-dir (str "bin/" (texlive/arch platform))})))

(defn- complete
  "Fills in defaults for `platform` and validates one flat definition."
  [pkg platform]
  (let [pkg (merge {:tag-prefix "v" :strip 0 :layout :binary :links {}} pkg)
        pkg (cond-> pkg
              (= :go (source-kind pkg))
              (merge {:asset (go-binary (go-package pkg))
                      :url (str "https://proxy.golang.org/" (go-escape (get-in pkg [:source :go])) "/@v/{tag}.zip")})

              (= :pypi (source-kind pkg))
              (merge {:tag-prefix "" :layout :tree
                      :asset "requirements.txt"
                      :url (str "https://pypi.org/project/" (get-in pkg [:source :pypi]) "/{version}/")}
                     (when (nil? (:bins pkg))
                       {:bins {(:name pkg) (str "venv/bin/" (:name pkg))}}))

              (= :npm (source-kind pkg))
              (merge {:tag-prefix "" :layout :tree
                      :asset "package-lock.json"
                      :url (npm/registry-url (get-in pkg [:source :npm]) "/{version}")}
                     (when (nil? (:bins pkg))
                       {:bins {(:name pkg) (str "node_modules/.bin/" (:name pkg))}}))

              (= :cargo (source-kind pkg))
              (merge (cargo-defaults pkg))

              (= :ghcup (source-kind pkg))
              (merge (ghcup-defaults pkg platform))

              (= :texlive (source-kind pkg))
              (merge (texlive-defaults pkg platform))

              (= :coursier (source-kind pkg))
              (merge {:tag-prefix "" :layout :tree
                      :asset "jars.txt"
                      :url (coursier/pom-url (get-in pkg [:source :coursier]))}
                     (when (nil? (:bins pkg))
                       {:bins {(:name pkg) (str "bin/" (:name pkg))}}))

              (and (nil? (:url pkg)) (= :github (source-kind pkg)))
              (assoc :url (str "https://github.com/" (get-in pkg [:source :github])
                               "/releases/download/{tag}/{asset}"))

              (and (nil? (:url pkg)) (#{:forgejo :gitea} (source-kind pkg)))
              (assoc :url (str "https://" (get-in pkg [:source (source-kind pkg)])
                               "/releases/download/{tag}/{asset}"))

              (and (nil? (:bins pkg)) (:bin-dir pkg))
              (assoc :bins {})

              (and (nil? (:bins pkg)) (nil? (:bin-dir pkg)) (not (#{:pypi :npm :cargo :ghcup :coursier :texlive} (source-kind pkg))))
              (assoc :bins {(:name pkg) (case (archive-type (str (:asset pkg)))
                                          :raw "{asset}"
                                          (:gz :bz2 :zst) (unpacked-name (str (:asset pkg)))
                                          (:name pkg))}))]
    (when-let [ps (seq (problems pkg))]
      (throw (ex-info (str "invalid package " (pr-str (:name pkg)) ": " (str/join "; " ps))
                      {:breto/problem :invalid-package :package (:name pkg) :problems (vec ps)})))
    pkg))

(def neutral-kinds
  "Source kinds that build or resolve the package on the machine itself, so
  one definition serves every platform."
  #{:go :pypi :npm :cargo :coursier})

(defn- invalid! [definition problem]
  (throw (ex-info (str "invalid package " (pr-str (:name definition)) ": " problem)
                  {:breto/problem :invalid-package :package (:name definition) :problems [problem]})))

(defn- check-platforms! [{:keys [history platforms] :as definition}]
  (when-not (or (nil? (:source definition)) (map? (:source definition)))
    (invalid! definition (str ":source must be a map with exactly one of " (str/join ", " (sort source-kinds))
                              ", not " (pr-str (:source definition)))))
  (when-not (or (nil? platforms) (and (map? platforms) (every? map? (vals platforms))))
    (invalid! definition ":platforms maps platform names to maps of the keys that differ there"))
  (when-let [bad (seq (remove #(string? (:before %)) (concat history (mapcat :history (vals platforms)))))]
    (invalid! definition (str "every :history entry needs a :before version, not " (pr-str (first bad)))))
  (when (some? platforms)
    (when-let [unknown (seq (remove platform/known (keys platforms)))]
      (invalid! definition (str ":platforms names " (str/join ", " (map pr-str unknown))
                                ", which is none of " (str/join ", " (sort platform/known)))))
    (when-let [[p _] (first (filter (fn [[_ entry]] (some #{:source :name :platforms} (keys entry))) platforms))]
      (invalid! definition (str ":platforms " (pr-str p) " cannot change :source, :name or :platforms")))))

(defn- over-shared
  "The keys of the platform or history entry `over` merged over the
  definition `shared` it applies to, with the :revoked maps of both merged,
  so an entry adds revocations without dropping those it applies over."
  [shared over]
  (cond-> (merge shared over)
    (and (map? (:revoked shared)) (map? (:revoked over)))
    (assoc :revoked (merge (:revoked shared) (:revoked over)))))

(defn supported-platforms
  "The platforms `definition` has releases for: every one for a source that
  builds on the machine itself or that ghcup installs, those TeX Live has
  binaries for, else those its :platforms names."
  [{:keys [platforms] :as definition}]
  (let [kind (source-kind definition)]
    (cond
      (or (neutral-kinds kind) (= :ghcup kind)) (sort platform/known)
      (= :texlive kind) (texlive/supported-platforms)
      :else (sort (keys platforms)))))

(defn normalize
  "Validates a definition for `platform` and resolves its `:history`. The top
  level holds what every platform shares, and the :platforms entry of
  `platform` overrides keys on top of it. Each history entry overrides keys
  for every version older than its `:before`, on top of the entries with
  later boundaries; the history of the platform entry applies over that of
  the top level. Each entry is stored as the complete definition that
  applies below its boundary. A definition without releases for `platform`
  is marked :unsupported and keeps only its shared keys."
  [{:keys [history platforms] :as definition} platform]
  (check-platforms! definition)
  (let [supported (supported-platforms definition)
        base (dissoc definition :history :platforms)]
    (when (and (empty? supported) (not (neutral-kinds (source-kind definition))))
      (invalid! definition (str ":platforms names no platform; list each of "
                                (str/join ", " (sort platform/known)) " the package has releases for")))
    (if-not (some #{platform} supported)
      (assoc base :platform platform :supported (vec supported) :unsupported true :history [] ::definition definition)
      (let [entry (get platforms platform)
            over (dissoc entry :history)
            layered (concat (map #(vector :base %) history) (map #(vector :platform %) (:history entry)))
            entries (sort-by (comp :before second) #(version/compare %2 %1) layered)
            steps (rest (reductions (fn [[b p] [layer e]]
                                      (if (= :base layer) [(over-shared b (dissoc e :before)) p] [b (over-shared p (dissoc e :before))]))
                                    [base over] entries))]
        (assoc (complete (over-shared base over) platform)
               :history (mapv (fn [[_ e] [b p]] {:before (:before e) :package (complete (over-shared b p) platform)})
                              entries steps)
               :platform platform
               :supported (vec supported)
               ::definition definition)))))

(defn for-platform
  "`pkg` resolved for `platform` instead of the one it was loaded for."
  [pkg platform]
  (if (= platform (:platform pkg)) pkg (normalize (::definition pkg) platform)))

(defn at
  "The definition that applies to `version`; nil means the current releases."
  [pkg version]
  (or (when version
        (->> (:history pkg)
             (filter #(version/older? version (:before %)))
             last
             :package))
      pkg))

(defn revocation
  "The reason `version` of `pkg` is revoked, or nil when it is not. A
  revocation in a :history entry counts for the versions that entry covers."
  [pkg version]
  (when version
    (or (get (:revoked pkg) version)
        (get (:revoked (at pkg version)) version))))

(defn revoked!
  "Throws :revoked when `version` of `pkg` is revoked, before anything of it
  is downloaded or activated."
  [pkg version]
  (when-let [reason (revocation pkg version)]
    (throw (ex-info (str (:name pkg) " " version " is revoked: " reason)
                    {:breto/problem :revoked :package (:name pkg) :version version :reason reason}))))

(defn excluded
  "The versions of `pkg` never chosen as its latest: those :skip and
  :revoked name."
  [pkg]
  (into (set (:skip pkg)) (keys (:revoked pkg))))

(defn version-of-tag [{:keys [tag-prefix name]} tag]
  (if (str/starts-with? tag tag-prefix)
    (subs tag (count tag-prefix))
    (throw (ex-info (str name ": tag " tag " does not start with " (pr-str tag-prefix))
                    {:breto/problem :tag-prefix :package name :tag tag :tag-prefix tag-prefix}))))

(defn tag-of-version [{:keys [tag-prefix source] :as pkg} version]
  (if (rolling? pkg)
    (:tag source)
    (str tag-prefix version)))

(defn- sibling-url
  "Resolves a checksum file name next to the asset URL; full URLs pass through."
  [asset-url checksum]
  (if (str/includes? checksum "://")
    checksum
    (str (subs asset-url 0 (inc (str/last-index-of asset-url "/"))) checksum)))

(defn- derived
  "The value of one of `:vars`: the first group of :match in `version`, or
  the whole match without a group, or `version` with :replace applied."
  [pkg k {:keys [match replace]} version]
  (if match
    (let [m (re-find (re-pattern match) version)]
      (cond
        (nil? m) (throw (ex-info (str (:name pkg) ": version " version " does not match the " k " pattern " match)
                                 {:breto/problem :invalid-package :package (:name pkg)
                                  :problems [(str ":vars " k " does not match version " version)]}))
        (string? m) m
        :else (or (some identity (rest m))
                  (throw (ex-info (str (:name pkg) ": the groups of the " k " pattern " match " match nothing in version " version)
                                  {:breto/problem :invalid-package :package (:name pkg)
                                   :problems [(str ":vars " k " matches version " version " without any group")]})))))
    (str/replace version (first replace) (second replace))))

(defn fetched-vars
  "The :vars of `pkg` read from a document, {:text URL :match REGEX} or
  {:json URL :path [path]}."
  [pkg]
  (into {} (filter (comp #(or (:text %) (:json %)) val)) (:vars pkg)))

(defn template-vars
  "The placeholders of `release`. A var read from a document takes its value
  from the release's :fetched; a release built without fetching, as for the
  commands of an installed version, keeps its placeholder, which only the
  download names use."
  [{:keys [name vars] :as pkg} {:keys [tag version fetched]}]
  (into {:name name :tag (or tag "") :version (or version "") :repo (or (repo pkg) "")}
        (when (seq version)
          (for [[k spec] vars]
            [k (if (or (:text spec) (:json spec))
                 (get fetched k (str "{" (clojure.core/name k) "}"))
                 (derived pkg k spec version))]))))

(defn- file-name!
  "`asset-name` when it is a single file name. The download is written to
  that name in a work directory before anything verifies it, and a :vars
  value read from an upstream document can be part of it."
  [pkg asset-name]
  (when (or (str/blank? asset-name) (re-find #"[/\\]" asset-name) (#{"." ".."} asset-name))
    (throw (ex-info (str (:name pkg) ": the asset " (pr-str asset-name) " is no file name")
                    {:breto/problem :asset-name :package (:name pkg) :asset asset-name})))
  asset-name)

(defn artifact
  "Everything needed to fetch and unpack one release of `pkg`."
  [{:keys [asset url checksum bins signature] :as pkg} release]
  (let [vars (template-vars pkg release)
        asset-name (file-name! pkg (template/render asset vars))
        asset-url (template/render url (assoc vars
                                              :asset asset-name
                                              :tag (str/replace (:tag vars) "/" "%2F")))
        file-vars (assoc vars :asset asset-name)]
    {:asset asset-name
     :url asset-url
     :checksum-url (some->> (if (map? checksum) (or (:json checksum) (:text checksum)) checksum)
                            (#(template/render % file-vars))
                            (sibling-url asset-url))
     :checksum-path (when (:hash checksum)
                      (mapv #(cond (string? %) (template/render % file-vars)
                                   (map? %) (update-vals % (fn [v] (template/render v file-vars)))
                                   :else %)
                            (:hash checksum)))
     ;; The values fill the pattern as literal text, so a `+` or `.` in an
     ;; asset name matches only itself.
     :checksum-match (when-let [pattern (:match checksum)]
                       (template/render pattern (update-vals file-vars #(some-> % str java.util.regex.Pattern/quote))))
     :signature (when-let [{:keys [bundle] :as sig} signature]
                  (-> sig
                      (cond-> bundle (assoc :bundle-url (sibling-url asset-url (template/render bundle file-vars))))
                      (update :identity #(some-> % (template/render file-vars)))
                      (update :of #(if (map? %) (update % :file template/render file-vars) (or % :asset)))))
     :archive (archive-type asset-name)
     :bins (update-vals bins #(template/render % file-vars))}))

(defn- stored-name
  "The command name a binary is kept under: the command named like the file
  itself when there is one, else the first of its commands by name."
  [bins path]
  (let [links (sort (keep (fn [[link p]] (when (= p path) link)) bins))
        own (file-name path)]
    (if (some #{own} links) own (first links))))

(defn stored-files
  "Path inside the unpacked archive to the name the binary layout keeps it
  under. A package with a single binary keeps it under the package name;
  several binaries are each kept once under one of their command names."
  [{:keys [name]} {:keys [bins]}]
  (let [paths (distinct (vals bins))]
    (if (= 1 (count paths))
      {(first paths) name}
      (into {} (map (fn [path] [path (stored-name bins path)])) paths))))

(defn bin-paths
  "Command name to path inside an installed version directory. The binary
  layout keeps each binary under a command name; the tree layout keeps the
  whole archive."
  [{:keys [layout] :as pkg} {:keys [bins] :as artifact}]
  (if (= :binary layout)
    (update-vals bins (stored-files pkg artifact))
    bins))
