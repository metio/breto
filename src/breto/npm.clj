;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.npm
  "Packages installed with npm from the npm registry into a directory of
  their own. npm checks every tarball against the integrity hash the registry
  publishes for it and records the resolution in package-lock.json; the hash
  of that file is what a lock file records, read without the deprecation
  messages npm copies into it. Resolving again with the same cut-off time,
  --before, and the same npm gives the same file, since the registry never
  replaces a published version, except for those messages: a maintainer can
  deprecate a version at any time, --before does not hold the message back,
  and it decides nothing about the install. Each build starts from an
  empty cache of its own, so no earlier resolution on the host can leak into
  it. npm records each package relative to the prefix, and against the real
  path of node_modules, so the prefix must be a real path too: through a
  symlink, such as /home to /var/home, the lock file would name the build
  directory instead."
  (:require [babashka.fs :as fs]
            [breto.checksum :as checksum]
            [breto.document :as document]
            [breto.proc :as proc]
            [breto.template :as template]
            [briko.digest :as digest]
            [briko.json :as json]
            [clojure.string :as str]))

(def registry "https://registry.npmjs.org/")

(defn registry-url
  "The registry document of the package `name`, with the scope separator of a
  scoped name escaped."
  [name suffix]
  (str registry (str/replace name "/" "%2F") suffix))

(defn arguments
  "The arguments of `npm install` for `spec` into `prefix`. They come before
  any configuration of the user's own: npm reads neither the user's nor the
  global npmrc, reading the empty files userrc and globalrc in `config`
  instead, keeps its cache in `cache`, runs no install scripts, and considers
  only versions published before `before`. npm refuses to load one file as
  both."
  [spec prefix config cache before]
  ["install" "--prefix" (str prefix) "--registry" registry
   "--userconfig" (str (fs/path config "userrc")) "--globalconfig" (str (fs/path config "globalrc"))
   "--cache" (str cache)
   "--before" before "--ignore-scripts" "--save-exact" "--omit=dev"
   "--no-audit" "--no-fund" "--update-notifier=false" "--loglevel=error"
   spec])

(defn- configuration-variable?
  "Whether the environment variable `name` configures npm, which reads every
  npm_config_ variable in any case as a setting."
  [name]
  (str/starts-with? (str/lower-case name) "npm_config_"))

(def ^:private addon-script
  "The program node runs for the prebuilt addons of a package. `target`
  prints the slot a prebuilt addon is published for, named as node-gyp
  based installers such as install-artifact-from-github name it:
  PLATFORM-ARCH-ABI, with linux-musl for a node without glibc. `unpack`
  decompresses a downloaded addon, brotli for .br and gzip for .gz, into
  place. `load` loads an addon, which fails for one built for another node
  ABI or platform."
  (str "const [mode, a, b, c] = process.argv.slice(1);"
       "const fs = require('fs'), zlib = require('zlib');"
       "if (mode === 'target') {"
       "  let platform = process.platform;"
       "  if (platform === 'linux' && !process.report.getReport().header.glibcVersionRuntime) platform = 'linux-musl';"
       "  console.log(platform + '-' + process.arch + '-' + process.versions.modules);"
       "} else if (mode === 'unpack') {"
       "  const data = fs.readFileSync(b);"
       "  fs.writeFileSync(c, a === 'br' ? zlib.brotliDecompressSync(data) : a === 'gz' ? zlib.gunzipSync(data) : data);"
       "} else if (mode === 'load') {"
       "  require(a);"
       "} else {"
       "  process.exit(2);"
       "}"))

(defn- run-node!
  "Runs `addon-script` in `mode` with `args` on `node`, returning its trimmed
  stdout, and throws `problem` naming `what` when it fails."
  [run node work mode args what problem context]
  (let [{:keys [exit out err]} (run {:command (into [(str node) "-e" addon-script mode] (map str args))
                                     :env {} :dir work})]
    (when-not (zero? exit)
      (throw (ex-info (str what " failed: " (str/trim (str err)))
                      (assoc context :breto/problem problem :output (str/trim (str err out))))))
    (str/trim (str out))))

(defn- compression
  "How the addon at `url` is compressed: br, gz or none."
  [url]
  (cond (str/ends-with? url ".br") "br"
        (str/ends-with? url ".gz") "gz"
        :else "none"))

(defn place-addons!
  "Places the prebuilt native addons the :addons of `pkg`'s source pin into
  the packages npm installed under `unpacked`, since npm ran no install
  script to fetch or build them. Each addon names the version of its package
  that npm must have resolved, the URL template of the asset, the path of
  the addon inside the package, and the SHA-256 of the asset of each target.
  `node` reports the target, decompresses the verified download and loads
  the placed addon once, so an addon this node cannot load fails the
  install. Returns the name of each placed addon's package -> {:version
  :target :sha256}, the hash of the asset it came from, or nil when the
  source pins none."
  [io pkg node unpacked work context]
  (let [run (or (:run-in io) proc/run-in)
        addons (get-in pkg [:source :addons])]
    (when (seq addons)
      (let [target (run-node! run node work "target" [] "asking node for its addon target" :npm-addon-failed context)]
        (into (sorted-map)
              (for [[package {:keys [version url file sha256]}] (sort-by key addons)]
                (let [context (assoc context :addon package :target target)
                      manifest (fs/path unpacked "node_modules" package "package.json")
                      resolved (when (fs/exists? manifest) (get (document/read-json (str manifest) (slurp (str manifest))) "version"))
                      want (get sha256 target)]
                  (when-not (= version resolved)
                    (throw (ex-info (if resolved
                                      (str (:name pkg) " pins the addon of " package " " version ", and npm resolved " package " " resolved)
                                      (str (:name pkg) " pins the addon of " package " " version ", and npm installed no " package))
                                    (assoc context :breto/problem :npm-addon-mismatch :expected version :actual resolved))))
                  (when-not want
                    (throw (ex-info (str (:name pkg) " pins no addon of " package " " version " for the target " target
                                         " of this node; it pins " (str/join ", " (sort (keys sha256))))
                                    (assoc context :breto/problem :npm-addon-unsupported :supported (vec (sort (keys sha256)))))))
                  (let [url (template/render url {:version version :target target})
                        download (fs/path work (str "addon-" (str/replace package "/" "%2F") "-" (fs/file-name url)))
                        dest (fs/path unpacked "node_modules" package file)
                        context (assoc context :url url)]
                    ((:download! io) url download)
                    (checksum/verify! download (str package " addon " target) want :definition)
                    (fs/create-dirs (fs/parent dest))
                    (run-node! run node work "unpack" [(compression url) download dest]
                               (str "unpacking the addon of " package) :npm-addon-failed context)
                    (run-node! run node work "load" [dest]
                               (str "loading the addon of " package " " version " for " target) :npm-addon-failed context)
                    [package {:version version :target target :sha256 (str/lower-case want)}]))))))))

(def ^:private deprecation-line
  "A line of package-lock.json holding the deprecation message of an entry
  under \"packages\", indented as npm writes the keys of those entries. The
  value is one JSON string, so a dependency named deprecated, whose value is
  a version range one level deeper or an entry object, never matches."
  #"^      \"deprecated\": \"(?:[^\"\\]|\\.)*\",?$")

(defn- without-deprecations
  "The parsed lock `value` without the deprecation message of any entry
  under \"packages\"."
  [value]
  (if (map? (get value "packages"))
    (update value "packages" update-vals
            (fn [entry] (if (and (map? entry) (string? (get entry "deprecated"))) (dissoc entry "deprecated") entry)))
    value))

(defn- parse-lock [text]
  (json/parse-string text {:max-bytes (* 128 1024 1024)}))

(defn resolution
  "The text of the package-lock.json `text` with the line of every
  deprecation message npm copied into it from the registry removed, and the
  comma before it when it was the last key of its entry. A text without such
  a message is returned unchanged. When the result would not parse to the
  same lock without those messages, as for a text written in another layout,
  the text is returned unchanged too, so a resolution is hashed as npm wrote
  it rather than misread."
  [text]
  (if-not (str/includes? text "\"deprecated\"")
    text
    (let [kept (reduce (fn [out line]
                         (cond (not (re-matches deprecation-line line)) (conj out line)
                               (or (str/ends-with? line ",") (empty? out)) out
                               :else (conj (pop out) (str/replace (peek out) #",$" ""))))
                       [] (str/split text #"\n" -1))
          result (str/join "\n" kept)]
      (try
        (if (= (without-deprecations (parse-lock text)) (parse-lock result)) result text)
        (catch clojure.lang.ExceptionInfo e
          (if (json/refusal? e) text (throw e)))))))

(defn lock-hashes
  "The SHA-256 hashes a lock entry may hold for the package-lock.json at
  `file`: first that of its resolution without deprecation messages, which
  breto records, then that of the file as npm wrote it, which lock entries
  written before breto left those messages out hold. Both are the same for a
  file without deprecation messages."
  [file]
  (let [raw (digest/checksum-hex-file :sha256 (str file))
        text (slurp (str file) :encoding "UTF-8")
        stripped (resolution text)]
    (distinct [(if (= stripped text) raw (digest/hex (digest/sha256 stripped))) raw])))

(defn build!
  "Installs the release of `pkg` with `npm`, the path of an npm command whose
  directory also holds `node`, into `work`/unpacked, returning {:file :lock
  :unpacked :exclude-newer :addons}: the resolution to hash, the lock file
  npm wrote, the directory to place, the cut-off it was resolved with,
  `exclude-newer` when a lock file gave one, and the prebuilt addons placed
  into it, when the source pins any. The resolution is the lock file itself
  unless it holds deprecation messages, which a copy of it in `work` leaves
  out."
  [io pkg release work npm exclude-newer now context]
  (when-not npm
    (throw (ex-info (str (:name pkg) " is installed with npm, and no npm is installed; install node first")
                    (assoc context :breto/problem :npm-missing))))
  (let [before (or exclude-newer now)
        work (fs/real-path work)
        unpacked (fs/path work "unpacked")
        config (fs/path work "npmrc")
        spec (str (get-in pkg [:source :npm]) "@" (:version release))
        args (arguments spec unpacked config (fs/path work "npm-cache") before)
        run (or (:run-in io) proc/run-in)
        path (str (fs/parent npm) (some->> (System/getenv "PATH") (str ":")))
        unset (filter configuration-variable? (keys (System/getenv)))]
    (fs/create-dirs unpacked)
    (fs/create-dirs config)
    (run! #(spit (str (fs/path config %)) "") ["userrc" "globalrc"])
    (let [{:keys [exit out err]} (run {:command (cons npm args) :env {"PATH" path} :unset unset :dir work})]
      (when-not (zero? exit)
        (throw (ex-info (str "npm install " spec " failed: " (str/trim (str err)))
                        (assoc context :breto/problem :npm-failed :command (vec (cons "npm" args))
                               :output (str/trim (str err out)))))))
    (let [lock (fs/path unpacked "package-lock.json")
          text (slurp (str lock) :encoding "UTF-8")
          stripped (resolution text)
          file (if (= stripped text)
                 lock
                 (let [file (fs/path work "resolution" "package-lock.json")]
                   (fs/create-dirs (fs/parent file))
                   (spit (str file) stripped :encoding "UTF-8")
                   file))
          addons (place-addons! io pkg (fs/path (fs/parent npm) "node") unpacked work context)]
      (cond-> {:file file :lock lock :unpacked unpacked :exclude-newer before}
        addons (assoc :addons addons)))))

(defn addons-moved?
  "Whether the :addons of `pkg`'s source pin other prebuilt addons than
  `recorded`, those an installed version was built with: another package,
  version, or hash for the target it was built for."
  [pkg recorded]
  (let [pinned (get-in pkg [:source :addons])]
    (or (not= (set (keys pinned)) (set (keys recorded)))
        (some (fn [[package {:keys [version target sha256]}]]
                (let [pin (get pinned package)]
                  (or (not= version (:version pin))
                      (not= sha256 (some-> (get (:sha256 pin) target) str/lower-case)))))
              recorded)
        false)))
