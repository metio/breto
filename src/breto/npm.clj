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
            [breto.proc :as proc]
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
  :unpacked :exclude-newer}: the resolution to hash, the lock file npm wrote,
  the directory to place, and the cut-off it was resolved with,
  `exclude-newer` when a lock file gave one. The resolution is the lock file
  itself unless it holds deprecation messages, which a copy of it in `work`
  leaves out."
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
                   file))]
      {:file file :lock lock :unpacked unpacked :exclude-newer before})))
