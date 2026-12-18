;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.config
  (:require [babashka.fs :as fs]
            [breto.edn-text :as edn-text]
            [briko.paths :as paths]
            [clojure.string :as str]))

(defn default-path
  "BRETO_CONFIG, else config.edn in breto's directory below XDG_CONFIG_HOME."
  []
  (let [explicit (System/getenv "BRETO_CONFIG")]
    (if (str/blank? explicit)
      (str (fs/path (paths/config-home) "breto" "config.edn"))
      explicit)))

(defn default-bin-dir
  "Of ~/.local/bin and ~/bin, the one `path` lists first, else ~/.local/bin:
  a directory the user owns, which no other tool fills."
  [home path]
  (let [candidates (map #(str (fs/path home %)) [".local/bin" "bin"])
        entries (map #(str/replace % #"/+$" "") (str/split (or path "") #":"))]
    (or (first (filter (set candidates) entries))
        (first candidates))))

(defn desktop-dir
  "Where desktop entries are linked on the operating system `os`, the
  os.name property: the applications directory below XDG_DATA_HOME on Linux
  and the BSDs, and none elsewhere, since macOS and Windows read no desktop
  entries."
  [os]
  (when (re-find #"(?i)linux|bsd" (str os))
    (str (fs/path (paths/data-home) "applications"))))

(defn defaults []
  {:store (str (fs/path (paths/data-home) "breto" "installations"))
   :bin-dir (default-bin-dir (paths/home) (System/getenv "PATH"))
   :registries [{:github "metio/packages"}]
   :extra-registries []
   :packages []
   :pins {}
   :keep 3
   :prune false
   :projects {}
   :token-command nil
   :lockfile nil
   :require-locked false
   :cosign nil
   :hooks {}
   :notifier :auto
   :messages {}
   :hook-timeout 30
   :finder :auto
   :env-dir (str (fs/path (paths/data-home) "breto" "envs"))
   :python "3.13"
   :python-dir (str (fs/path (paths/data-home) "breto" "python"))
   :man-dir (str (fs/path (paths/data-home) "man"))
   :completion-dirs {:bash (str (fs/path (paths/data-home) "bash-completion" "completions"))
                     :zsh (str (fs/path (paths/data-home) "zsh" "site-functions"))
                     :fish (str (fs/path (paths/config-home) "fish" "completions"))}
   :desktop-dir (desktop-dir (System/getProperty "os.name"))
   :desktop-entries true})

(def ^:private home-paths
  "The values of the configuration that name files, each with `~` expanded."
  [[:store] [:bin-dir] [:lockfile] [:cosign] [:env-dir] [:python-dir] [:man-dir]
   [:completion-dirs] [:desktop-dir] [:registries] [:extra-registries]])

(defn- string-or-nil? [v] (or (nil? v) (string? v)))

(def ^:private key-types
  "The keys of the configuration whose type breto checks on load, each with
  the test its value must pass and the form the refusal names."
  [[:packages #(and (sequential? %) (every? string? %)) "a vector of package and group names, strings"]
   [:pins map? "a map of package names to versions"]
   [:keep pos-int? "a positive integer"]
   [:prune boolean? "true or false"]
   [:require-locked boolean? "true or false"]
   [:desktop-entries boolean? "true or false"]
   [:hook-timeout #(and (number? %) (pos? %)) "a positive number of seconds"]
   [:python string? "a Python version, a string"]
   [:registries sequential? "a vector of registries"]
   [:extra-registries sequential? "a vector of registries"]
   [:store string? "a path, a string"]
   [:bin-dir string? "a path, a string"]
   [:env-dir string-or-nil? "a path, a string, or nil"]
   [:python-dir string-or-nil? "a path, a string, or nil"]
   [:man-dir string-or-nil? "a path, a string, or nil"]
   [:lockfile string-or-nil? "a path, a string, or nil"]
   [:desktop-dir string-or-nil? "a path, a string, or nil"]])

(defn- check-types!
  "Refuses `config`, read from `path`, when one of `key-types` holds a value
  of another type, naming the file and the key, since the commands would
  otherwise fail far from the slip."
  [path config]
  (doseq [[k valid? expected] key-types
          :let [v (get config k)]
          :when (not (valid? v))]
    (throw (ex-info (str path ": " k " must be " expected ", not " (pr-str v))
                    {:breto/problem :invalid-config :file path :key k :value v :expected expected}))))

(defn load-config
  "Reads the EDN config at `path`, which must hold a map, over the defaults. A
  missing file, a link whose target is missing, and a file without a form,
  empty or only comments, all mean the defaults; a refusal names the file.
  :extra-registries are read after :registries, so a config adds to the
  default registries with them and replaces the defaults with :registries."
  [path]
  (let [config (paths/load-edn-config (str path) (defaults)
                                      {:edn edn-text/options :home-paths home-paths
                                       :empty :defaults :dangling :missing})]
    (check-types! (str path) config)
    (-> config
        (update :registries #(vec (concat % (:extra-registries config))))
        (dissoc :extra-registries))))
