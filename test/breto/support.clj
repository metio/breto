;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.support
  "A temporary home for a test and a fake network, so whole commands run
  without touching the user's files or the internet."
  (:require [babashka.classpath :as classpath]
            [babashka.fs :as fs]
            [breto.checksum :as checksum]
            [breto.main :as main]
            [breto.package :as package]
            [breto.platform :as platform]
            [breto.registry :as registry]
            [breto.report :as report]
            [breto.sealed :as sealed]
            [clojure.string :as str]))

(def ^:dynamic *root* nil)

(defn absolute-classpath
  "This process's classpath, briko's sources included, with every entry
  absolute, for a babashka the test starts in another directory."
  []
  (->> (str/split (classpath/get-classpath) #":")
       (remove str/blank?)
       (map #(str (fs/absolutize %)))
       (str/join ":")))

(defn with-root
  "A fixture binding *root* to a fresh directory, and the saved reports into it."
  [t]
  (let [root (fs/create-temp-dir {:prefix "breto-test-"})]
    (try (binding [*root* root report/*state-home* (str (fs/path root "state"))] (t))
         (finally (sealed/delete-tree! root)))))

(defn path [& parts]
  (str (apply fs/path *root* parts)))

(defn everywhere
  "`definition` with an entry for every platform when it downloads a release
  and lists none, so a test definition serves whichever platform runs the
  tests."
  [definition]
  (let [kind (package/source-kind definition)]
    (if (or (:platforms definition) (package/neutral-kinds kind) (#{:ghcup :texlive} kind))
      definition
      (assoc definition :platforms (zipmap platform/known (repeat {}))))))

(defn normalize
  "The test definition resolved for `platform`, by default the one running
  the tests."
  ([definition] (normalize definition (platform/detect)))
  ([definition platform] (package/normalize (everywhere definition) platform)))

(defn load-registry
  "The definitions of `dirs` and `builtin` resolved for the platform running
  the tests."
  ([dirs] (load-registry nil dirs))
  ([builtin dirs] (registry/load-registry builtin dirs (platform/detect))))

(defn define!
  "Writes the definition of package `name` into the test registry."
  [name definition]
  (fs/create-dirs (path "packages"))
  (spit (path "packages" (str name ".edn")) (pr-str (everywhere definition))))

(defn file!
  "Writes `content` to a file under the test root and returns its path."
  [name content]
  (fs/create-dirs (path "files"))
  (spit (path "files" name) content)
  (path "files" name))

(defn sha256 [file]
  (checksum/digest "SHA-256" file))

(defn fake-io
  "Serves `files` (URL to local file) for downloads and `texts` (URL to body,
  or a function of the headers) for everything else; any other URL is a 404.
  `requests` collects every URL asked for."
  [files texts requests]
  {:download! (fn [url dest & [on-bytes]]
                (swap! requests conj url)
                (if-let [file (get files url)]
                  (do (fs/copy file dest {:replace-existing true})
                      (when on-bytes (on-bytes (fs/size file) (fs/size file))))
                  (throw (ex-info (str "GET " url " returned 404")
                                  {:breto/problem :http-status :url url :status 404 :headers {}}))))
   :get-text (fn [url headers]
               (swap! requests conj url)
               (let [body (get texts url)]
                 (cond
                   (fn? body) (body headers)
                   body body
                   :else (throw (ex-info (str "GET " url " returned 404")
                                         {:breto/problem :http-status :url url :status 404 :headers {}})))))
   :exists? (fn [url]
              (swap! requests conj url)
              (or (contains? files url) (contains? texts url)))
   :upstream-wait (constantly 0)
   :github-token (constantly nil)
   :which (constantly nil)})

(defn breto!
  "Runs breto with `args` against the test registry, store and bin directory,
  `config` merged into the configuration and `overrides` into the context.
  env and exec run on a project the user allowed first with breto allow,
  unless `overrides` holds ::no-allow. Returns the exit code, printed output
  and progress events."
  ([config args] (breto! config args {}))
  ([config args overrides]
   (spit (path "config.edn") (pr-str (merge {:store (path "store") :bin-dir (path "bin")
                                             :registries [(path "packages")]
                                             :env-dir (path "envs") :python-dir (path "python") :man-dir (path "man")
                                             :completion-dirs {:bash (path "completions" "bash") :zsh (path "completions" "zsh")
                                                               :fish (path "completions" "fish")}}
                                            config)))
   (when (and (#{"env" "exec"} (first args)) (not (::no-allow overrides)))
     ;; the user allows the project, as they would before entering it; a
     ;; test of the allowance itself passes ::no-allow
     (when-let [dir (second (drop-while #(not= "--dir" %) args))]
       (binding [*out* (java.io.StringWriter.) *err* (java.io.StringWriter.)]
         (try (main/run ["--config" (path "config.edn") "allow" "--dir" dir]
                        (merge {:io (fake-io {} {} (atom []))} (dissoc overrides ::no-allow)))
              (catch Exception _ nil)))))
   (let [out (java.io.StringWriter.)
         events (atom [])
         slept (atom 0)
         code (binding [*out* out]
                (main/run (concat ["--config" (path "config.edn")] args)
                          (merge {:io (fake-io {} {} (atom []))
                                  :reporter (fn [_] #(swap! events conj %))
                                  :sleep-second! #(swap! slept inc)}
                                 (dissoc overrides ::no-allow))))]
     {:code code :out (str out) :events @events :slept @slept})))
