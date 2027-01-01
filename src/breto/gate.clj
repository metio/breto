;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.gate
  "The answers of breto env that need neither the registry nor breto's
  commands: outside a project, the shell code that leaves one, and for a
  project the user has not allowed, the refusal. The shell hook runs breto
  env on entering every project, and loading the commands and reading the
  registry's definitions costs seconds, so these answers come first. Every
  other case is nil, and breto.runner runs the command in full.

  An answer here must be the one the full command gives. So the gate steps
  aside for --only and --shell github, a configuration whose :platform or
  :registries the full command refuses, and a published registry the full
  command would install before deciding, since the groups it brings may
  change the project's files."
  (:require [breto.catalog :as catalog]
            [breto.config :as config]
            [breto.env :as env]
            [breto.groups :as groups]
            [breto.platform :as platform]
            [breto.project :as project]
            [breto.remote :as remote]
            [breto.trust :as trust]
            [clojure.string :as str]))

(defn- settled-config
  "The configuration `opts` name, or nil when the full command has more to
  do with it than reading it: refusing its :platform or a :registries entry,
  or installing a published registry first."
  [opts]
  (let [config (cond-> (config/load-config (or (:config opts) (config/default-path)))
                 (:platform opts) (assoc :platform (:platform opts)))
        remotes (filter remote/remote? (:registries config))]
    (when (and (or (nil? (:platform config)) (platform/known (:platform config)))
               (not-any? (comp seq remote/problems) remotes)
               (or (false? (:install opts)) (every? #(remote/dir config %) remotes)))
      config)))

(defn- registry-groups
  "The groups of breto and of the :registries directories of `config`."
  [config]
  (groups/load-groups (catalog/builtin)
                      (keep #(if (remote/remote? %) (remote/dir config %) %) (:registries config))
                      (keep #(when (remote/remote? %) (remote/dir config %)) (:registries config))))

(defn env
  "What breto env answers for `opts` without the registry, printing it as
  the full command would, or nil when the full command has to run. A project
  using an invalid group throws the error of that group, as the full command
  does.
  `overrides` may hold :trust, the store of the user's decisions."
  [opts overrides]
  (when (and (nil? (:only opts)) (not= "github" (:shell opts)))
    (when-let [config (settled-config opts)]
      (if-let [dir (project/find-dir (or (:dir opts) "."))]
        (let [verdict (trust/status (or (:trust overrides) (trust/store)) (registry-groups config) dir)]
          (when-not (= :allowed verdict)
            (when-let [line (trust/refusal dir verdict)]
              (binding [*out* *err*] (println line)))
            :breto/not-allowed))
        (let [code (env/leaving (if (= "fish" (:shell opts)) :fish :sh)
                                (env/path-outside config (System/getenv "PATH")))]
          (when-not (str/blank? code) (println code))
          0)))))
