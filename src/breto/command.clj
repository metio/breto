;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.command
  "The shape of a command and of variables, which project files, groups and
  package definitions share."
  (:require [babashka.fs :as fs]
            [breto.platform :as platform]
            [breto.secrets :as secrets]
            [clojure.string :as str]))

(def refused-env-names
  "Variables no project, group, profile or package may set. PATH and
  BRETO_* belong to breto. The others make programs a user runs in any
  directory, not only the project's tools, load or run code the project
  chose: the dynamic loader's (LD_*, DYLD_*, GCONV_PATH), the shell's
  start-up files, prompts, options and exported functions, the home
  directory and the configuration directory dotfiles are found through
  (git reads its global configuration below XDG_CONFIG_HOME), terminal
  descriptions, and the programs git, ssh, sudo and terminal tools start
  on their own (all of GIT_*, the askpass helpers, editors, the commands
  vim runs at start-up, and pagers). Options of a toolchain's runtime,
  such as NODE_OPTIONS or JAVA_TOOL_OPTIONS, stay allowed, because
  projects set them for their own tools; the user's allowance of the
  project file covers them. Each entry is an exact name, or a prefix when it ends in *."
  ["PATH" "BRETO_*"
   "LD_*" "DYLD_*" "GCONV_PATH" "LOCPATH" "HOSTALIASES"
   "BASH_ENV" "ENV" "BASH_FUNC_*" "PROMPT_COMMAND" "PS0" "PS1" "PS2" "PS3" "PS4"
   "SHELLOPTS" "BASHOPTS" "IFS" "CDPATH" "GLOBIGNORE" "ZDOTDIR" "HOME" "XDG_CONFIG_HOME" "SHELL" "TERMINFO" "TERMINFO_DIRS" "INPUTRC"
   "GIT_*" "SSH_ASKPASS" "SSH_ASKPASS_REQUIRE" "SUDO_ASKPASS" "SSH_AUTH_SOCK"
   "EDITOR" "VISUAL" "VIMINIT" "GVIMINIT" "EXINIT" "PAGER" "MANPAGER" "BROWSER" "LESSOPEN" "LESSCLOSE"])

(defn refused-env-name?
  "Whether `name` is one of `refused-env-names`."
  [name]
  (some (fn [entry]
          (if (str/ends-with? entry "*")
            (str/starts-with? name (subs entry 0 (dec (count entry))))
            (= entry name)))
        refused-env-names))

(defn env-problems
  "What is wrong with `env`, the :env of a project, group, profile option or
  command: each name a shell variable none of `refused-env-names`, each
  value a string or a secret spec breto run fetches; see breto.secrets."
  [env]
  (cond
    (not (and (map? env)
              (every? (fn [[k _]] (and (string? k) (re-matches #"[A-Za-z_][A-Za-z0-9_]*" k))) env)))
    [":env maps variable names to strings or secrets"]

    (some (fn [[k v]] (secrets/value-problem k v)) env)
    (vec (keep (fn [[k v]] (secrets/value-problem k v)) (sort-by key env)))

    :else
    (when-let [refused (seq (sort (filter refused-env-name? (keys env))))]
      [(str ":env may not set " (str/join ", " refused)
            ": PATH and BRETO_* belong to breto, and variables that make other programs load or run code"
            " on their own (LD_*, DYLD_*, GIT_*, BASH_ENV, PROMPT_COMMAND, EDITOR and the like) are refused")])))

(defn- run-valid? [run]
  (or (and (string? run) (not (str/blank? run)))
      (and (vector? run) (seq run) (every? string? run))))

(defn limits-problems
  "What is wrong with `limits`, the resources a command may use at most."
  [limits]
  (let [{:keys [cpus memory io-weight]} limits]
    (cond-> []
      (not (and (map? limits) (seq limits) (every? #{:cpus :memory :io-weight} (keys limits))))
      (conj ":limits maps :cpus, :memory and :io-weight to their values")

      (and (some? cpus) (not (and (number? cpus) (pos? cpus))))
      (conj ":limits :cpus is a positive number of CPUs, such as 6 or 1.5")

      (and (some? memory) (not (or (pos-int? memory)
                                   (and (string? memory) (re-matches #"[1-9][0-9]*[KMGT]?" memory)))))
      (conj ":limits :memory is a number of bytes or a string such as \"14G\", with K, M, G or T")

      (and (some? io-weight) (not (and (int? io-weight) (<= 1 io-weight 10000))))
      (conj ":limits :io-weight is an integer from 1 to 10000"))))

(defn problems [name {:keys [run depends description env platforms dir limits] :as command}]
  (let [entry-valid? (fn [e] (and (map? e) (every? #{:run :env :limits} (keys e))
                                  (or (nil? (:run e)) (run-valid? (:run e)))
                                  (empty? (env-problems (:env e {})))
                                  (or (nil? (:limits e)) (empty? (limits-problems (:limits e))))))]
    (cond-> []
      (not (re-matches #"[A-Za-z0-9][A-Za-z0-9._-]*" (str name)))
      (conj (str "command name " (pr-str name) " needs letters, digits, ., _ and - only"))

      (not (map? command))
      (conj (str "command " name " must be a map with :run, :depends or both"))

      (and (map? command) (nil? run) (empty? depends))
      (conj (str "command " name " needs :run, :depends or both"))

      (and (some? run) (not (run-valid? run)))
      (conj (str "command " name ": :run is a shell line or a vector of program and arguments"))

      (and (some? depends) (not (and (vector? depends) (every? string? depends))))
      (conj (str "command " name ": :depends is a vector of command names"))

      (and (some? description) (not (string? description)))
      (conj (str "command " name ": :description is a string"))

      (and (some? dir) (not (and (string? dir) (not (fs/absolute? dir)))))
      (conj (str "command " name ": :dir is a directory relative to the project"))

      (some? env) (into (map #(str "command " name ": " %) (env-problems env)))

      (some? limits) (into (map #(str "command " name ": " %) (limits-problems limits)))

      (and (some? platforms) (not (and (map? platforms) (every? platform/known (keys platforms))
                                       (every? entry-valid? (vals platforms)))))
      (conj (str "command " name ": :platforms maps " (str/join ", " (sort platform/known))
                 " to maps of :run, :env and :limits")))))
