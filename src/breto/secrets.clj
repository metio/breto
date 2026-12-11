;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.secrets
  "Variables whose value is a secret. In the :env of a project, group,
  profile option or command, a value is either a string or a secret spec
  naming where the secret lives:

    {:command [\"pasejo\" \"secret\" \"show\" \"x\"]}  the first line the program prints
    {:env \"NAME\"}                                 a variable of breto's environment
    {:file \"/run/secrets/x\"}                       the first line of a file
    {:credential \"NAME\"}                           the first line of a systemd credential

  Only breto run fetches a secret, through briko.secret, for the command it
  starts: a :command runs without a shell under a deadline, its stdout is
  read and never put in an error, and its stderr reaches the terminal. Each
  spec is fetched at most once per run, and not at all for a variable that
  breto run inherited with a non-empty value, which the command gets as it
  is. breto env and the shell hook leave
  such a variable unset, so no secret reaches the interactive shell, a file
  or a BRETO_* variable."
  (:require [clojure.string :as str]))

(def ^:private sources #{:command :env :file :credential})

(defn spec?
  "Whether the :env value `v` is a secret spec rather than a plain string:
  a map with exactly one key naming a source, as briko.secret/spec? decides.
  It is spelled out here because briko.secret loads briko.process, which
  breto env, started by the shell hook at every project, does not need."
  [v]
  (and (map? v) (= 1 (count v)) (contains? sources (key (first v)))))

(def ^:private spec-shapes
  "{:command [PROGRAM ARG...]}, {:env NAME}, {:file PATH} or {:credential NAME}")

(defn- non-blank? [s]
  (and (string? s) (not (str/blank? s))))

(defn value-problem
  "What is wrong with the :env value `v` of the variable `k`, or nil. The
  message never repeats the value, since a secret written in the wrong place
  would end up in an error. A :command is a vector, so it runs without a
  shell."
  [k v]
  (cond
    (string? v) nil
    (not (spec? v))
    (str ":env " k " is a string or a secret " spec-shapes)
    :else
    (let [[source x] (first v)]
      (case source
        :command (when-not (and (vector? x) (seq x) (every? string? x) (non-blank? (first x)))
                   (str ":env " k " :command is a vector of a program and its arguments, run without a shell"))
        :env (when-not (and (non-blank? x) (not (str/includes? x "=")))
               (str ":env " k " :env names a variable"))
        :file (when-not (non-blank? x)
                (str ":env " k " :file is a path"))
        :credential (when-not (and (non-blank? x) (not (re-find #"[/\\]|\.\." x)))
                      (str ":env " k " :credential is the bare name of a systemd credential"))))))

(defn map-strings
  "The spec `v` with `f` applied to each string it holds, so templates such
  as {project} render inside it as in a plain value."
  [f v]
  (update-vals v #(if (string? %) (f %) (mapv f %))))

(defn secret-names
  "The sorted names of the variables in `env` whose values are secret specs."
  [env]
  (sort (keep (fn [[k v]] (when (spec? v) k)) env)))

(defn without-secrets
  "`env` without the variables whose values are secret specs."
  [env]
  (into {} (remove (comp spec? val)) env))

(defn notice
  "The one line breto env prints when it leaves the variables `names` unset
  because they hold secrets."
  [names]
  (str "[INFO] " (str/join ", " names) (if (= 1 (count names)) " holds a secret" " hold secrets")
       ", which breto run supplies to the commands it starts; breto env leaves "
       (if (= 1 (count names)) "it" "them") " unset"))

(defn fetch
  "The value of the secret `spec` of the variable `k`, through briko.secret.
  A refusal becomes a :secret-unavailable problem naming the variable and why,
  which carries neither the value nor anything the source printed on stdout."
  [k spec]
  (try ((requiring-resolve 'briko.secret/resolve1) k spec)
       (catch clojure.lang.ExceptionInfo e
         (if ((requiring-resolve 'briko.secret/refusal?) e)
           (throw (ex-info (str "could not fetch the secret of " k ": " (ex-message e))
                           {:breto/problem :secret-unavailable :variable k
                            :reason (some-> (:type (ex-data e)) name)}))
           (throw e)))))

(defn resolver
  "A function of a variable and its secret spec returning the value. When
  `inherited`, a function of a variable name reading the environment breto
  run inherited, gives a non-empty value for the variable, that value wins
  and the spec is not fetched: the caller has supplied the secret already.
  Otherwise `fetch` is asked for each distinct spec at most once. The values
  stay in memory for the run only."
  [fetch inherited]
  (let [fetched (atom {})]
    (fn [k spec]
      (let [given (inherited k)]
        (if (seq given)
          given
          (if-let [[_ value] (find @fetched spec)]
            value
            (let [value (fetch k spec)]
              (swap! fetched assoc spec value)
              value)))))))

(defn resolve-env
  "`env` with each secret spec replaced by the value `resolve-secret`, a
  `resolver`, gives for it."
  [resolve-secret env]
  (into {} (map (fn [[k v]] [k (if (spec? v) (resolve-secret k v) v)])) env))
