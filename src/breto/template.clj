;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.template
  "Fills the `{key}` placeholders of a definition or a hook, and finds the
  version in an asset name. A placeholder breto refuses when it names no
  value is a lowercase key such as `{version}`; any other text between
  braces, such as the `${HOME}` of a shell hook, stays as written."
  (:require [briko.template :as template]
            [clojure.string :as str])
  (:import (java.util.regex Pattern)))

(def ^:private breto-key
  "A key breto treats as a placeholder it must fill."
  #"[a-z-]+")

(def ^:private placeholder
  "A `{key}` placeholder; group 1 is the key."
  #"\{([a-z-]+)\}")

(defn- unknown!
  "Throws the refusal of the placeholder `k` of the template `s`."
  [s k]
  (throw (ex-info (str "unknown placeholder {" k "} in " s)
                  {:template s :placeholder k})))

(defn render
  "`s` with every `{key}` replaced by the value of `:key` in `vars`, in one
  pass (briko.template/render), so a value holding `{version}` arrives as
  written. Refuses a lowercase placeholder `vars` holds no value for, and
  keeps text between braces that is no lowercase key."
  [s vars]
  (let [known (into {} (remove (comp nil? val)) vars)]
    (when-let [k (->> (template/placeholders s)
                      (map name)
                      (filter #(re-matches breto-key %))
                      (remove #(contains? known (keyword %)))
                      sort
                      first)]
      (unknown! s k))
    (template/render s known {:unknown :keep})))

(defn- value
  "The text the placeholder `k` of the template `s` renders as from `vars`."
  [s vars k]
  (let [v (get vars (keyword k))]
    (when (nil? v) (unknown! s k))
    (str v)))

(defn matcher
  "A regex matching what `s` renders to for any version, capturing the version
  as group `version`. The other placeholders render from `vars`."
  [s vars]
  (let [literal #(Pattern/quote %)
        parts (str/split s placeholder -1)
        keys (map second (re-seq placeholder s))]
    (re-pattern
     (str (literal (first parts))
          (str/join (map (fn [k part]
                           (str (if (= "version" k) "(?<version>.+?)" (literal (value s vars k)))
                                (literal part)))
                         keys (rest parts)))))))
