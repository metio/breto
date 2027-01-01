;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.catalog
  "The files of the registries: those built into a breto binary, then the
  .edn files of the :registries directories, as text. Definitions and groups
  both come from here; reading a group needs nothing of the definitions."
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(def ^:private builtin-dir "breto/registry/")

(defn builtin
  "The files built into a breto binary, file name -> text, or nil when breto
  runs from a checkout."
  []
  ;; The index is written by the build into breto's own jar, so it is read
  ;; as clojure.edn reads trusted text.
  (when-let [index (io/resource (str builtin-dir "index.edn"))]
    (into (sorted-map)
          (for [file (edn/read-string (slurp index))]
            [file (slurp (io/resource (str builtin-dir file)))]))))

(defn entries
  "[label file-name read] of every .edn file whose name `keep?` accepts:
  those of `builtin` first, then those of `dirs` in order. `read` returns
  the text when called, so a file that cannot be read, such as a dangling
  link, fails where the caller handles that one file."
  [builtin dirs keep?]
  (concat (for [[file text] builtin :when (keep? file)]
            [(str "breto:" file) file (constantly text)])
          (for [dir (filter fs/directory? dirs)
                file (sort (fs/glob dir "*.edn"))
                :let [file-name (str (fs/file-name file))]
                :when (keep? file-name)]
            [(str file) file-name #(slurp (str file))])))

(defn invalid
  "The error of the `what`, \"package\" or \"group\", called `name` and defined
  in `files` that failed to load with `e`. An `e` that names a problem of its
  own keeps its message and data and gets `files`."
  [what name files e]
  (if (:breto/problem (ex-data e))
    (ex-info (ex-message e) (assoc (ex-data e) :files files) e)
    (let [problem (str (str/join ", " files)
                       (if (instance? java.io.IOException e)
                         (str " cannot be read: " (ex-message e))
                         (str " cannot be checked: " (.getName (class e)) ": " (ex-message e))))]
      (ex-info (str "invalid " what " " (if (= "package" what) (pr-str name) name) ": " problem)
               {:breto/problem :invalid-package :package name :files files :problems [problem]}
               e))))
