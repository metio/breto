;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.catalog
  "The files of the registries: those built into a breto binary, then the
  .edn files of the :registries directories, as text. Definitions and groups
  both come from here; reading a group needs nothing of the definitions."
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.java.io :as io]))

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
  "[label file-name text] of every .edn file whose name `keep?` accepts:
  those of `builtin` first, then those of `dirs` in order. Only the files
  `keep?` accepts are read."
  [builtin dirs keep?]
  (concat (for [[file text] builtin :when (keep? file)]
            [(str "breto:" file) file text])
          (for [dir (filter fs/directory? dirs)
                file (sort (fs/glob dir "*.edn"))
                :let [file-name (str (fs/file-name file))]
                :when (keep? file-name)]
            [(str file) file-name (slurp (str file))])))
