;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.takeover
  "Handing a run over to the breto it just installed. An update that replaced
  breto would otherwise check every later package with the rules of the old
  one. The old process writes the results so far to a handover file, starts
  the installed program with the same command line and passes its exit code
  on; the new process takes the file and finishes the run. The file makes a
  process a continuation, the environment variable only names it: a hook or a
  build the new process starts inherits the variable, and finds no file."
  (:require [babashka.fs :as fs]
            [breto.platform :as platform]
            [breto.report :as report]
            [breto.store :as store]
            [briko.fs :as bfs]
            [briko.process :as bprocess]
            [briko.version :as version]
            [clojure.edn :as edn]
            [clojure.string :as str]))

(def variable
  "The environment variable naming the handover file by its UUID."
  "BRETO_HANDOVER")

(defn executable
  "The real path of the program this process runs, or nil when the system does
  not tell. Call it before anything is installed: macOS reports the link the
  program was started through, which leads to the new version once `current`
  moved."
  []
  (try (some-> (.orElse (.command (.info (java.lang.ProcessHandle/current))) nil) fs/real-path str)
       (catch Exception _ nil)))

(defn running-version
  "The version of breto whose directory in the store holds `executable`, a
  real path, or nil: a checkout run through bb and a breto installed by other
  means belong to no version of the store."
  [config executable]
  (try
    (let [dir (fs/real-path (store/package-dir config "breto"))]
      (when (and executable (fs/starts-with? executable dir))
        (let [[version & inside] (map str (fs/components (fs/relativize dir executable)))]
          (when (seq inside) version))))
    (catch Exception _ nil)))

(defn due?
  "Whether the breto of `result` has to finish the run of the context: the run
  installed and activated it, it is newer than the running breto, which is
  itself a version of the store, and it runs on this machine. A continuation
  never hands over again, so a run changes hands at most once."
  [{:keys [config running continued?]} {:keys [status version]}]
  (boolean (and running
                (not continued?)
                (= :installed status)
                (= version (store/current-version config "breto"))
                (version/older? running version)
                (= (platform/current config) (platform/detect)))))

(defn- file [id]
  (fs/path (report/state-dir) (str "handover-" id ".edn")))

(defn take!
  "The content of the handover file `id` when it hands over a run of `command`,
  deleting the file, which tells the process that wrote it that the run was
  taken over. nil when `id` is no UUID or names no such file."
  [command id]
  (when (and id (re-matches #"[0-9a-f]{8}(-[0-9a-f]{4}){3}-[0-9a-f]{12}" id))
    (let [file (file id)]
      (when (fs/regular-file? file)
        (let [handed (edn/read-string (slurp (str file)))]
          (when (= command (:command handed))
            (fs/delete file)
            handed))))))

(defn prepare!
  "Writes the handover file for a run of `command` with the `results` so far.
  Returns {:id ID}, or {:error text} when it could not be written.

  The file is a format between two versions of breto, always read by the newer
  one: every later breto keeps reading :format 1 and ignores keys it does not
  know."
  [command results]
  (let [id (str (random-uuid))
        file (file id)]
    (try
      (fs/create-dirs (fs/parent file))
      (bfs/atomic-write! (fs/absolutize file) (pr-str {:format 1 :command command :results (vec results)}))
      {:id id}
      (catch Exception e {:error (str "the handover file " file " could not be written: " (ex-message e))}))))

(defn hand-over!
  "Starts `program` with `argv` and this process's streams to finish the run of
  the handover file `id`, and waits for it, with the store lock free. Returns
  {:taken? true :exit n}, {:exit n} when it ended before it took the run over
  and {:error text} when it could not be started, `program` nil included."
  [program argv id]
  (let [file (file id)]
    (try
      (flush)
      (let [{:keys [exit launched? err]} (if program
                                           (bprocess/run (into [(str program)] (map str) argv)
                                                         {:in :inherit :out :inherit :err :inherit :timeout-ms :none
                                                          :extra-env {variable id}})
                                           {:err "its program is missing from the store"})]
        (cond (not launched?) {:error (str/trim (str err))}
              (fs/exists? file) {:exit exit}
              :else {:taken? true :exit exit}))
      (finally (fs/delete-if-exists file)))))
