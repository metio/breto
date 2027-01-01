;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.trust
  "Which projects breto env and the shell hook act on. A project file can
  run a command on entering its directory, put commands first on PATH and
  set variables, so a project takes effect only once the user has allowed
  its files with `breto allow`, as direnv asks with `direnv allow`. The
  decision covers the project's .breto.edn and .breto.local.edn, present
  or not, and the group files its packages come from in the registry
  directories the user configured, with their content: editing, adding or
  removing any of them asks again. Group files of an installed registry
  are left out: breto verified the release they belong to when it
  installed it, and each update moves them to the directory of a new
  release, so covering them would revoke every allowance on every
  registry update. Decisions live under
  the XDG state directory, in breto/trust, through briko.trust."
  (:require [babashka.fs :as fs]
            [breto.groups :as groups]
            [breto.project :as project]
            [breto.report :as report]
            [briko.shell :as shell]
            [briko.text :as text]
            [briko.trust :as trust]))

(defn store-dir
  "The directory holding the decisions: trust/ in breto's state directory,
  where the shell hook looks for a change after a refusal."
  []
  (str (fs/path (report/state-dir) "trust")))

(defn store
  "The briko.trust Store of the decisions."
  []
  (trust/file-store (store-dir)))

(defn- group-files
  "The group files the project of `dir` draws its packages from, read
  without running anything, or none when its files do not parse; then the
  project files alone decide. An invalid group is an error, since a decision
  must not cover fewer files than the project uses once the group loads."
  [groups dir]
  (try
    (let [sealed (set (mapcat :sealed-files (vals groups)))]
      (remove sealed (drop (count (project/files dir))
                           (:files (project/load-project groups dir (constantly true))))))
    (catch Exception e
      (if (groups/group-problem? e) (throw e) []))))

(defn files
  "The files a decision about the project of `dir` covers: the project
  files that exist first, the first of them being the subject, then those
  that do not, then the group files it pulls in."
  [groups dir]
  (let [present (project/files dir)
        absent (remove (set present) (project/candidates dir))]
    (vec (distinct (concat present absent (group-files groups dir))))))

(defn status
  "What the user decided about the project of `dir`: :allowed, :denied,
  :changed or :unknown; see briko.trust/status."
  [store groups dir]
  (trust/status store (files groups dir)))

(defn allow!
  "Allows the project of `dir` as its files are now. Returns the files."
  [store groups dir]
  (let [covered (files groups dir)]
    (trust/allow! store covered)
    covered))

(defn deny!
  "Denies the project of `dir` as its files are now, so the hook keeps
  quiet about it until they change. Returns the files."
  [store groups dir]
  (let [covered (files groups dir)]
    (trust/deny! store covered)
    covered))

(defn refusal
  "The one line breto env prints for a project it does not act on, or nil
  for one the user denied."
  [dir verdict]
  (let [shown (text/printable dir)
        command (str "breto allow --dir " (shell/quote-sh (str shown)))]
    (case verdict
      :unknown (str "[breto] " shown " is not allowed; review its .breto.edn, then run: " command)
      :changed (str "[breto] " shown " changed since you last allowed or denied it; review it, then run: " command)
      nil)))
