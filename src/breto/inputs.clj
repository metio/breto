;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.inputs
  "The files that decide which versions a project links: both project files,
  .breto.edn and .breto.local.edn, whether they exist or not, and the group
  files they draw on. The stamp beside the project's links holds a digest of
  them. A linked tool compares modification times against the stamp in plain
  sh, so running it starts no breto until one of the files changes; breto then
  compares the digest to tell a real change from a file merely rewritten."
  (:require [babashka.fs :as fs]
            [breto.env :as env]
            [breto.project :as project]
            [briko.shell :as shell]
            [briko.digest :as bdigest]
            [briko.fs :as bfs]
            [clojure.string :as str]))

(defn of-project
  "{:present :absent} of `proj`: the files that exist, and the project files
  that do not, whose appearing changes the project just the same."
  [{:keys [dir files]}]
  (let [candidates (project/candidates dir)]
    {:present (vec (distinct (concat (filter fs/regular-file? candidates) files)))
     :absent (vec (remove fs/regular-file? candidates))}))

(defn- part
  "The framed parts that stand for `path`: a tag, the path and, for a file
  that exists, its contents streamed from disk. Every part carries its length,
  so no path or contents can pass for another split of the same bytes."
  [path]
  (let [p (str path)]
    (if (fs/regular-file? p)
      ["present" p {:file p}]
      ["absent" p])))

(defn digest
  "A hash of the paths of `inputs` and the contents of those present, or nil
  when a file changed under the hash: it went missing, could not be read or
  changed its size between the check and the read. A present file that went
  missing before the check counts as absent, so the digest then differs. A
  nil digest matches no stamp, so the project reads as stale and links again."
  [{:keys [present absent]}]
  (try
    (bdigest/sha256-hex-framed (into [] (mapcat part) (concat present absent)))
    (catch clojure.lang.ExceptionInfo e
      (if (contains? #{::bdigest/not-a-file ::bdigest/unreadable} (:type (ex-data e)))
        nil
        (throw e)))))

(defn stamp-path
  "The stamp of the project at `dir`."
  [config dir]
  (fs/path (env/env-dir config dir) "stamp"))

(defn loaded
  "`inputs` with the :digest they have now, taken as the project is loaded so
  the stamp can record what the links are made from."
  [inputs]
  (assoc inputs :digest (digest inputs)))

(defn- marker
  "The file beside `stamp` that carries the modification time `path` had when
  the stamp was made."
  [stamp path]
  (fs/path (str stamp ".d") (subs (bdigest/sha256-hex (str path)) 0 16)))

(defn mtimes
  "The modification time of each present file of `inputs`, by path, or nil when
  one of them cannot be read. Taken before the digest that decides whether a
  stamp describes the files, so an edit after that digest leaves its file with
  another time than the one taken here."
  [{:keys [present]}]
  (try
    (into {} (map (juxt identity fs/last-modified-time)) present)
    (catch java.io.IOException _ nil)))

(defn- existing-mtimes
  "The modification times of those present files of `inputs` that exist."
  [{:keys [present]}]
  (into {} (map (juxt identity fs/last-modified-time)) (filter fs/regular-file? present)))

(defn mark!
  "Gives each present file of `inputs` a marker beside `stamp` with the time
  `times` holds for it, as `mtimes` took them, so the shell test sees any
  other time, older ones included. A file without a time there gets no marker.
  Without `times`, the markers carry the times the files have now."
  ([stamp inputs] (mark! stamp inputs (existing-mtimes inputs)))
  ([stamp {:keys [present]} times]
   (let [dir (fs/path (str stamp ".d"))]
     (fs/delete-tree dir)
     (fs/create-dirs dir)
     (doseq [path present
             :let [time (get times path)]
             :when time
             :let [m (marker stamp path)]]
       (spit (str m) "")
       (fs/set-last-modified-time m time)))))

(defn stamp!
  "Records `inputs`, taken with `loaded` when the project was read, as what
  the links of the project at `dir` were made from. The stamp replaces the
  old one atomically, so a tool running meanwhile reads one or the other. It
  is written last, once the links are in place, and the markers after it, with
  the times the files had before their digest was compared: an edit from then
  on differs from its marker. When the files changed since they were read, as an
  edit during a long install does, no stamp is written and the old one is
  removed, since it described links this run has just replaced: the next run
  links again. A file that is missing or could not be hashed or read leaves
  the project without a stamp the same way. The caller holds the lock of the
  environment, so the links and the stamp come from the same run. Returns the
  stamp's path, or nil when there is none."
  [config dir inputs]
  (let [times (mtimes inputs)
        stamp (stamp-path config dir)
        recorded (if (contains? inputs :digest) (:digest inputs) (digest inputs))]
    (if (and times recorded (= recorded (digest inputs)))
      (do
        (fs/create-dirs (fs/parent stamp))
        ;; A stamp lost in a crash only makes the next run link again.
        (bfs/atomic-write! (fs/absolutize stamp) recorded {:fsync? false})
        (mark! stamp inputs times)
        (str stamp))
      (do (fs/delete-if-exists stamp) nil))))

(defn fresh?
  "Whether the links of the project at `dir` were made from exactly `inputs`."
  [config dir inputs]
  (let [stamp (stamp-path config dir)
        now (digest inputs)]
    (and (some? now)
         (fs/regular-file? stamp)
         (= (str/trim (slurp (str stamp))) now))))

(defn touch!
  "Marks the stamp of the project at `dir` as current for `inputs`, files
  rewritten with the content they had. `times` are their `mtimes`, taken before
  the fresh? that found the content unchanged. The caller holds the lock of
  the environment, as for stamp!."
  [config dir inputs times]
  (let [stamp (stamp-path config dir)]
    (fs/set-last-modified-time stamp (java.nio.file.attribute.FileTime/from (java.time.Instant/now)))
    (mark! stamp inputs times)))

(defn stale-test
  "The sh condition true when the files of `inputs` may no longer match the
  stamp at `stamp`: the stamp is missing, a present file is gone or has
  another modification time than its marker, newer or older, or an absent
  project file appeared. A file replaced by an older one, as mv, cp -p or
  rsync -a leave it, therefore counts too. It uses shell builtins alone, where
  neither -nt nor -ot holding means the same time. It can be true without a
  real change, never the reverse."
  [{:keys [present absent]} stamp]
  (let [s (shell/quote-sh (str stamp))]
    (str/join " || "
              (concat [(str "[ ! -f " s " ]")]
                      (mapcat (fn [path]
                                (let [f (shell/quote-sh (str path))
                                      m (shell/quote-sh (str (marker stamp path)))]
                                  [(str "[ ! -f " f " ]") (str "[ " f " -nt " m " ]") (str "[ " f " -ot " m " ]")]))
                              present)
                      (map #(str "[ -e " (shell/quote-sh (str %)) " ]") absent)))))
