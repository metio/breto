;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.archive
  (:require [babashka.fs :as fs]
            [breto.package :as package]
            [breto.proc :as proc]
            [briko.compress :as bcompress]
            [briko.fs :as bfs]
            [briko.process :as bprocess]
            [briko.tar :as btar]
            [briko.zip :as bzip]
            [clojure.string :as str])
  (:import [java.nio.file Files FileVisitOption]))

(defn listing
  "Relative paths of the regular files under `dir`, at most `limit` of them."
  [dir limit]
  (->> (fs/glob dir "**" {:hidden true})
       (filter fs/regular-file?)
       (map #(str (fs/relativize dir %)))
       sort
       (take limit)
       vec))

(defn- move-into!
  "Moves the entries of `from` into `to`."
  [from to]
  (fs/create-dirs to)
  (doseq [entry (fs/list-dir from)]
    (fs/move entry (fs/path to (fs/file-name entry)) {:replace-existing true})))

(def tar-limits
  "The caps a package's archive unpacks within, tar and zip alike, and,
  :max-entry-bytes, a single gzip-compressed file. They stop an archive
  that declares more than any toolchain needs, a decompression bomb
  among them, before it fills the disk; integrity is the checksum's job.
  The largest tree breto installed on the dev host on 2026-11-28 was
  JetBrains IDEA 2026.3 (a tar.gz): 5360 members, 4867760283 bytes, the
  largest member 260979784 bytes. Go 1.27.4 had the most members, 17374.
  Each limit leaves a wide margin above those: headers count pax and long
  name records too, so a Go archive can take twice its member count.
  No ratio is set, so briko.tar and briko.compress keep theirs: a single
  gzip-compressed file above 1 MiB may decode to at most 100 times its
  size, where binaries and text stay below 10. Zip archives take
  `zip-limits`. The caps bind briko.tar and briko.zip; the tar program
  applies none. Symbolic links unpack only when their target stays inside
  the tree: briko.tar and briko.zip refuse others while they read, and the
  tree the tar program unpacks is checked before it is used."
  {:max-entries 200000
   :max-bytes (* 16 1024 1024 1024)
   :max-entry-bytes (* 4 1024 1024 1024)})

(def zip-limits
  "The options a zip archive unpacks with: `tar-limits`, macOS resource
  forks under __MACOSX/ left out, and a ratio cap of 1000 in place of
  briko.zip's 100. Release zips hold text that compresses far better than
  binaries: the largest ratio among the zip assets of metio/packages on
  2026-11-30 was 768, a YAML file of scan4all, and rovr's shared library
  reached 231; 1000 leaves 30 percent above that. Deflate tops out near
  1032, reached by long runs of one byte, so the cap refuses little but
  such filler; the absolute caps of `tar-limits` are the real bound,
  checked from the central directory before any data is read, and
  briko.zip decodes no entry past the size it declares."
  (assoc tar-limits :max-ratio 1000 :skip-prefixes ["__MACOSX/"]))

(defn- decompress!
  "Decompresses the single compressed `file` to `target`: gzip in process
  through briko.compress, within :max-entry-bytes of `tar-limits` and its
  ratio cap, bzip2 and zstd with their commands."
  [file archive-type target]
  (let [problem (fn [message stderr]
                  (ex-info (str "could not decompress " (fs/file-name file) ": " message)
                           {:breto/problem :unpack-failed :file (str (fs/file-name file)) :stderr stderr}))]
    (case archive-type
      ;; written whole or not at all, with the mode any new file gets
      :gz (try (bcompress/decode-file! file target :gzip {:max-bytes (:max-entry-bytes tar-limits) :fsync? false})
               (catch clojure.lang.ExceptionInfo e
                 (throw (if (or (bcompress/refusal? e) (bfs/refusal? e))
                          (problem (ex-message e) (ex-message e))
                          e))))
      (:bz2 :zst)
      (let [tool ({:bz2 "bzip2" :zst "zstd"} archive-type)
            ;; briko.process creates a missing output file owner-only; created
            ;; here first, the file gets the mode of any other new file and
            ;; briko.process truncates it in place.
            _ (when-not (fs/exists? target {:nofollow-links true}) (fs/create-file target))
            {:keys [exit err launched? out-error]}
            (bprocess/run [tool "--decompress" "--stdout" (str file)]
                          {:timeout-ms :none :out {:file (str target)}})]
        (cond
          (not launched?) (throw (problem err (str tool ": Cannot exec: " err)))
          out-error (throw (problem out-error out-error))
          (not (zero? exit)) (throw (problem (str/trim err) err)))))))

(defn- unpack-problem
  "The breto problem for the refusal `e` of briko.tar, briko.zip or
  briko.fs while unpacking `file`. An entry that would leave the
  directory, by its name or through a symbolic link, is listed under
  :escaping."
  [file e]
  (let [{:keys [type entry name]} (ex-data e)
        message (ex-message e)]
    (ex-info (str (fs/file-name file) ": " message)
             (cond-> {:breto/problem :unpack-failed :file (str (fs/file-name file)) :stderr message}
               (#{::btar/escapes ::bzip/escapes ::bfs/through-symlink} type) (assoc :escaping [(or entry name)]))
             e)))

(defn- escaping-links
  "The sorted paths, relative to `root`, of the symbolic links in the tree at
  `root` that lead out of it. The walk follows no link, so the directories
  above each link it finds are real ones, which `bfs/link-within?` needs for
  its answer to hold."
  [root]
  (with-open [s (Files/walk (fs/path root) (into-array FileVisitOption []))]
    (->> (iterator-seq (.iterator s))
         (filter fs/sym-link?)
         (map (fn [link] [(str (fs/relativize root link)) (str (Files/readSymbolicLink link))]))
         (remove (fn [[link target]] (bfs/link-within? link target)))
         (map first)
         sort
         vec)))

(defn- open-tree!
  "Gives the owner access to everything in the scratch tree at `root`, so it
  can be deleted whatever modes the archive asked for. chmod -R changes no
  target of a link it meets. A failure is ignored, since the refusal about to
  be thrown matters more."
  [root]
  (try
    (proc/run-command ["chmod" "-R" "u+rwX" (str root)])
    (catch Exception _ nil)))

(defn- check-links!
  "Throws :unpack-failed when the tree at `root`, unpacked from `file` by the
  tar program, holds a symbolic link that leads out of it, or a directory
  that cannot be read to look for one. The tree is made deletable first."
  [file root]
  (let [file-name (str (fs/file-name file))
        problem (fn [message data cause]
                  (ex-info (str file-name ": " message)
                           (merge {:breto/problem :unpack-failed :file file-name :stderr message} data)
                           cause))
        links (try
                (escaping-links root)
                (catch Exception e
                  ;; the walk wraps an IOException in an UncheckedIOException,
                  ;; a class babashka cannot name
                  (if-let [io (some #(when (instance? java.io.IOException %) %) [e (ex-cause e)])]
                    (do
                      (open-tree! root)
                      (throw (problem (str "the unpacked tree cannot be checked for symbolic links: " io) nil io)))
                    (throw e))))]
    (when-let [link (first links)]
      (open-tree! root)
      (throw (problem (str "the symbolic link \"" link "\" points outside the root") {:escaping links} nil)))))

(defn- unpack-tar!
  "Unpacks the tar archive `file` into the directory `dest`, dropping
  `strip` leading components of every entry. briko.tar reads plain and
  gzip archives within `tar-limits`, telling `on-narrowed` of each member
  that kept the umask's narrower mode; other compressions (xz, bzip2,
  zstd) go to the tar program, which needs their compressor installed and
  applies the umask itself; the links it unpacked are checked afterwards."
  [file dest strip on-narrowed]
  (if (btar/readable? file)
    (try
      (btar/unpack! file dest (assoc tar-limits :strip strip :on-narrowed on-narrowed))
      (catch clojure.lang.ExceptionInfo e
        (throw (if (or (btar/refusal? e) (contains? bfs/refusal-types (:type (ex-data e))))
                 (unpack-problem file e)
                 e))))
    (let [{:keys [exit err]} (proc/run-command ["tar" "--extract" "--file" (str file)
                                                "--directory" (str dest)
                                                (str "--strip-components=" strip)])]
      (when-not (zero? exit)
        (throw (ex-info (str "tar could not unpack " (fs/file-name file) ": " (str/trim err))
                        {:breto/problem :unpack-failed :file (str (fs/file-name file)) :stderr err})))
      (check-links! file dest))))

(defn- unpack-zip!
  "Unpacks the zip archive `file` into the directory `dest`, dropping
  `strip` leading components of every entry, through briko.zip within
  `zip-limits`, telling `on-narrowed` of each entry that kept the umask's
  narrower mode."
  [file dest strip on-narrowed]
  (try
    (bzip/unpack! file dest (assoc zip-limits :strip strip :on-narrowed on-narrowed))
    (catch clojure.lang.ExceptionInfo e
      (throw (if (or (bzip/refusal? e) (bfs/refusal? e))
               (unpack-problem file e)
               e)))))

(defn unpack!
  "Unpacks `file` into the empty directory `dest`. A raw download is copied in
  under `file-name`, a single compressed file is decompressed under its name
  without the compression suffix. The scratch space sits next to `dest` so that
  moving out of it never crosses a filesystem.

  Archive members get the mode the archive asks for, whatever the umask.
  Returns those that kept a narrower one, as {:file :requested :granted}
  with :file relative to `dest`: where the umask removed permissions, the
  system has no /proc/self/fd to add them back through the open file
  (macOS), and every directory on the way is open to other users, a chmod
  by name could be redirected by a planted link, so none is made. Empty on
  Linux."
  [file archive-type file-name dest strip]
  (fs/create-dirs dest)
  (case archive-type
    :raw (do (fs/copy file (fs/path dest file-name)) [])
    (:gz :bz2 :zst) (do (decompress! file archive-type (fs/path dest (package/unpacked-name file-name))) [])
    (let [scratch (fs/create-temp-dir {:dir (fs/parent dest) :prefix ".unpack-"})
          narrowed (atom [])
          on-narrowed (fn [report]
                        (swap! narrowed conj (update report :file #(str (fs/relativize (fs/real-path scratch) %)))))]
      (try
        (case archive-type
          :tar (unpack-tar! file scratch strip on-narrowed)
          :zip (unpack-zip! file scratch strip on-narrowed))
        (move-into! scratch dest)
        @narrowed
        (finally
          (fs/delete-tree scratch))))))

(defn narrowed-warning
  "The one warning for the members of an archive that kept a narrower
  mode, as `unpack!` returns them, or nil when there are none."
  [narrowed]
  (when-let [[{:keys [file requested granted]}] (seq narrowed)]
    (str (count narrowed) (if (= 1 (count narrowed)) " file keeps" " files keep")
         " a narrower mode than the archive asks for (" file ": " requested " became " granted
         "): the umask removed permissions this system cannot add back safely, having no /proc/self/fd and no directory on the way that is closed to other users")))
