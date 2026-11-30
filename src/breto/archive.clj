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
            [clojure.string :as str]))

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
  No ratio is set, so briko.zip and briko.compress keep theirs: an entry
  or file above 1 MiB may decode to at most 100 times its compressed
  size, where binaries and text stay below 10."
  {:max-entries 200000
   :max-bytes (* 16 1024 1024 1024)
   :max-entry-bytes (* 4 1024 1024 1024)})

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

(defn- unpack-tar!
  "Unpacks the tar archive `file` into the directory `dest`, dropping
  `strip` leading components of every entry. briko.tar reads plain and
  gzip archives within `tar-limits`; other compressions (xz, bzip2, zstd)
  go to the tar program, which needs their compressor installed."
  [file dest strip]
  (if (btar/readable? file)
    (try
      (btar/unpack! file dest (assoc tar-limits :strip strip))
      (catch clojure.lang.ExceptionInfo e
        (throw (if (or (btar/refusal? e) (contains? bfs/refusal-types (:type (ex-data e))))
                 (unpack-problem file e)
                 e))))
    (let [{:keys [exit err]} (proc/run-command ["tar" "--extract" "--file" (str file)
                                                "--directory" (str dest)
                                                (str "--strip-components=" strip)])]
      (when-not (zero? exit)
        (throw (ex-info (str "tar could not unpack " (fs/file-name file) ": " (str/trim err))
                        {:breto/problem :unpack-failed :file (str (fs/file-name file)) :stderr err}))))))

(defn- unpack-zip!
  "Unpacks the zip archive `file` into the directory `dest`, dropping
  `strip` leading components of every entry, through briko.zip within
  `tar-limits`. macOS resource forks under __MACOSX/ are left out."
  [file dest strip]
  (try
    (bzip/unpack! file dest (assoc tar-limits :strip strip :skip-prefixes ["__MACOSX/"]))
    (catch clojure.lang.ExceptionInfo e
      (throw (if (or (bzip/refusal? e) (bfs/refusal? e))
               (unpack-problem file e)
               e)))))

(defn unpack!
  "Unpacks `file` into the empty directory `dest`. A raw download is copied in
  under `file-name`, a single compressed file is decompressed under its name
  without the compression suffix. The scratch space sits next to `dest` so that
  moving out of it never crosses a filesystem."
  [file archive-type file-name dest strip]
  (fs/create-dirs dest)
  (case archive-type
    :raw (fs/copy file (fs/path dest file-name))
    (:gz :bz2 :zst) (decompress! file archive-type (fs/path dest (package/unpacked-name file-name)))
    (let [scratch (fs/create-temp-dir {:dir (fs/parent dest) :prefix ".unpack-"})]
      (try
        (case archive-type
          :tar (do (unpack-tar! file scratch strip)
                   (move-into! scratch dest))
          :zip (do (unpack-zip! file scratch strip)
                   (move-into! scratch dest)))
        (finally
          (fs/delete-tree scratch))))))
