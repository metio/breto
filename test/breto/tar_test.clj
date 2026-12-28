;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.tar-test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [breto.archive :as archive]
            [breto.checksum :as checksum]
            [breto.support :as s :refer [path]]
            [briko.tar :as btar]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(def ^:private long-name
  (str "release/" (str/join "/" (repeat 12 "a-rather-long-directory")) "/file.txt"))

(defn- tree!
  "A directory with an executable, a plain file, a symlink, a hard link, an
  empty directory and a path longer than the 100 bytes of a ustar name."
  []
  (let [src (path "src")]
    (fs/create-dirs (fs/path src "release" "bin"))
    (fs/create-dirs (fs/path src "release" "empty"))
    (fs/create-dirs (fs/parent (fs/path src long-name)))
    (spit (str (fs/path src "release" "bin" "tool")) "#!/bin/sh\necho tool\n")
    (fs/set-posix-file-permissions (fs/path src "release" "bin" "tool") "rwxr-xr-x")
    (spit (str (fs/path src "release" "README")) "read me\n")
    (spit (str (fs/path src long-name)) "deep\n")
    (fs/create-sym-link (fs/path src "release" "tool") "bin/tool")
    (fs/create-link (fs/path src "release" "README.hard") (fs/path src "release" "README"))
    src))

(defn- gnu-tar!
  "Creates the archive `out` with GNU tar and `args`."
  [out & args]
  (apply process/shell {:out :string :err :string} "tar" "--create" "--file" (str out) args)
  out)

(defn- snapshot
  "Every entry under `dir` as relative path -> [kind detail], where detail is
  the content hash, the link target or the executable bit."
  [dir]
  (into (sorted-map)
        (for [f (fs/glob dir "**" {:hidden true})
              :let [rel (str (fs/relativize dir f))]]
          [rel (cond
                 (fs/sym-link? f) [:link (str (fs/read-link f))]
                 (fs/directory? f) [:dir]
                 :else [:file (checksum/digest "SHA-256" f) (fs/executable? f)])])))

(defn- gnu-unpack
  "The directory GNU tar unpacked `file` into with `strip`."
  [file strip]
  (let [out (path (str "gnu-" (fs/file-name file) "-" strip))]
    (fs/create-dirs out)
    (process/shell {:out :string :err :string} "tar" "--extract" "--file" (str file)
                   "--directory" (str out) (str "--strip-components=" strip))
    out))

(defn- unpack!
  "Unpacks the tar archive `file` into `out` as breto unpacks a package."
  [file out strip]
  (archive/unpack! file :tar (str (fs/file-name file)) out strip))

(defn- ours
  "The directory breto unpacked `file` into with `strip`."
  [file strip]
  (let [out (path (str "ours-" (fs/file-name file) "-" strip))]
    (unpack! file out strip)
    out))

(deftest unpacks-like-gnu-tar
  (let [src (tree!)
        archives {"gnu.tar.gz" ["--gzip" "--format=gnu"]
                  "pax.tar.gz" ["--gzip" "--format=pax"]
                  "dot.tar.gz" ["--gzip"]}]
    (doseq [[name flags] archives
            :let [members (if (= "dot.tar.gz" name) ["./release"] ["release"])
                  file (apply gnu-tar! (path name) (concat flags ["--directory" (str src)] members))]
            strip [0 1 2]]
      (testing (str name " with strip " strip)
        (is (btar/readable? file))
        (is (= (snapshot (gnu-unpack file strip)) (snapshot (ours file strip))))))
    (testing "ustar, whose names are limited to 255 bytes"
      (fs/delete-tree (fs/path src "release" "a-rather-long-directory"))
      (let [file (gnu-tar! (path "short.tar") "--format=ustar" "--directory" (str src) "release")]
        (doseq [strip [0 1]]
          (is (= (snapshot (gnu-unpack file strip)) (snapshot (ours file strip)))))))))

(deftest unpacks-gnu-sparse-files-like-gnu-tar
  (let [src (path "sparse-src")
        sparse (fs/path src "release" "holes")]
    (fs/create-dirs (fs/parent sparse))
    (with-open [out (java.io.RandomAccessFile. (str sparse) "rw")]
      (doseq [at (range 0 (* 12 65536) 65536)]
        (.seek out (long at))
        (.write out (.getBytes (str "chunk at " at))))
      (.setLength out (* 13 65536)))
    (let [file (gnu-tar! (path "sparse.tar.gz") "--gzip" "--format=gnu" "--sparse" "--directory" (str src) "release/holes")]
      (is (= "S" (str (char (aget ^bytes (with-open [in (java.util.zip.GZIPInputStream. (java.io.FileInputStream. (str file)))]
                                            (.readNBytes in 512))
                                          156)))))
      (doseq [strip [0 1]]
        (is (= (snapshot (gnu-unpack file strip)) (snapshot (ours file strip))))))))

(deftest keeps-executables-executable
  (let [src (tree!)
        file (gnu-tar! (path "t.tar.gz") "--gzip" "--directory" (str src) "release")
        out (ours file 1)]
    (is (fs/executable? (fs/path out "bin" "tool")))
    (is (not (fs/executable? (fs/path out "README"))))
    (is (= "#!/bin/sh\necho tool\n" (slurp (str (fs/path out "tool")))))))

(defn- thrown
  "The ex-info `f` throws, or nil when it throws none."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e e)))

(defn- problem
  "The data of the problem `f` throws, or nil when it throws none."
  [f]
  (ex-data (thrown f)))

(deftest refuses-entries-outside-of-the-target
  (spit (str (path "evil")) "evil\n")
  (let [file (gnu-tar! (path "escape.tar.gz") "--gzip" "--directory" (str (path)) "--transform=s,^,../,"
                       "evil")
        data (problem #(unpack! file (path "deep" "out") 0))]
    (is (= :unpack-failed (:breto/problem data)))
    (is (= ["../evil"] (:escaping data)))
    (is (not (fs/exists? (path "deep" "evil"))))))

(deftest refuses-to-write-through-a-symlink
  (testing "a link the archive points outside, then a member below it"
    (let [outside (path "outside")
          a (path "a")
          b (path "b")
          file (path "through.tar")]
      (fs/create-dirs outside)
      (fs/create-dirs a)
      (fs/create-sym-link (fs/path a "link") (str outside))
      (gnu-tar! file "--directory" (str a) "link")
      (fs/create-dirs (fs/path b "link"))
      (spit (str (fs/path b "link" "planted")) "x\n")
      (process/shell {:out :string :err :string} "tar" "--append" "--file" (str file) "--directory" (str b) "link/planted")
      (let [data (problem #(unpack! file (path "out") 0))]
        (is (= :unpack-failed (:breto/problem data)))
        (is (= ["link"] (:escaping data))))
      (is (empty? (fs/list-dir outside)))))
  (testing "a link inside the tree, then a member below it"
    (let [a (path "c")
          b (path "d")
          file (path "inside.tar")]
      (fs/create-dirs (fs/path a "real"))
      (fs/create-sym-link (fs/path a "link") "real")
      (gnu-tar! file "--directory" (str a) "real" "link")
      (fs/create-dirs (fs/path b "link"))
      (spit (str (fs/path b "link" "planted")) "x\n")
      (process/shell {:out :string :err :string} "tar" "--append" "--file" (str file) "--directory" (str b) "link/planted")
      (let [data (problem #(unpack! file (path "out-inside") 0))]
        (is (= :unpack-failed (:breto/problem data)))
        (is (= ["link/planted"] (:escaping data)))
        (is (str/includes? (:stderr data) "passes through the symbolic link"))))))

(deftest damaged-and-truncated-archives-are-reported
  (let [src (tree!)
        file (gnu-tar! (path "t.tar") "--directory" (str src) "release")
        bytes (fs/read-all-bytes file)]
    (testing "a damaged header"
      (let [damaged (path "damaged.tar")]
        (aset-byte bytes 10 (byte 65))
        (fs/write-bytes damaged bytes)
        (is (not (btar/readable? damaged)))
        (is (= :unpack-failed (:breto/problem (problem #(unpack! damaged (path "d") 0)))))))
    (testing "a cut-off archive"
      (let [cut (path "cut.tar")]
        (fs/write-bytes cut (java.util.Arrays/copyOf (fs/read-all-bytes file) 700))
        (is (str/includes? (:stderr (problem #(unpack! cut (path "c") 0))) "ends"))))))

(deftest other-formats-go-to-the-tar-program
  (let [src (tree!)]
    (is (not (btar/readable? (s/file! "random.tar.gz" "not an archive at all"))))
    (when (fs/which "xz")
      (let [file (gnu-tar! (path "t.tar.xz") "--xz" "--directory" (str src) "release")]
        (is (not (btar/readable? file)))
        (unpack! file (path "xz-out") 1)
        (is (fs/executable? (fs/path (path "xz-out") "bin" "tool")))))))

(deftest refuses-hard-links-that-read-through-a-symlink
  (let [outside (path "outside")
        a (path "a")
        b (path "b")
        file (path "leak.tar")]
    (fs/create-dirs outside)
    (spit (str (fs/path outside "secret")) "key\n")
    (fs/create-dirs a)
    (fs/create-sym-link (fs/path a "d") (str outside))
    (gnu-tar! file "--directory" (str a) "d")
    (fs/create-dirs b)
    (spit (str (fs/path b "x")) "x\n")
    (fs/create-link (fs/path b "leak") (fs/path b "x"))
    (process/shell {:out :string :err :string} "tar" "--append" "--file" (str file) "--directory" (str b)
                   "--transform=s,^x$,d/secret,R" "x" "leak")
    (let [data (problem #(unpack! file (path "out") 0))]
      (is (= :unpack-failed (:breto/problem data)))
      (is (not (fs/exists? (path "out" "leak")))))))

(deftest long-non-ascii-pax-paths-unpack-where-they-belong
  (let [name (str "release/" (str/join "/" (repeat 8 "übersicht-über-alles")) "/datei.txt")]
    (fs/create-dirs (fs/parent (path "src" name)))
    (spit (path "src" name) "inhalt\n")
    (unpack! (gnu-tar! (path "pax.tar") "--format=pax" "--directory" (path "src") "release") (path "out") 0)
    (is (= "inhalt\n" (slurp (path "out" name))))))

(defn- header
  "A ustar header block for a member `name` of `type` declaring `size`
  bytes, with its checksum."
  ^bytes [name type size]
  (let [buf (byte-array 512)
        put! (fn [at ^String text] (let [b (.getBytes text "US-ASCII")] (System/arraycopy b 0 buf at (alength b))))]
    (put! 0 name)
    (put! 100 "0000644")
    (put! 124 (format "%011o" size))
    (put! 136 "00000000000")
    (put! 156 (str type))
    (put! 257 "ustar")
    (put! 263 "00")
    (java.util.Arrays/fill buf 148 156 (byte 32))
    (put! 148 (format "%06o\u0000" (reduce + (map #(bit-and % 0xff) buf))))
    buf))

(defn- raw-tar!
  "The plain tar archive `name` holding `blocks` and the end marker."
  [name & blocks]
  (let [file (path name)]
    (fs/write-bytes file (byte-array (concat (mapcat seq blocks) (repeat 1024 0))))
    file))

(deftest members-larger-than-briko-defaults-unpack
  (let [src (path "big-src")
        big (fs/path src "release" "big")]
    (fs/create-dirs (fs/parent big))
    (fs/write-bytes big (byte-array (* 20 1024 1024)))
    (let [out (ours (gnu-tar! (path "big.tar.gz") "--gzip" "--directory" (str src) "release") 1)]
      (is (= (* 20 1024 1024) (fs/size (fs/path out "big")))))))

(deftest a-member-declaring-more-than-the-caps-is-refused-before-it-is-read
  (let [file (raw-tar! "huge.tar" (header "huge" \0 (inc (:max-entry-bytes archive/tar-limits))))
        e (thrown #(unpack! file (path "out") 0))]
    (is (= :unpack-failed (:breto/problem (ex-data e))))
    (is (= {:type ::btar/too-large :limit :max-entry-bytes} (select-keys (ex-data (ex-cause e)) [:type :limit])))
    (is (not (fs/exists? (path "out" "huge"))))))

(deftest unknown-member-types-are-refused
  (let [file (raw-tar! "volume.tar" (header "label" \V 0))
        data (problem #(unpack! file (path "out") 0))]
    (is (= :unpack-failed (:breto/problem data)))
    (is (nil? (:escaping data)))))

(deftest symbolic-links-may-not-point-outside-the-unpacked-tree
  (let [src (path "links-src")]
    (fs/create-dirs (fs/path src "release" "bin"))
    (spit (str (fs/path src "release" "README")) "read me\n")
    (fs/create-sym-link (fs/path src "release" "bin" "up") "../README")
    (let [file (gnu-tar! (path "up.tar.gz") "--gzip" "--directory" (str src) "release")]
      (testing "inside the stripped root"
        (is (= "read me\n" (slurp (str (fs/path (ours file 1) "bin" "up"))))))
      (testing "above the stripped root"
        (let [data (problem #(unpack! file (path "strip-2") 2))]
          (is (= ["release/bin/up"] (:escaping data)))
          (is (not (fs/exists? (path "strip-2" "up") {:nofollow-links true})))))))
  (testing "an absolute target"
    (let [src (path "abs-src")]
      (fs/create-dirs src)
      (fs/create-sym-link (fs/path src "passwd") "/etc/passwd")
      (let [data (problem #(unpack! (gnu-tar! (path "abs.tar") "--directory" (str src) "passwd") (path "abs-out") 0))]
        (is (= :unpack-failed (:breto/problem data)))
        (is (seq (:escaping data)))
        (is (not (fs/exists? (path "abs-out" "passwd") {:nofollow-links true})))))))

(def ^:private tar-program-formats
  "Suffix -> tar flag of the compressions the tar program unpacks and this
  machine can create. bsdtar compresses xz and bzip2 itself and needs zstd
  for the third."
  (cond-> {"tar.xz" "--xz" "tar.bz2" "--bzip2"}
    (fs/which "zstd") (assoc "tar.zst" "--zstd")))

(deftest the-tar-program-output-refuses-links-out-of-the-tree
  (let [outside (path "outside")]
    (fs/create-dirs outside)
    (spit (str (fs/path outside "kept")) "kept\n")
    (doseq [[case-name link target] [["absolute" ".breto" (str outside)]
                                     ["climbing" "share/up" "../../outside"]]
            :let [src (path (str case-name "-src"))
                  release (fs/path src "release")]]
      (fs/create-dirs (fs/path release "bin"))
      (fs/create-dirs (fs/path release "share"))
      (spit (str (fs/path release "bin" "tool")) "tool\n")
      (fs/create-sym-link (fs/path release link) target)
      (doseq [[suffix flag] tar-program-formats]
        (testing (str case-name " target in " suffix)
          (let [file (gnu-tar! (path (str case-name "." suffix)) flag "--directory" (str src) "release")
                out (path (str case-name "-" suffix "-out"))
                data (problem #(unpack! file out 1))]
            (is (= :unpack-failed (:breto/problem data)))
            (is (= [link] (:escaping data)))
            (is (str/includes? (str (:stderr data)) (str "the symbolic link \"" link "\" points outside the root")))
            (is (empty? (fs/list-dir out)))
            (is (= {"kept" "kept\n"}
                   (into {} (map (juxt #(str (fs/file-name %)) #(slurp (str %)))) (fs/list-dir outside))))))))))

(deftest the-tar-program-output-keeps-links-inside-the-tree
  (let [src (tree!)]
    (fs/create-sym-link (fs/path src "release" "bin" "up") "../README")
    (let [out (ours (gnu-tar! (path "inside.tar.xz") "--xz" "--directory" (str src) "release") 1)]
      (is (= "bin/tool" (str (fs/read-link (fs/path out "tool")))))
      (is (= "../README" (str (fs/read-link (fs/path out "bin" "up")))))
      (is (= "read me\n" (slurp (str (fs/path out "bin" "up"))))))))

(deftest a-tree-the-link-check-cannot-read-is-refused-and-removed
  ;; the header's mode 644 leaves the directory without its search permission
  (let [file (raw-tar! "closed.tar" (header "release/closed/" \5 0) (header "release/closed/file" \0 0))
        parent (path "parent")
        out (path "parent" "out")]
    (process/shell "bzip2" (str file))
    (try
      (let [data (problem #(unpack! (path "closed.tar.bz2") out 1))]
        (is (= :unpack-failed (:breto/problem data)))
        (is (str/includes? (str (:stderr data)) "closed")))
      (is (= ["out"] (map #(str (fs/file-name %)) (fs/list-dir parent))) "the scratch directory is gone")
      (is (empty? (fs/list-dir out)))
      (finally (process/shell "chmod" "-R" "u+rwX" (str parent))))))

(deftest a-refused-link-is-reported-when-the-archive-holds-a-read-only-directory
  (let [src (path "ro-src")
        read-only (fs/path src "release" "ro")
        outside (path "outside")
        parent (path "parent")
        out (path "parent" "out")
        mode #(fs/posix->str (fs/posix-file-permissions %))]
    (fs/create-dirs read-only)
    (spit (str (fs/path read-only "file")) "x\n")
    (fs/create-dirs outside)
    (fs/create-sym-link (fs/path src "release" ".breto") (str outside))
    (doseq [dir [read-only outside]] (fs/set-posix-file-permissions dir "r-xr-xr-x"))
    (try
      (let [file (gnu-tar! (path "ro.tar.xz") "--xz" "--directory" (str src) "release")
            data (problem #(unpack! file out 1))]
        (is (= :unpack-failed (:breto/problem data)))
        (is (= [".breto"] (:escaping data)))
        (is (not-any? #(str/starts-with? (str (fs/file-name %)) ".unpack-") (fs/list-dir parent)))
        (is (= "r-xr-xr-x" (mode outside))))
      (finally
        (process/shell {:continue true} "chmod" "-R" "u+rwX" (str src) (str parent))
        (fs/set-posix-file-permissions outside "rwxr-xr-x")))))
