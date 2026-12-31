;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.checksum
  (:require [babashka.fs :as fs]
            [breto.document :as document]
            [briko.digest :as bdigest]
            [clojure.string :as str]))

(def hash-kinds
  "The values of :hash-kind this breto can verify, beside a lock entry without
  one. Whoever changes how the hash of a download or build is made adds a kind
  here and

  - keeps the hash under :sha256, because a breto that finds none there skips
    the check,
  - keeps verifying entries without a kind the way they are verified today,
  - records the kind beside the hash in the store's metadata too, from which
    lock files are rewritten,
  - never gives the entries of breto, cosign and the published registries a
    kind: an old breto checks all three before a newer one takes the run over,
    so it could not update itself otherwise."
  #{})

(defn unknown-kind?
  "Whether `hashes`, of a lock entry or the store's metadata, were made in a
  way this breto does not know."
  [{:keys [hash-kind]}]
  (and (some? hash-kind) (not (contains? hash-kinds hash-kind))))

(defn known-kind!
  "Throws when `hashes`, the lock entry of `version` of the package `name`,
  are of a kind this breto cannot verify. Comparing them anyway would report a
  changed download where only breto is too old."
  [{:keys [hash-kind] :as hashes} name version context]
  (when (unknown-kind? hashes)
    (throw (ex-info (str "this breto cannot verify the lock entry of " name (when version (str " " version))
                         "; run breto update breto")
                    (assoc context :breto/problem :unknown-hash-kind :package name :version version
                           :stage :verify :kind hash-kind)))))

(def ^:private algorithm-by-hex-length
  {32 "MD5" 40 "SHA-1" 64 "SHA-256" 128 "SHA-512"})

(def ^:private algorithm-keys
  {"MD5" :md5 "SHA-1" :sha1 "SHA-256" :sha256 "SHA-512" :sha512})

(defn digest
  "Lowercase hex digest of `file` in `algorithm`, a java.security name: MD5,
  SHA-1, SHA-256 or SHA-512, the algorithms releases publish checksums in."
  [algorithm file]
  (bdigest/checksum-hex-file (or (algorithm-keys algorithm)
                                 (throw (ex-info (str "unknown checksum algorithm " algorithm)
                                                 {:algorithm algorithm})))
                             (str file)))

(defn- hex? [s]
  (and (contains? algorithm-by-hex-length (count s))
       (boolean (re-matches #"[0-9a-fA-F]+" s))))

(defn- listed-name [s]
  (-> s (str/replace #"^\*" "") fs/file-name str))

(defn expected
  "The hash for `asset` in a checksum file. Accepts `sha256sum`-style listings
  and single-entry files, whose one hash is taken whatever name it lists or
  whether it lists one at all, unless `named?`: the name a signed file lists
  is all that ties its signature to one release, so a signed file must list
  the asset itself. Entries for files of the same name in several directories
  are told apart by the end of the asset's `url`."
  ([text asset] (expected text asset nil))
  ([text asset url] (expected text asset url {}))
  ([text asset url {:keys [named?]}]
   (let [lines (->> (str/split-lines text)
                    (map str/trim)
                    (remove str/blank?)
                    (map #(str/split % #"\s+")))
         matches (for [[h & more] lines
                       :when (and (hex? h) (seq more) (= asset (listed-name (last more))))]
                   [(str/lower-case h) (str/replace (last more) #"^\*?(\./)?" "")])
         by-path (filter (fn [[_ path]] (and url (str/ends-with? url (str "/" path)))) matches)
         hashes #(distinct (map first %))]
     (cond
       (= 1 (count (hashes matches))) (ffirst matches)
       (= 1 (count (hashes by-path))) (ffirst by-path)
       (seq matches) (throw (ex-info (str "the checksum file lists " asset " more than once with different hashes")
                                     {:breto/problem :checksum-ambiguous :asset asset :url url
                                      :entries (mapv second matches)}))
       named? nil
       :else (when-let [[[h]] (seq lines)]
               (when (and (= 1 (count lines)) (hex? h))
                 (str/lower-case h)))))))

(defn listed-sha256
  "The SHA-256 the sha256sum listing `text` gives for `asset`, or nil. Only a
  line naming the asset itself or ./ and the asset counts, and only when every
  such line gives the same hash: neither a hash without a name nor one of
  another algorithm says anything about the asset."
  [text asset]
  (let [hashes (distinct (for [line (str/split-lines text)
                               :let [[_ h listed] (re-matches #"([0-9a-fA-F]{64}) [ *](?:\./)?(.+)" line)]
                               :when (= asset listed)]
                           (str/lower-case h)))]
    (when (= 1 (count hashes))
      (first hashes))))

(defn json-expected
  "The hash at `path` in the document `text`, fetched from `url`, or nil; see
  breto.document for how documents and paths are read."
  ([text path] (json-expected nil text path))
  ([url text path]
   (let [value (document/at (document/parse url text) path)]
     (when (and (string? value) (hex? value))
       (str/lower-case value)))))

(defn text-expected
  "The hash `pattern` matches in the document `text` for `asset`: its first
  group, or the whole match without one, or nil when nothing matches. A
  pattern that matches more than once is refused even where the matches
  agree, since it does not single out one entry, and so is a match that is
  no hex hash of a known length. `url`, where `text` came from, goes into
  the refusals."
  ([text pattern asset] (text-expected nil text pattern asset))
  ([url text pattern asset]
   (let [matches (re-seq (re-pattern pattern) text)
         value #(if (string? %) % (or (some identity (rest %)) (first %)))]
     (cond
       (empty? matches) nil
       (next matches) (throw (ex-info (str "the checksum pattern matches " (count matches) " times for " asset)
                                      {:breto/problem :checksum-ambiguous :asset asset :pattern pattern :checksum-url url
                                       :entries (mapv value matches)}))
       :else (let [h (value (first matches))]
               (if (hex? h)
                 (str/lower-case h)
                 (throw (ex-info (str "unrecognised checksum for " asset ": " h)
                                 {:breto/problem :checksum-format :asset asset :checksum h :checksum-url url}))))))))

(defn verify!
  "Throws unless `file` hashes to the hex string `want`. The algorithm follows
  from the length of `want`; `origin` names where `want` came from when it is
  not the release itself, such as :lockfile."
  ([file asset want] (verify! file asset want nil))
  ([file asset want origin]
   (let [want (str/lower-case want)
         algorithm (algorithm-by-hex-length (count want))]
     (when-not algorithm
       (throw (ex-info (str "unrecognised checksum for " asset ": " want)
                       {:breto/problem :checksum-format :asset asset :checksum want})))
     (let [have (digest algorithm file)]
       (when-not (= want have)
         (throw (ex-info (str "checksum mismatch for " asset ": expected " want ", got " have)
                         (cond-> {:breto/problem :checksum-mismatch :asset asset :expected want :actual have}
                           origin (assoc :origin origin)))))))))

(defn listed-names
  "The file names a checksum listing mentions."
  [text]
  (->> (str/split-lines text)
       (map #(str/split (str/trim %) #"\s+"))
       (keep (fn [[h & more]] (when (and (hex? h) (seq more)) (listed-name (last more)))))
       vec))
