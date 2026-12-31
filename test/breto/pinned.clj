;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.pinned
  "A fake GitHub with repositories a test pins and a release-manifest channel
  for them. Signatures are the name of the key pair that made them, so a test
  signs without cryptography; breto.released-test checks real ones."
  (:require [breto.pins :as pins]
            [breto.support :as s]
            [cheshire.core :as json]
            [clojure.string :as str])
  (:import (java.util Base64)))

(def channel "metio/channel")

(defn pair
  "A key pair of the right sizes whose every byte is `n`."
  [n]
  (let [key #(.encodeToString (Base64/getEncoder) (byte-array % (byte n)))]
    {:composite (key 2689) :slh-dsa (key 64)}))

(defn table
  "A table that pins `rows`, OWNER/NAME to :since, and accepts the `pairs`."
  [rows & pairs]
  {:channel channel
   :keys (mapv pair (or pairs [1]))
   :repositories (update-vals rows (fn [since] {:since since :checksums "SHA256SUMS"}))})

(defn verify
  "Whether both signatures name one of `pairs`."
  [pairs _ composite slh-dsa]
  (boolean (some (fn [{:keys [composite-name slh-dsa-name]}]
                   (and (= composite-name (String. ^bytes composite)) (= slh-dsa-name (String. ^bytes slh-dsa))))
                 (map #(let [n (str (first (pins/decode (:composite %))))] {:composite-name n :slh-dsa-name n}) pairs))))

(defn session
  "A session of one run over the pinned `table`."
  [table]
  {:table table :verify verify :state (atom {})})

(defn at
  "An instant on day `day` of 2027, at `hour`."
  ([day] (at day 0))
  ([day hour]
   (str (.plusSeconds (java.time.Instant/parse "2027-01-01T00:00:00Z") (+ (* 86400 (dec day)) (* 3600 hour))))))

(defn manifest
  "The text of the manifest `sequence` of the instant `instant` listing
  `entries`, [repository tag asset] to digest."
  [sequence instant entries]
  (str "metio-release-manifest 1\nsequence " sequence "\ninstant " instant "\nprevious "
       (if (= 1 sequence) "none" (str/join (repeat 64 "0"))) "\n"
       (str/join (for [[path digest] (sort-by key entries)] (str digest "  " (str/join "/" path) "\n")))))

(def ^:private signatures ["manifest.mldsa87-p384.sig" "manifest.slh-dsa-sha2-256s.sig"])

(defn channel-release
  "The release of the manifest `sequence`, signed at once by the pair `signer`
  names. `more` replaces its :tag, :published, :text, :assets or flags."
  [sequence instant entries & [{:keys [signer] :or {signer 1} :as more}]]
  (merge {:tag (str "manifest-" sequence) :published instant
          :assets (merge {"manifest" (or (:text more) (manifest sequence instant entries))}
                         (zipmap signatures (repeat (str signer))))}
         (dissoc more :signer :text)))

(defn release
  "A release of `tag` with the asset `name` and a checksum file naming it,
  whose digest is under :sums."
  [tag published name & [more]]
  (let [content (str "#!/bin/sh\necho " name " " tag "\n")
        file (s/file! (str name "-" tag) content)
        sums (str (s/sha256 file) "  ./" name "\n")]
    (merge {:tag tag :published published :assets {name content "SHA256SUMS" sums}
            :sums (s/sha256 (s/file! (str name "-" tag "-sums") sums))}
           more)))

(defn- listing-entry [{:keys [tag published draft prerelease assets]}]
  {:tag_name tag :published_at published :draft (boolean draft) :prerelease (boolean prerelease)
   :assets (for [[name content] assets] {:name name :size (count content)})})

(defn- pages
  "The listing of `releases`, newest first, by URL."
  [repository per-page releases]
  (let [chunks (partition-all per-page releases)]
    (into {} (for [i (range (inc (count chunks)))]
               [(str "https://api.github.com/repos/" repository "/releases?per_page=" per-page "&page=" (inc i))
                (json/generate-string (map listing-entry (nth chunks i [])))]))))

(defn world
  "The :files and :texts of `repositories`, OWNER/NAME to releases from the
  oldest to the newest, and of the `manifests` of the channel, likewise. The
  last final release of a repository is its latest unless one is :latest."
  [repositories manifests]
  (let [all (assoc repositories channel manifests)
        contents (into {} (for [[repository releases] all
                                {:keys [tag assets]} releases
                                [name content] assets]
                            [(str "https://github.com/" repository "/releases/download/" tag "/" name) content]))]
    {:files (into {} (for [[url content] contents]
                       [url (s/file! (str/replace (subs url 19) "/" "-") content)]))
     :texts (into contents (mapcat (fn [[repository releases]]
                               (concat (pages repository (if (= channel repository) 100 30) (reverse releases))
                                       (for [r releases]
                                         [(str "https://api.github.com/repos/" repository "/releases/tags/" (:tag r))
                                          (json/generate-string (listing-entry r))])
                                       (when-let [latest (or (some #(when (:latest %) %) releases)
                                                             (last (remove #(or (:draft %) (:prerelease %)) releases)))]
                                         [[(str "https://github.com/" repository "/releases/latest")
                                           (json/generate-string {:tag_name (:tag latest)})]]))))
                  all)}))

(defn io
  "The network of `world` for one run of a breto that pins `table`, noting
  every URL asked for in `requests`."
  ([world table] (io world table (atom [])))
  ([{:keys [files texts]} table requests]
   (assoc (s/fake-io files texts requests) :manifests (session table))))

(defn api-requests [requests]
  (filterv #(str/starts-with? % "https://api.github.com/") requests))
