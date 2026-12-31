;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.released
  "Whether a release of a repository breto.pins names counts as released: a
  release manifest of the channel, signed with both keys of a pinned pair,
  has to list its checksum file.

  A release belongs to its covering manifest, the valid one with the lowest
  sequence whose instant is at or after the release's publication. Publication times
  and listings are GitHub's word. A false one can hide a release and never
  admits one, since the entry itself is signed and a repository, tag and
  asset have one digest over all manifests."
  (:require [babashka.fs :as fs]
            [breto.checksum :as checksum]
            [breto.github :as github]
            [breto.manifest :as manifest]
            [breto.package :as package]
            [breto.pins :as pins]
            [breto.source :as source]
            [briko.version :as version]
            [clojure.string :as str])
  (:import (java.net URI URLDecoder)))

(def ^:private context "metio-release-manifest")

(def ^:private asset-names
  "The assets of a complete channel release: the manifest, its composite and
  its SLH-DSA signature."
  ["manifest" "manifest.mldsa87-p384.sig" "manifest.slh-dsa-sha2-256s.sig"])

(def ^:private max-manifest-bytes
  "The largest manifest asset read. A line takes about 130 bytes, so this
  leaves room for thousands of releases in one manifest."
  (* 1024 1024))

(def ^:private invalid-in-a-row
  "How many invalid manifests one after the other end a search. A single
  damaged one is passed over, while a change of keys makes all that follow
  invalid."
  3)

(def ^:private max-checked
  "How many manifests the search for a covering one opens, which bounds the
  work a channel signing weeks late can cause."
  16)

(def ^:private releases-per-page 30)
(def ^:private max-release-pages 10)
(def ^:private max-candidates 10)

(defn verify
  "Whether `composite` and `slh-dsa`, both bytes, are the signatures of
  `message` by the two keys of one of `pairs`. The verifiers load on first
  use, so a run without pinned releases never pays for them."
  [pairs message composite slh-dsa]
  (let [scheme @(requiring-resolve 'briko.composite/mldsa87-ecdsa-p384-sha512)
        composite? (requiring-resolve 'briko.composite/verify)
        slh-dsa? (requiring-resolve 'briko.slh-dsa/verify-sha2-256s)]
    (boolean
     (some (fn [pair]
             (and (composite? scheme (pins/decode (:composite pair)) context message composite)
                  (slh-dsa? (pins/decode (:slh-dsa pair)) (.getBytes ^String context "UTF-8") message slh-dsa)))
           pairs))))

(defn session
  "What the lookups of one run share: the pinned table, the check of a
  manifest's signatures, and the listings and manifests read so far."
  []
  {:table pins/table :verify verify :state (atom {})})

(defn- session-of
  "The session of `io`. An io without one gets the built-in table, so leaving
  it out never turns the check off."
  [io]
  (or (:manifests io) (session)))

(defn- remembered
  "The value under the path `ks` of the session's state, computed by `f` the
  first time. A failure is not kept."
  [{:keys [state]} ks f]
  (let [found (get-in @state ks ::none)]
    (if (= ::none found)
      (let [value (f)]
        (swap! state assoc-in ks value)
        value)
      found)))

;; Rows

(defn- github-path
  "The decoded path segments of `url` when it is one on github.com, or on a
  host that serves the same paths, with `.` and `..` resolved, else nil."
  [url]
  (when-let [uri (try (URI. (str url)) (catch java.net.URISyntaxException _ nil))]
    (when (#{"github.com" "www.github.com" "redirect.github.com"} (some-> (.getHost uri) str/lower-case))
      (reduce (fn [path segment]
                (case segment
                  ("" ".") path
                  ".." (if (seq path) (pop path) path)
                  (conj path segment)))
              []
              (map #(URLDecoder/decode ^String (str/replace % "+" "%2B") "UTF-8")
                   (str/split (str (.getRawPath uri)) #"/"))))))

(defn- pinned-source
  "The pinned repository the :source of `pkg` names, or nil."
  [{:keys [table]} pkg]
  (when-let [repository (some-> (get-in pkg [:source :github]) str/lower-case)]
    (when (contains? (:repositories table) repository)
      repository)))

(defn- refuse-source! [pkg repository reason]
  (throw (ex-info (str (:name pkg) ": " reason ", so no release manifest can vouch for it")
                  {:breto/problem :manifest-source :package (:name pkg) :repository repository :reason reason})))

(defn- usable!
  "Throws when the pinned table is faulty or `pkg` follows a rolling release
  of the pinned `repository`."
  [{:keys [table]} pkg repository]
  (when-let [problems (seq (pins/problems table))]
    (throw (ex-info (str "the release manifest pins of this breto are faulty: " (str/join "; " problems))
                    {:breto/problem :manifest-pins :package (:name pkg) :problems (vec problems)})))
  (when (package/rolling? pkg)
    (refuse-source! pkg repository (str "its release " (get-in pkg [:source :tag]) " takes new builds under one tag"))))

(defn- row-of
  "What the table says about the release `tag` of the pinned `repository`: the
  :checksums file a manifest has to list, and whether it is :required?."
  [{:keys [table]} repository tag]
  (let [{:keys [since checksums]} (get (:repositories table) repository)]
    {:repository repository :tag tag
     :checksums (str/replace checksums "{version}" tag)
     :required? (or (< (long (:max-chars version/defaults)) (count tag))
                    (not (version/older? tag since)))}))

(defn- row
  "The row for `release` of `pkg`, or nil when its repository is not pinned.
  The definition that applies to the version decides: its :github source, else
  the repository its download URL lies below, whose tag is then the one in the
  URL."
  [{:keys [table] :as s} pkg release]
  (when (seq (:repositories table))
    (let [pkg (package/at pkg (:version release))]
      (if-let [repository (pinned-source s pkg)]
        (do (usable! s pkg repository)
            (row-of s repository (:tag release)))
        (let [[owner name & [releases download tag asset]] (github-path (:url (package/artifact pkg release)))
              repository (some-> name (->> (str owner "/")) str/lower-case)]
          (when (contains? (:repositories table) repository)
            (usable! s pkg repository)
            (when-not (and (= ["releases" "download"] [releases download]) tag asset)
              (refuse-source! pkg repository "its download URL names no release tag"))
            (row-of s repository tag)))))))

(defn required
  "The row of `release` of `pkg` when only a release manifest can admit it,
  or nil. Throws for a pinned repository whose release has no tag to look up."
  [io pkg release]
  (let [found (row (session-of io) pkg release)]
    (when (:required? found) found)))

(def skipped-warning
  "The warning for a release installed without the manifest it needs."
  "--no-verify skipped the release manifest that has to list this release")

(defn skipped?
  "Whether --no-verify skips a manifest for `release` of `pkg`. A release whose
  row cannot be told counts, since without --no-verify it is refused."
  [io pkg release]
  (try (some? (required io pkg release))
       (catch clojure.lang.ExceptionInfo _ true)))

;; The channel

(defn- instant? [s]
  (boolean (and (string? s) (re-matches manifest/instant-pattern s))))

(defn- at-or-after? [a b]
  (not (neg? (compare a b))))

(defn- sequenced
  "The channel release with the :sequence and :suffix its tag names, or nil
  for another tag; :complete? when it can hold a manifest."
  [{:keys [tag published final? assets] :as release}]
  (when-let [[_ n k] (re-matches #"manifest-([1-9][0-9]{0,8})(?:\.([1-9][0-9]{0,8}))?" (str tag))]
    (assoc release :sequence (parse-long n) :suffix (if k (parse-long k) 0)
           :complete? (and final? (instant? published) (every? #(contains? assets %) asset-names)))))

(defn- channel-releases
  "The channel releases read so far."
  [{:keys [state]}]
  (vals (get-in @state [:channel :releases])))

(defn- complete
  "The complete channel releases read so far by sequence, those of one
  sequence in the order they count."
  [s]
  (into (sorted-map)
        (update-vals (group-by :sequence (filter :complete? (channel-releases s)))
                     #(sort-by :suffix %))))

(defn- from-channel
  "Runs the request `f` to the channel, naming the channel in what it throws,
  so a failure is not blamed on the repository of the package."
  [{:keys [table]} f]
  (try (f)
       (catch clojure.lang.ExceptionInfo e
         (throw (ex-info (ex-message e) (assoc (ex-data e) :channel (:channel table)) e)))))

(defn- more!
  "Reads the next page of the channel's releases. False when there is none."
  [io {:keys [table state] :as s}]
  (let [{:keys [pages last?] :or {pages 0}} (:channel @state)]
    (if last?
      false
      (let [{:keys [releases last?]} (from-channel s #(source/github-releases io (:channel table) 100 (inc pages)))]
        (swap! state update :channel
               #(-> (assoc % :pages (inc pages) :last? last?)
                    (update :releases (fnil into {}) (map (juxt :tag identity)) (keep sequenced releases))))
        true))))

(defn- read-asset!
  "The bytes of `asset` of the channel release `tag`, or nil when it is larger
  than a manifest can be."
  [io {:keys [table] :as s} dir {:keys [tag assets]} asset]
  (when (<= (or (get assets asset) 0) max-manifest-bytes)
    (let [file (fs/path dir asset)]
      (from-channel s #((:download! io) (str "https://github.com/" (:channel table) "/releases/download/" tag "/" asset) file))
      (when (<= (fs/size file) max-manifest-bytes)
        (fs/read-all-bytes file)))))

(defn- checked
  "The manifest the channel release `r` holds, or {:invalid reason} when it
  holds none this breto accepts. Each is downloaded and verified once a run; a
  download that fails says nothing about the manifest and is thrown."
  [io {:keys [table verify] :as s} {:keys [tag sequence] :as r}]
  (remembered s [:manifests tag]
    (fn []
      (fs/with-temp-dir [dir {:prefix "breto-manifest-"}]
        (let [[content composite slh-dsa] (map #(read-asset! io s dir r %) asset-names)
              parsed (if (and content composite slh-dsa)
                       (try (manifest/parse content)
                            (catch clojure.lang.ExceptionInfo e {:invalid (ex-message e)}))
                       {:invalid (str "an asset is larger than " max-manifest-bytes " bytes")})]
          (cond
            (:invalid parsed) parsed
            (not= sequence (:sequence parsed)) {:invalid (str "it carries sequence " (:sequence parsed))}
            (not (verify (:keys table) content composite slh-dsa)) {:invalid "no pinned key pair made both signatures"}
            :else parsed))))))

(defn- first-valid
  "The manifest of one sequence: the first of `releases` that is valid."
  [io s releases]
  (some (fn [r] (let [m (checked io s r)] (when-not (:invalid m) m))) releases))

(defn- unverified
  "tag and reason of every channel release found invalid so far."
  [{:keys [state]}]
  (into (sorted-map) (keep (fn [[tag m]] (when (:invalid m) [tag (:invalid m)]))) (:manifests @state)))

(defn- last-valid
  "The manifest of the last of the ascending `sequences` that is valid, the
  first being so, found by halving: a change of keys makes every later one
  invalid."
  [manifest-of sequences]
  (loop [lo 0 hi (count sequences)]
    (if (<= (- hi lo) 1)
      (manifest-of (nth sequences lo))
      (let [mid (quot (+ lo hi) 2)]
        (if (manifest-of (nth sequences mid))
          (recur mid hi)
          (recur lo mid))))))

(defn- newest-manifest
  "The newest valid manifest of the channel, or nil without one."
  [io s]
  (remembered s [:newest]
    (fn []
      (while (and (empty? (complete s)) (more! io s)))
      (let [manifest-of #(first-valid io s (get (complete s) %))]
        (or (some manifest-of (take invalid-in-a-row (rseq (vec (keys (complete s))))))
            (loop []
              (let [sequences (vec (keys (complete s)))]
                (cond
                  (empty? sequences) nil
                  (manifest-of (first sequences)) (last-valid manifest-of sequences)
                  (more! io s) (recur)
                  :else nil))))))))

(defn- reaches-back?
  "Whether the channel was read far enough to know the first manifest
  published at or after `published`: below it a complete one published earlier
  was seen, with no sequence missing in between."
  [s published]
  (let [seen (set (map :sequence (channel-releases s)))
        whole (complete s)
        candidate? (fn [releases] (some #(at-or-after? (:published %) published) releases))
        from (some (fn [[n releases]] (when (candidate? releases) n)) whole)]
    (loop [n (dec (or from (inc (or (first (last whole)) 0))))]
      (cond (zero? n) (some? from)
            (contains? whole n) true
            (contains? seen n) (recur (dec n))
            :else false))))

(defn- covering
  "The covering manifest of a release published at the instant `published`, as
  {:manifest m}, or why there is none: {:status :waiting} while every later
  manifest is still to come, {:status :unverified} when those that could cover
  it are invalid or too many. A manifest is published after its own instant,
  so none published before the release can cover it."
  [io s published]
  (while (and (not (reaches-back? s published)) (more! io s)))
  (loop [[{:keys [sequence] :as r} & more] (mapcat (fn [[_ releases]]
                                                     (when (some #(at-or-after? (:published %) published) releases) releases))
                                                   (complete s))
         settled nil
         row 0
         opened 0
         invalid? false]
    (cond
      (nil? r) {:status (if invalid? :unverified :waiting)}
      (= settled sequence) (recur more settled row opened invalid?)
      (or (= invalid-in-a-row row) (= max-checked opened)) {:status :unverified :opened opened}
      :else (let [m (checked io s r)]
              (cond
                (:invalid m) (recur more settled (inc row) (inc opened) true)
                (at-or-after? (:instant m) published) {:manifest m}
                :else (recur more sequence 0 (inc opened) invalid?))))))

;; Releases of pinned repositories

(defn- releases-page [io s repository page]
  (let [found (remembered s [:pages repository page] #(source/github-releases io repository releases-per-page page))]
    (swap! (:state s) update-in [:published repository] (fnil into {})
           (keep (fn [{:keys [tag published final?]}] (when (and final? (instant? published)) [tag published])))
           (:releases found))
    found))

(defn- published-at
  "When the release `tag` of `repository` was published, from a listing read
  before when it was in one."
  [io s repository tag]
  (remembered s [:published repository tag]
    (fn []
      (let [published (:published_at (github/release io repository tag))]
        (when-not (instant? published)
          (throw (ex-info (str repository " " tag " has no publication time")
                          {:breto/problem :no-release :url (str "https://github.com/" repository "/releases/tag/" tag)})))
        published))))

(defn- lookup
  "The entry of `row` in its covering manifest, as {:status :listed :sequence
  :sha256}, or the :status that keeps it from counting as released."
  [io s {:keys [repository tag checksums]}]
  (let [published (published-at io s repository tag)
        {found :manifest :as outcome} (covering io s published)]
    (if found
      (if-let [sha256 (get (:entries found) [repository tag checksums])]
        {:status :listed :sequence (:sequence found) :sha256 sha256}
        {:status :unlisted :sequence (:sequence found) :instant (:instant found)})
      outcome)))

(defn- refuse!
  "Throws for the release in `row`, nil when `pkg` has none to name, that is
  not released for the reason `outcome` gives."
  [io s pkg version {:keys [repository tag checksums]} {:keys [status sequence instant opened]}]
  (let [newest (when (= :waiting status) (:instant (newest-manifest io s)))
        subject (str (:name pkg) (when version (str " " version)))]
    (throw (ex-info (case status
                      :waiting (str subject " waits for a release manifest")
                      :unlisted (str subject " is not in the release manifest " sequence " that covers its publication")
                      :unverified (str "no release manifest this breto can verify covers " subject))
                    (cond-> {:breto/problem (case status
                                              :waiting :manifest-waiting
                                              :unlisted :manifest-unlisted
                                              :unverified :manifest-unverified)
                             :package (:name pkg) :version version :repository repository :tag tag :checksums checksums
                             :channel (get-in s [:table :channel])}
                      (= :waiting status) (assoc :newest newest)
                      (= :unlisted status) (assoc :sequence sequence :instant instant)
                      (= :unverified status) (assoc :invalid (unverified s) :opened opened))))))

(defn listed!
  "The entry a release manifest holds for `required`, a row `required`
  returned for `version` of `pkg`: the :sequence of the manifest, and the :url
  of the checksum file with the :sha256 it has to have. Throws unless a
  verified manifest lists it."
  [io pkg version {:keys [repository tag checksums] :as required}]
  (let [s (session-of io)
        {:keys [status sequence sha256] :as outcome} (lookup io s required)]
    (when-not (= :listed status)
      (refuse! io s pkg version required outcome))
    {:sequence sequence :sha256 sha256
     :url (str "https://github.com/" repository "/releases/download/" (str/replace tag "/" "%2F") "/" checksums)}))

(defn asset-hash!
  "Downloads the checksum file of `listed`, what `listed!` returned, to `file`
  and returns the SHA-256 it gives for `asset`. The file has to be the one the
  manifest lists and has to name the asset."
  [io {:keys [url sha256 sequence]} asset file]
  ((:download! io) url file)
  (let [actual (checksum/digest "SHA-256" file)]
    (when-not (= sha256 actual)
      (throw (ex-info (str url " is not the file release manifest " sequence " lists: expected " sha256 ", got " actual)
                      {:breto/problem :manifest-digest :url url :sequence sequence :expected sha256 :actual actual}))))
  (let [text (slurp (str file))]
    (or (checksum/listed-sha256 text asset)
        (throw (ex-info (str "no SHA-256 entry for " asset " in " url)
                        {:breto/problem :checksum-entry-missing :url url :asset asset
                         :entries (checksum/listed-names text)})))))

(defn- offered
  "The final releases of `pkg` among `releases` of the pinned `repository` that
  neither :skip nor :revoked names, each with its :row."
  [s pkg repository releases]
  (let [excluded (package/excluded pkg)]
    (for [{:keys [tag published final?]} releases
          :when (and final? (instant? published))
          :let [release (source/release-of pkg tag)]
          :when (and release
                     (not (excluded (:version release)))
                     (= repository (pinned-source s (package/at pkg (:version release)))))]
      (assoc release :published published :row (row-of s repository tag)))))

(defn- candidates
  "The releases of `pkg` that may be chosen without being named, read down to
  the page with one published at or before `instant`, that of the newest valid
  manifest. One below :since ends the reading too, though it is never chosen:
  while nothing from :since on is listed, every page would be read otherwise."
  [io s pkg repository instant]
  (loop [page 1 found []]
    (let [{:keys [releases last?]} (releases-page io s repository page)
          found (into found (offered s pkg repository releases))]
      (if (or last? (nil? instant) (= max-release-pages page)
              (some #(at-or-after? instant (:published %)) found))
        (filter (comp :required? :row) found)
        (recur (inc page) found)))))

(defn- chosen
  "The newest of `releases` a manifest lists, or the active version when that
  is newer or nothing is listed, unless it is revoked: a release that waits
  for its manifest never makes breto go back. :kept? marks an active version
  no manifest is known to list, and :pending names a newer release that waits,
  with the :instant of the newest manifest."
  [io s pkg releases newest-instant {:keys [active recorded?]}]
  (let [stays? (and active (not (package/revocation pkg active)))
        releases (sort #(version/compare (:version %2) (:version %1)) releases)
        within (->> releases
                    (filter #(and newest-instant (at-or-after? newest-instant (:published %))))
                    (take-while #(not (and stays? (version/older? (:version %) active))))
                    (take max-candidates))
        listed? #(or (and recorded? (= active (:version %)))
                     (= :listed (:status (lookup io s (:row %)))))
        found (first (filter listed? within))
        latest (first releases)
        result (cond
                 found (dissoc found :published :row)
                 stays? {:tag (package/tag-of-version (package/at pkg active) active) :version active :kept? (not recorded?)}
                 (nil? latest) (refuse! io s pkg nil nil {:status (if (or newest-instant (empty? (unverified s))) :waiting :unverified)})
                 (seq within) (refuse! io s pkg (:version latest) (:row latest) (lookup io s (:row latest)))
                 :else (refuse! io s pkg (:version latest) (:row latest)
                                {:status (if (or newest-instant (empty? (unverified s))) :waiting :unverified)}))
        pending (cond
                  (and latest (version/older? (:version result) (:version latest))) (:version latest)
                  (and (:kept? result) (= (:version result) (:version latest))) (:version latest))]
    (cond-> result
      pending (assoc :pending {:version pending :instant newest-instant}))))

(defn newest
  "The tag and version of the newest release of `pkg` that counts as released:
  for a pinned repository the newest one a manifest lists, never one below its
  :since, and for every other package the one breto.source/newest finds.
  `opts` name the :active version and whether it was :recorded? as listed;
  see `chosen` for when that one stays."
  [pkg io {:keys [active recorded?] :as opts}]
  (let [{:keys [table] :as s} (session-of io)
        repository (pinned-source s pkg)
        current? #(and recorded? (= active (:version %)) (not ((package/excluded pkg) active)))
        instant #(:instant (newest-manifest io s))]
    (cond
      (or (empty? (:repositories table)) (and (nil? repository) (:unsupported pkg)))
      (source/newest pkg io)

      repository
      (do (usable! s pkg repository)
          (or (when recorded?
                (let [latest (source/latest pkg io)]
                  (when (current? latest) latest)))
              (chosen io s pkg (candidates io s pkg repository (instant)) (instant) opts)))

      ;; a source without a listing offers one release, which the download
      ;; URL of its definition can place in a pinned repository
      :else
      (let [release (source/newest pkg io)
            release (source/fetch-vars (package/at pkg (:version release)) io release)
            found (row s pkg release)]
        (if (or (nil? found) (current? release))
          release
          (chosen io s pkg
                  (when (:required? found)
                    [(assoc release :row found :published (published-at io s (:repository found) (:tag found)))])
                  (instant) opts))))))
