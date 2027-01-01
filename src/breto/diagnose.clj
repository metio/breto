;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.diagnose
  "Turns the data a failure carries into an explanation and what to do about
  it. Follow-up lookups come in as `probes`, so a diagnosis can be computed
  offline; a probe that fails is ignored rather than hiding the original error."
  (:require [briko.version :as version]
            [breto.fs-failure :as fs-failure]
            [breto.github :as github]
            [breto.package :as package]
            [clojure.string :as str])
  (:import (java.time Instant)))

(defn github-probes [io]
  (let [release (memoize (fn [repo tag] (github/release io repo tag)))]
    {:repo (fn [repo] (github/repo-info io repo))
     :assets (fn [repo tag] (:assets (release repo tag)))
     :published (fn [repo tag] (:published_at (release repo tag)))
     :now #(Instant/now)}))

(defn- repo-lookup
  "What the :repo probe learned about `repo`: its API representation,
  {:missing true} when GitHub answered 404 for it, or nil when the lookup
  failed in any other way, which says nothing about the repository."
  [probes repo]
  (when-let [f (:repo probes)]
    (try (f repo)
         (catch Exception e
           (let [data (ex-data e)]
             (when (and (= :http-status (:breto/problem data)) (= 404 (:status data)))
               {:missing true}))))))

(defn- probe [probes k & args]
  (when-let [f (get probes k)]
    (try (apply f args) (catch Exception _ nil))))

(def ^:private platform-aliases
  "Spellings of one platform, so x86_64 and amd64 count as the same token."
  [[#"x86[-_]64|x64" "amd64"] [#"aarch64" "arm64"] [#"i[36]86|x86(?![-_]?64)" "386"]
   [#"macos|osx|apple-darwin" "darwin"]])

(defn- tokens [s]
  (let [canonical (reduce (fn [t [re to]] (str/replace t re to)) (str/lower-case (str s)) platform-aliases)]
    (set (remove str/blank? (str/split canonical #"[-_.+/]+")))))

(defn similarity [a b]
  (let [x (tokens a) y (tokens b)
        union (count (into x y))]
    (if (zero? union) 0 (/ (count (filter x y)) union))))

(defn closest
  "Up to `n` of `candidates` that look most like `target`."
  [target candidates n]
  (->> candidates
       (map (fn [c] [c (similarity target c)]))
       (filter (comp pos? second))
       (sort-by (comp - second))
       (take n)
       (map first)))

(defn as-template
  "Writes `asset-name` as an :asset template by putting placeholders where the
  tag or version appear."
  [asset-name {:keys [tag version]}]
  (cond-> asset-name
    (seq tag) (str/replace tag "{tag}")
    (and (seq version) (not (str/includes? asset-name "{tag}"))) (str/replace version "{version}")))

(def ^:private checksum-like #"(?i)(sha256|sha512|checksum|sums?$|\.sha\d*$|\.sha\d*sum$)")

(defn suggest-tag-prefix
  "The text in front of the first digit of `tag`."
  [tag]
  (second (re-matches #"(.*?)(\d.*)" tag)))

(defn suggest-strip
  "A :strip value under which a file named like `path` would sit where :bins
  expects it, given the archive `listing` after the current `strip`."
  [listing path strip]
  (let [wanted (package/file-name path)
        depth (count (str/split path #"/"))]
    (some (fn [entry]
            (let [parts (str/split entry #"/")]
              (when (and (= wanted (last parts)) (> (count parts) depth))
                (+ (or strip 0) (- (count parts) depth)))))
          listing)))

(defn- executables-like [listing]
  (->> listing
       (remove #(re-find #"(?i)\.(md|txt|1|html|json|yaml|yml|toml|sh|bash|zsh|fish|ps1|png|svg)$|LICENSE|README|CHANGELOG|completions?" %))
       (take 8)))

(defn- epoch->instant [s]
  (try (str (Instant/ofEpochSecond (parse-long s))) (catch Exception _ nil)))

(defn- refused? [{:keys [status]}]
  (contains? #{403 429} status))

(defn- github-api? [{:keys [url]}]
  (str/starts-with? (str url) "https://api.github.com/"))

(defn server-message
  "What the server said in the excerpt of its refusal: the \"message\" of
  a JSON body such as GitHub's, else the excerpt itself, or nil."
  [{:keys [body]}]
  (when-not (str/blank? body)
    (if-let [[_ message] (re-find #"\"message\"\s*:\s*\"((?:[^\"\\]|\\.)*)\"" body)]
      (str/replace message #"\\(.)" "$1")
      body)))

(defn- primary-limit?
  "Whether a refusal says the requests allowed until the reset are used up."
  [{:keys [headers] :as data}]
  (and (refused? data) (= "0" (get headers "x-ratelimit-remaining"))))

(defn- secondary-limit?
  "Whether a refusal is GitHub's secondary rate limit, which it imposes on
  bursts and concurrent requests whatever the primary limit has left: it
  names a wait in retry-after, or says so in its message."
  [{:keys [headers] :as data}]
  (and (refused? data)
       (or (some? (get headers "retry-after"))
           (boolean (re-find #"(?i)secondary rate limit" (str (server-message data)))))))

(defn- wait-text
  "A retry-after value, seconds or an HTTP date, as words."
  [retry-after]
  (if (re-matches #"\d+" retry-after) (str retry-after " seconds") (str "until " retry-after)))

(defn- rate-facts
  "The rate-limit headers of a refusal, as facts."
  [{:keys [headers]}]
  (let [{:strs [x-ratelimit-limit x-ratelimit-remaining x-ratelimit-used x-ratelimit-resource
                x-ratelimit-reset retry-after]} headers]
    (cond-> []
      x-ratelimit-remaining
      (conj (str "The " (or x-ratelimit-resource "API") " limit had " x-ratelimit-remaining " requests left"
                 (when x-ratelimit-limit (str " of " x-ratelimit-limit))
                 (when x-ratelimit-used (str ", " x-ratelimit-used " used"))
                 "."))
      x-ratelimit-reset (conj (str "The limit resets at " (epoch->instant x-ratelimit-reset) "."))
      retry-after (conj (str "The server asked to wait " (wait-text retry-after) " before retrying.")))))

(defn- github-repo [{:keys [source]}]
  (:github source))

(defmulti explain
  "A map of :summary, :facts and :advice for one failure."
  (fn [data _] (:breto/problem data)))

(def ^:private upload-window-hours
  "How long after publishing a release breto takes a missing asset as one
  upstream has not uploaded yet. Projects with many build jobs publish the
  release first and attach each build when its job finishes."
  24)

(defn- minutes-since [published now]
  (try (.toMinutes (java.time.Duration/between (Instant/parse published) now))
       (catch Exception _ nil)))

(defn- missing-asset
  "The explanation for a release without the expected asset, given the names
  of the assets it has and, from `probes`, when it was published."
  [{:keys [asset tag version repo names fact]} probes]
  (let [near (closest asset names 3)
        age (when repo
              (when-let [published (probe probes :published repo tag)]
                (some-> (probe probes :now) (->> (minutes-since published)))))
        fresh? (and age (< age (* 60 upload-window-hours)))]
    {:summary (str "The release " tag " has no asset named " asset
                   (when fresh? (str "; it was published " (if (< age 120) (str age " minutes") (str (quot age 60) " hours")) " ago")) ".")
     :facts (cond-> [fact]
              (seq near) (conj (str "Closest assets in " tag ": " (str/join ", " near))))
     :advice (cond-> []
               fresh?
               (conj (str "Upstream may still be uploading its builds. If the previous release has its asset under the same :asset"
                          " template, nothing needs to change: a later run installs " version " once the asset appears."))
               (seq near)
               (conj (str "If upstream renamed the asset, set :asset to "
                          (pr-str (as-template (first near) {:tag tag :version version})) "."))
               (and (seq names) (empty? near))
               (conj (str "None of its " (count names) " assets looks similar; upstream may have stopped building for this platform."
                          " :skip [" (pr-str version) "] installs the newest release before it instead."))
               true
               (conj "If the new name only applies from this version on, keep the old :asset for older versions in a :history entry."
                     (str "Compare against the release page: https://github.com/" (or repo "OWNER/REPO") "/releases/tag/" tag)))}))

(defn- attempt-facts
  "The fact naming how often a request was sent, when it was sent more than
  once."
  [{:keys [attempts]}]
  (when (and attempts (< 1 attempts))
    [(str "breto sent the request " attempts " times, waiting longer before each retry, and every attempt failed.")]))

(defn- http-explanation [{:keys [status url stage asset tag version] :as data} probes]
  (let [repo (github-repo data)]
    (cond
      (primary-limit? data)
      {:summary (str (if (github-api? data) "GitHub's API" "The server")
                     " refused the request because the rate limit is used up.")
       :facts (into [(str "GET " url " returned " status)] (rate-facts data))
       :advice ["Set :token-command in the config, e.g. [\"gh\" \"auth\" \"token\"]; authenticated requests get 5000 an hour instead of 60."
                "Or export GITHUB_TOKEN or GH_TOKEN, e.g. with an EnvironmentFile= for the systemd service."
                "Otherwise the next run after the reset time succeeds without changes."]}

      (secondary-limit? data)
      {:summary (str (if (github-api? data) "GitHub's API" "The server")
                     " refused the request because too many were sent in a short time (a secondary rate limit).")
       :facts (cond-> (into [(str "GET " url " returned " status)] (rate-facts data))
                (server-message data) (conj (str "The server said: " (server-message data))))
       :advice [(if-let [wait (get-in data [:headers "retry-after"])]
                  (str "Wait " (wait-text wait) " before the next run; a run before that is refused again.")
                  "Wait at least a minute before the next run; a run before that is refused again.")
                "Spread the requests out: raise :delay in the config, or pass --delay."
                "This limit applies whatever the hourly limit has left, so a token does not lift it."]}

      (and (= 403 status) (github-api? data))
      {:summary (if-let [message (server-message data)]
                  (str "GitHub's API refused the request: " message (when-not (re-find #"[.!?]$" message) "."))
                  "GitHub's API refused the request without saying why.")
       :facts (into [(str "GET " url " returned 403")] (rate-facts data))
       :advice ["The hourly limit was not used up, so waiting does not help."
                "GitHub refuses a token for an organisation whose policy does not admit it, such as an IP allow list; the same request without a token may succeed."
                "Repeat the request with curl, with and without the token, to see which of them GitHub refuses."]}

      (and (= 401 status) (str/starts-with? (str url) "https://api.github.com/"))
      {:summary "GitHub's API rejected the token breto sent."
       :facts [(str "GET " url " returned 401")]
       :advice ["The token has expired, was revoked, or the :token-command prints something other than the token on its first line."
                "Create a new token on GitHub and store it where :token-command reads it, or fix GITHUB_TOKEN or GH_TOKEN."
                "breto doctor checks the token against GitHub."]}

      (>= (or status 0) 500)
      {:summary "The server answered with an error of its own; this is usually temporary."
       :facts (into [(str "GET " url " returned " status)] (attempt-facts data))
       :advice ["Nothing to change locally. The next scheduled run retries."
                "If it persists for days, check the project's status page or issue tracker."]}

      (and (:channel data) (= 404 status))
      {:summary (str "The release manifests of " (:channel data) " could not be read, so breto cannot tell which releases count.")
       :facts [(str "GET " url " returned 404")]
       :advice ["Run the command again later; packages that need no release manifest are not affected."
                (str "If it persists, report it to " (:channel data) ".")]}

      (and (= :resolve stage) repo (#{404 406} status))
      (let [info (repo-lookup probes repo)]
        (cond
          (nil? info)
          {:summary (str "GitHub answered " status " for the latest release of " repo ", and breto could not look up the repository to say why.")
           :facts [(str "GET " url " returned " status)]
           :advice ["Run the command again; the lookup may have hit a rate limit or a network error."
                    "Rerun with --debug to see every request breto makes."]}

          (:missing info)
          {:summary (str "The repository " repo " does not exist on GitHub or is private.")
           :facts [(str "GET " url " returned " status)]
           :advice ["Check whether the project moved to another owner or another host such as GitLab."
                    "Point :source at its new home; a :history entry keeps older versions installable from the old one."]}

          (not= (str/lower-case repo) (str/lower-case (str (:full_name info))))
          {:summary (str "The repository moved from " repo " to " (:full_name info) ".")
           :facts [(str "GET " url " returned " status)
                   "GitHub does not redirect releases/latest for a renamed repository."]
           :advice [(str "Change :source to {:github \"" (:full_name info) "\"} in the package definition.")]}

          :else
          {:summary (str repo " has no release marked as latest.")
           :facts [(str "GET " url " returned " status)]
           :advice ["Projects that only publish pre-releases have no latest release."
                    "Install a specific version with breto install PKG@VERSION, or pin one under :pins."]}))

      (and (= :download stage) (= 404 status))
      (missing-asset {:asset asset :tag tag :version version :repo repo
                      :names (when repo (map :name (probe probes :assets repo tag)))
                      :fact (str "GET " url " returned 404")}
                     probes)

      (and (= :verify stage) (= 404 status))
      (let [assets (when repo (probe probes :assets repo tag))
            digest? (some #(and (= asset (:name %)) (:digest %)) assets)
            sums (filter #(re-find checksum-like %) (map :name assets))]
        {:summary "The checksum file the package names does not exist for this release."
         :facts (cond-> [(str "GET " url " returned 404")]
                  (seq sums) (conj (str "Checksum-like assets in " tag ": " (str/join ", " sums))))
         :advice (cond-> []
                   digest? (conj "GitHub records a digest for this asset, so removing :checksum from the definition is enough.")
                   (seq sums) (conj (str "Otherwise set :checksum to " (pr-str (as-template (first sums) {:tag tag :version version})) "."))
                   (and (not digest?) (empty? sums)) (conj "Upstream stopped publishing checksums; removing :checksum makes breto refuse unverifiable downloads instead."))})

      :else
      {:summary (str "The request was refused with status " status ".")
       :facts (cond-> [(str "GET " url " returned " status)]
                (server-message data) (conj (str "The server said: " (server-message data))))
       :advice ["Open the URL in a browser to see what the server says."
                "Rerun with --debug to see every request breto makes."]})))

(defmethod explain :http-status [data probes]
  (http-explanation data probes))

(defn- duration [ms]
  (if (zero? (mod ms 1000)) (str (quot ms 1000) " s") (str ms " ms")))

(defmethod explain :network [{:keys [url exception received expected limit] :as data} _]
  (cond
    (= "idle-timeout" exception)
    {:summary (str "The server sent nothing for " (if limit (duration limit) "too long")
                   (when (and received (pos? received))
                     (str " after " received (when expected (str " of " expected)) " bytes"))
                   ", so breto gave up on the stalled connection.")
     :facts (into [(str "GET " url " failed with " exception)] (attempt-facts data))
     :advice ["Run the command again; nothing was installed from the stalled transfer."
              "If it keeps stalling, the server or a proxy on the way holds connections open without sending; try again later or from another network."]}

    received
    {:summary (str "The download broke off after " received (when expected (str " of " expected)) " bytes.")
     :facts (into [(str "GET " url " failed with " exception)] (attempt-facts data))
     :advice ["Run the command again; nothing was installed from the partial download."
              "If it keeps breaking off, check for a proxy or a flaky link, or raise :delay to spread the traffic."]}

    :else
    {:summary "The server could not be reached."
     :facts [(str "GET " url " failed with " exception)]
     :advice ["Check the network connection, DNS and any VPN that is required."
              "A scheduled run needs Wants=network-online.target and After=network-online.target in its unit."]}))

(defmethod explain :http-refused [{:keys [url exception limit]} _]
  (let [fact (str "GET " url " was refused: " exception)]
    (case exception
      "insecure-url"
      {:summary "breto fetches over https only, except from this machine."
       :facts [fact]
       :advice ["Change the URL in the package definition to https; plain http is accepted for localhost and 127.0.0.1 only."]}
      "too-large"
      {:summary (str "The answer is larger than breto reads" (when limit (str " (" limit " bytes)")) ".")
       :facts [fact]
       :advice ["Open the URL to see what the server returns; an answer this large is likely not the document or file the definition means."]}
      ("too-many-redirects" "redirect-refused")
      {:summary "The server redirected in a way breto does not follow."
       :facts [fact "breto follows at most 5 redirects, and none from https to http."]
       :advice ["Open the URL to see where it leads, and point the definition at the final address."]}
      {:summary "The server's answer broke a rule breto holds every answer to."
       :facts [fact]
       :advice ["Rerun with --debug to see every request breto makes."]})))

(defmethod explain :invalid-json [{:keys [url exception line column]} _]
  {:summary (if (= "yaml" exception) "The document is not YAML breto accepts." "The document is not JSON breto accepts.")
   :facts [(str (or url "The document") " was refused: " exception
                (when line (str " at line " line ", column " column)))]
   :advice ["Open the URL to see what the server returns; it may answer with an error page or a format the definition does not expect."]})

(defmethod explain :tag-prefix [{:keys [tag tag-prefix]} _]
  (let [suggested (suggest-tag-prefix tag)]
    {:summary (str "The release tag " tag " does not start with the :tag-prefix " (pr-str tag-prefix) ".")
     :facts [(str "breto reads the version as the tag minus :tag-prefix.")]
     :advice [(if suggested
                (str "Set :tag-prefix " (pr-str suggested) " in the package definition.")
                "Set :tag-prefix to the text that precedes the version in the tag.")
              "If only older releases used the old prefix, keep it for them in a :history entry."]}))

(defmethod explain :unsupported-platform [{:keys [package platform supported]} _]
  {:summary (str "The definition of " package " describes no release for " platform ".")
   :facts [(str "It has releases for " (str/join ", " supported) ".")
           "Each :platforms entry of a definition names a platform with releases."]
   :advice [(str "If the project publishes a build for " platform ", add a :platforms entry for it, e.g. "
                 "{:platforms {" (pr-str platform) " {:asset \"…\"}}}, in the definition or an overlay.")]})

(defmethod explain :no-release [{:keys [url]} _]
  {:summary "The release lookup answered without a tag."
   :facts [(str "GET " url " returned no tag_name")]
   :advice ["Open the URL to see what the server returns; the project may have changed how it publishes releases."]})

(defmethod explain :no-github-release [{:keys [repo]} _]
  {:summary (str repo " has no published release on GitHub.")
   :facts [(str "GET https://api.github.com/repos/" repo "/releases/latest returned 404; GitHub leaves pre-releases and drafts out of it.")]
   :advice ["breto draft reads the assets of a release; a project publishing only tags or pre-releases needs a definition written by hand."]})

(defmethod explain :already-defined [{:keys [package file by repo]} _]
  {:summary (str "breto draft adds no second definition of a package a registry has.")
   :facts [(if (= :source by)
             (str "That definition installs " repo " under the name " package ".")
             (str "A definition named " package " exists."))]
   :advice [(str "Change that definition instead of adding another one; breto info " package " shows it.")
            "Pass --name to draft the package under another name only if it is a different program."]})

(defmethod explain :no-matching-assets [{:keys [repo tag assets todos]} _]
  {:summary (str "No asset of " repo " " tag " names linux or darwin with x86_64 or aarch64.")
   :facts (into [(str "Its assets: " (str/join ", " assets))] todos)
   :advice ["If the project ships builds under other names, write the definition by hand with its :platforms."]})

(defmethod explain :rolling-no-match [{:keys [repo tag asset]} probes]
  (let [names (map :name (probe probes :assets repo tag))]
    {:summary (str "No asset in the rolling release " tag " matches " asset ".")
     :facts (cond-> [] (seq names) (conj (str "Assets include: " (str/join ", " (take 5 (closest asset names 5))))))
     :advice ["Adjust :asset so that {version} stands where the build identifier appears in the asset names."]}))

(defn- unverified-advice
  "What to do about an asset nothing can verify, given the checksum-like
  assets of its release."
  [sums tag version]
  (cond-> []
    (seq sums) (conj (str "Set :checksum to " (pr-str (as-template (first sums) {:tag tag :version version})) "."))
    (seq version) (conj (str "If upstream publishes nothing to verify against, add {:before "
                             (pr-str (version/next-version version))
                             " :verify false} to :history; newer releases stay verified."))
    true (conj "GitHub only records digests for assets uploaded since mid-2025, so a new release usually fixes this."
               "breto install --no-verify installs this one release once while accepting the risk.")))

(defmethod explain :no-checksum [{:keys [repo tag asset version] :as data} probes]
  (let [sums (when (github-repo data)
               (filter #(re-find checksum-like %) (map :name (probe probes :assets repo tag))))]
    {:summary (str "There is nothing to verify " asset " against.")
     :facts (cond-> ["GitHub recorded no digest for this asset, and the package names no :checksum file."]
              (seq sums) (conj (str "Checksum-like assets in " tag ": " (str/join ", " sums))))
     :advice (unverified-advice sums tag version)}))

(defmethod explain :checksum-entry-missing [{:keys [asset url entries pattern]} _]
  (if pattern
    {:summary (str "The checksum pattern finds no hash for " asset ".")
     :facts [(str "Checked " url) (str "Pattern: " pattern)]
     :advice ["If the document names the asset differently, the asset itself may have been renamed; check :asset."
              "If the document changed its layout, adjust the :match of :checksum."]}
    {:summary (str "The checksum file does not list " asset ".")
     :facts (cond-> [(str "Checked " url)]
              (seq entries) (conj (str "It lists: " (str/join ", " (closest asset entries 5)))))
     :advice ["If the file lists the asset under another name, the asset itself may have been renamed; check :asset."
              "If the checksum file covers other assets only, point :checksum at the right one."]}))

(defmethod explain :checksum-mismatch [{:keys [asset expected actual origin kept source]} _]
  (cond
    kept
    {:summary (str "The " asset " breto resolved differs from the one the lock file recorded.")
     :facts [(str "Locked   " expected) (str "Got      " actual) (str "Kept     " kept)]
     :advice (cond-> [(str "Compare " kept " with the " asset " the lock was made from to see which dependency resolved differently.")
                      "A different npm, uv or node version, or a registry that changed what it serves before the cut-off, produces this."]
               (seq (:extras source))
               (conj "A lock made before the definition named its :extras differs too: keep the older :source for that version in :history, and pin a newer version for the extras.")
               true
               (conj "Do not delete the entry from the lock file to make this go away: this is what it is there to catch."))}
    (= :lockfile origin)
    {:summary (str "The download of " asset " differs from the one the lock file recorded.")
     :facts [(str "Locked   " expected) (str "Got      " actual)]
     :advice ["Upstream replaced the asset after it was locked, or the download was corrupted; retry first."
              "If upstream confirms the new file, breto update without --locked installs it and records its hash."
              "Do not delete the entry from the lock file to make this go away: this is what it is there to catch."]}
    (= :definition origin)
    {:summary (str "The download of the " asset " differs from the SHA-256 its definition pins.")
     :facts [(str "Pinned   " expected) (str "Got      " actual)]
     :advice ["Retry first: an interrupted download produces this."
              "If it persists, upstream replaced the asset after the pin was made; compare it with the digest the release lists before moving the pin."]}
    :else
    {:summary (str "The download of " asset " does not match its published checksum.")
     :facts [(str "Expected " expected) (str "Got      " actual)]
     :advice ["Retry later: an interrupted download or a stale mirror produces this."
              "If it persists, upstream replaced the file after publishing the checksum; report it to the project."
              "Do not bypass this with --no-verify: a mismatch is exactly what verification exists to catch."]}))

(defmethod explain :pypi-extra-missing [{:keys [package version extras provided]} _]
  {:summary (str package " " version " does not declare the extra " (str/join ", " extras) ".")
   :facts [(str "Extras it declares: " (if (seq provided) (str/join ", " provided) "none"))]
   :advice ["Correct the name in :extras of the definition's :source."
            "If only older releases lack the extra, give them a :source of their own in :history."]})

(defmethod explain :link-in-tree [{:keys [path root]} _]
  {:summary (str "breto writes nothing through the symbolic link " path ".")
   :facts [(str "The installed version is " root ".")]
   :advice ["Uninstall the package and install it again."
            "If the new installation has the link too, report it upstream."]})

(defmethod explain :checksum-format [{:keys [checksum]} _]
  {:summary "The checksum does not look like a SHA or MD5 hash."
   :facts [(str "Got " checksum)]
   :advice ["Check that :checksum names a checksum file and not a signature or another asset."]})

(defmethod explain :unpack-failed [{:keys [file stderr escaping]} _]
  (if (seq escaping)
    {:summary (str file " holds entries that would unpack outside of its directory, so nothing was unpacked.")
     :facts [(str "Entries: " (str/join ", " escaping))]
     :advice ["Do not install this archive; an entry like ../file can overwrite files anywhere you can write."
              "Report it upstream, and compare the download with the release page."]}
  (let [missing (second (re-find #"(?i)(\w+): Cannot exec" (str stderr)))]
    {:summary (str "Could not unpack " file ".")
     :facts [(str/trim (str stderr))]
     :advice (if missing
               [(str "Install " missing "; breto needs it for this archive format.")]
               ["The download may not be the archive its name suggests; check the asset in the release."
                "breto doctor checks that tar and its compressors are installed."])})))

(defmethod explain :path-missing [{:keys [path listing strip asset]} _]
  (let [strip-hint (suggest-strip listing path strip)
        exes (executables-like listing)]
    {:summary (str asset " does not contain " path " where :bins expects it.")
     :facts (cond-> [(str "Unpacked with :strip " (or strip 0) ", the archive holds " (count listing) " files.")]
              (seq exes) (conj (str "Likely binaries: " (str/join ", " exes))))
     :advice (cond-> []
               strip-hint (conj (str "Set :strip " strip-hint "; the file sits deeper in the archive."))
               (and (not strip-hint) (seq exes)) (conj (str "Point :bins at the binary, e.g. {\"" (package/file-name path) "\" " (pr-str (first exes)) "}."))
               true (conj "If the layout changed with this release, keep the old values for older versions in a :history entry."))}))

(defmethod explain :filesystem [{:keys [exception path]} _]
  {:summary "A file operation failed."
   :facts [(str exception ": " path)]
   :advice [(cond
              (re-find #"AccessDenied" (str exception)) "Check that the store and bin directories belong to the user running breto."
              (re-find #"FileSystemException|IOException" (str exception)) "Check free space with df on the store's filesystem."
              :else "Check the store and bin directories.")
            "breto doctor checks both directories."]})

(defmethod explain :unknown-package [{:keys [package known]} _]
  (let [near (closest package known 3)]
    {:summary (str "No registry defines a package called " package ".")
     :facts (cond-> [] (seq near) (conj (str "Similar names: " (str/join ", " near))))
     :advice ["Fix the name in the command or in :packages of the config."
              "Or add a definition for it to one of the :registries directories."]}))

(defmethod explain :unknown-group [{:keys [group known]} _]
  (let [near (closest group known 3)]
    {:summary (str "No registry defines a group called " group ".")
     :facts (cond-> [(str "Groups are " (if (seq known) (str/join ", " known) "not defined in any registry") ".")]
              (seq near) (conj (str "Similar names: " (str/join ", " near))))
     :advice ["Fix the name in the command or in :packages of the config."
              (str "Or add " group ".edn with {:members [...]} to one of the :registries directories.")]}))

(defmethod explain :invalid-package [{:keys [package problems files]} _]
  {:summary (if (str/starts-with? (str package) "@")
              (str "The group " package " is invalid.")
              (str "The definition of " package " is invalid."))
   :facts (cond-> (vec problems)
            (seq files) (conj (str "Defined in: " (str/join ", " files))))
   :advice ["Fix the definition; breto info PKG shows it once it loads."
            "The commands that do not name it leave it out. A registry can use a form only a newer breto reads, which breto update breto installs."]})

(defmethod explain :invalid-config [{:keys [file key expected]} _]
  {:summary (str "The configuration " file " sets " key " to a value of the wrong type.")
   :facts [(str key " must be " expected ".")]
   :advice [(str "Fix " key " in " file "; breto reads the configuration before every command.")]})

(defmethod explain :not-installed [{:keys [package version installed]} _]
  {:summary (str package " " version " is not installed.")
   :facts [(str "Installed versions: " (if (seq installed) (str/join ", " installed) "none"))]
   :advice [(str "breto install " package "@" version " installs it first.")]})

(defmethod explain :not-in-store [{:keys [package store installed]} _]
  (let [near (closest package installed 3)]
    {:summary (str "The store at " store " has no package called " package ".")
     :facts (cond-> [] (seq near) (conj (str "Similar installed packages: " (str/join ", " near))))
     :advice ["breto list shows what is installed."]}))

(defmethod explain :still-configured [{:keys [package]} _]
  {:summary (str package " is listed under :packages, so the next breto update installs it again.")
   :facts []
   :advice [(str "Remove " package " from :packages in the config; with :prune true, breto gc then removes it.")
            (str "Or run breto uninstall --force " package " to remove it until the next update.")]})

(defmethod explain :prune-blocked [{:keys [package blocking]} _]
  {:summary (str package " was kept: configured packages still run commands from it.")
   :facts (vec (for [[link owner] blocking]
                 (str link " points into " package " but belongs to " owner)))
   :advice [(str "breto update installs " (str/join ", " (distinct (map second blocking)))
                 " and takes the links over; the next breto gc then removes " package ".")
            "If that update fails, its own diagnosis says why."]})

(defmethod explain :all-skipped [{:keys [package latest skip revoked source]} _]
  {:summary (str "The latest release of " package ", " latest ", is listed in :skip or :revoked, and no older release is left to install.")
   :facts (cond-> [(str ":skip " (pr-str (vec skip)))]
            (seq revoked) (conj (str ":revoked " (pr-str (vec revoked))))
            true (conj (str "Source: " (pr-str source))))
   :advice [(if (or (:github source) (:gitlab source) (:forgejo source) (:gitea source))
              "Remove a version from :skip, or pin a version under :pins in the config that is not revoked."
              "This source lists no older releases; pin a version under :pins in the config that is not revoked.")]})

(defmethod explain :revoked [{:keys [package version reason]} _]
  {:summary (str package " " version " is revoked, so breto installs and activates it on no path.")
   :facts [(str "Reason: " reason)]
   :advice [(str "Choose another version of " package "; breto install " package " installs the newest one that is not revoked.")
            (str "Remove " package "@" version " from :pins in the config, from the group or project that pins it, and from the lock file.")]})

(def ^:private manifest-waits
  "What a release manifest is to somebody who meets one for the first time."
  "breto installs a release of this repository only once a release manifest, signed with both release keys, lists it.")

(defmethod explain :manifest-waiting [{:keys [package version repository channel newest]} _]
  {:summary (if version
              (str package " " version " is newer than the newest release manifest, so it counts as not yet released.")
              (str "No release of " package " counts as released yet."))
   :facts (cond-> [manifest-waits
                   (if newest
                     (str "The newest manifest of " channel " covers releases up to " newest ".")
                     (str channel " has published no manifest this breto can verify."))]
            repository (conj (str "Repository: " repository)))
   :advice ["Try again later; the release installs once the next manifest lists it."]})

(defmethod explain :manifest-unlisted [{:keys [package version tag repository checksums channel sequence instant]} _]
  {:summary (str "The release manifest that covers " package " " version " does not list it, so it counts as never released.")
   :facts [manifest-waits
           (str "Manifest " sequence " of " channel ", of " instant ", has no entry " repository "/" tag "/" checksums ".")]
   :advice [(str "Install another version; breto install " package " chooses the newest one a manifest lists.")
            (str "Later manifests do not list it either: " repository " has to publish a new release.")]})

(defmethod explain :manifest-unverified [{:keys [package version channel invalid opened]} _]
  {:summary (str "breto cannot verify a release manifest that covers " package (when version (str " " version)) ".")
   :facts (cond-> [manifest-waits]
            opened (conj (str "breto opened " opened " manifests of " channel " and stopped."))
            (seq invalid) (into (map (fn [[tag reason]] (str tag ": " reason))) (take 5 invalid)))
   :advice ["Run breto update breto: the manifests may be signed with keys only a newer breto knows."
            (str "If the newest breto refuses them too, they are damaged or forged; report it to " channel ".")]})

(defmethod explain :manifest-digest [{:keys [url sequence expected actual]} _]
  {:summary "The checksum file of the release is not the one its release manifest lists."
   :facts [(str "File: " url) (str "Manifest " sequence " lists: " expected) (str "Downloaded: " actual)]
   :advice ["The release was changed after it was published. Do not bypass this with --no-verify."
            "Report it to the repository, and install another version until it is explained."]})

(defmethod explain :manifest-source [{:keys [package repository reason]} _]
  {:summary (str "The definition of " package " does not say which release of " repository " it installs, so no release manifest can vouch for it.")
   :facts [manifest-waits (str "In the definition: " reason ".")]
   :advice [(str "Give it :source {:github " (pr-str repository) "} without a :tag, or a :url below https://github.com/" repository "/releases/download/TAG/.")]})

(defmethod explain :manifest-pins [{:keys [problems]} _]
  {:summary "The table of pinned repositories built into this breto is faulty, so it installs nothing from them."
   :facts (vec problems)
   :advice ["This is a bug in breto; install another version of it and report it to metio/breto."]})

(defmethod explain :manifest-format [{:keys [line reason]} _]
  {:summary "The file is no release manifest breto accepts."
   :facts [(str (when line (str "Line " line " ")) reason ".")]
   :advice ["A manifest has to be the exact bytes metio/ci renders; report it to the repository that published it."]})

(defmethod explain :manifest-unchecked [{:keys [package version]} _]
  {:summary (str "breto was about to install " package " " version " without looking it up in the release manifests, and stopped.")
   :facts [manifest-waits]
   :advice ["This is a bug in breto; report it to metio/breto with the command you ran."]})

(defmethod explain :token-command [{:keys [command exit stderr error empty timed-out]} _]
  {:summary "The :token-command that provides the GitHub token failed, so no GitHub API request was made."
   :facts (cond-> [(str "Command: " (str/join " " command))]
            exit (conj (str "Exit code: " exit))
            (not (str/blank? stderr)) (conj (str "It reported: " stderr))
            error (conj (str "It could not start: " error))
            empty (conj "It printed nothing.")
            timed-out (conj (str "It was stopped after " timed-out " seconds without finishing.")))
   :advice [(str "Run " (str/join " " command) " yourself; it must print the token on its first line and exit with 0.")
            "Under systemd the command runs without your interactive session; a password manager may need its agent or an unlocked store."
            "Remove :token-command to fall back to 60 unauthenticated requests an hour."]})

(defmethod explain :asset-missing [{:keys [asset tag version repo assets]} probes]
  (missing-asset {:asset asset :tag tag :version version :repo repo :names assets
                  :fact (str "The release lists " (count assets) " assets, none named " asset)}
                 probes))

(defmethod explain :unverifiable [{:keys [package version asset tag assets]} _]
  (let [sums (filter #(re-find checksum-like %) assets)]
    {:summary (str "Nothing can verify " asset " of " package " " version ", so breto update refuses to install it.")
     :facts (cond-> ["GitHub records no digest for it, and the definition names no :checksum."]
              (seq sums) (conj (str "Checksum-like assets in " tag ": " (str/join ", " sums))))
     :advice (unverified-advice sums tag version)}))

(defmethod explain :json-path [{:keys [url path found keys]} _]
  {:summary (str "The JSON document at " url " has no version at " (pr-str path) ".")
   :facts [(str "The path exists as far as " (pr-str found))
           (str "Keys there: " (if (seq keys) (str/join ", " keys) "none"))]
   :advice ["Fix :version under :source to the path of the version in the document."
            (str "Inspect the document with: curl --silent '" url "' | jq .")]})

(defmethod explain :no-lockfile [{:keys [path]} _]
  {:summary (if path (str "--locked found no lock file at " path ".") "--locked needs a lock file, and the config names none.")
   :facts []
   :advice ["Set :lockfile in the config to the file's path."
            "breto writes it after every install, update, use, gc and uninstall; run one without --locked to create it."]})

(defmethod explain :not-locked [{:keys [package path]} _]
  {:summary (str package " has no entry in the lock file " path ".")
   :facts []
   :advice [(str "breto update " package " without --locked installs its latest release and adds it to the lock file.")
            "Then commit the lock file so other machines install the same version."]})

(defmethod explain :checksum-ambiguous [{:keys [asset url entries pattern checksum-url]} _]
  (if pattern
    {:summary (str "The checksum pattern for " asset " matches more than once.")
     :facts [(str "Checked " checksum-url) (str "Pattern: " pattern) (str "Matches: " (str/join ", " entries))]
     :advice ["Make the :match of :checksum single out the entry of this asset, for example with {asset} in it."]}
    {:summary (str "The checksum file lists " asset " under several paths with different hashes.")
     :facts [(str "Entries: " (str/join ", " entries)) (str "Download: " url)]
     :advice ["Set :url so that its path ends with the entry for this platform, or point :checksum at a per-platform file."]}))

(defmethod explain :invalid-project [{:keys [file problems]} _]
  {:summary (str "The project file " file " is not valid.")
   :facts (vec problems)
   :advice ["Fix the file: it holds a map with :packages [\"PKG\" \"PKG@VERSION\" \"@GROUP\"], :env {\"NAME\" \"value\"}, :commands {\"name\" {:run [...] :depends [...]}}, :profiles, :menu and :on-enter."]})

(defmethod explain :no-project [{:keys [dir]} _]
  {:summary (str "There is no .breto.edn or .breto.local.edn in " dir " or above it, up to the home directory"
                 " and through directories of your own that nobody else may write.")
   :facts []
   :advice ["Run the command in a project, or pass --dir with the project directory."
            "Create a .breto.edn there with {:packages [\"PKG@VERSION\"]} to start one, and a .breto.local.edn, ignored by git, for settings of this machine only."]})

(defmethod explain :unknown-command [{:keys [command known]} _]
  {:summary (if command
              (str "The project defines no command " command ".")
              "The project defines no :commands.")
   :facts (cond-> [] (seq known) (conj (str "Its commands: " (str/join ", " known))))
   :advice ["Run breto run without a command to choose one, or add it to :commands of .breto.edn, .breto.local.edn or a group the project names."]})

(defmethod explain :not-allowed [{:keys [dir]} _]
  {:summary (str "The project files of " dir " are not allowed as they are now, so breto does not act on them.")
   :facts []
   :advice [(str "Review .breto.edn, .breto.local.edn and the group files of " dir ", then run breto allow --dir " dir ".")]})

(defmethod explain :untrusted-project-file [{:keys [file reason]} _]
  {:summary (str file " could be changed by somebody else (" (name reason) "), so breto does not read it.")
   :facts []
   :advice [(str "Make it and its directory yours and writable only by you, for example chmod go-w " file ".")]})

(defmethod explain :env-missing [{:keys [missing project]} _]
  {:summary (str project " needs versions that are not installed: " (str/join ", " missing) ".")
   :facts []
   :advice [(str "Run eval \"$(breto env)\" in " project " to install them and switch to the project.")]})

(defmethod explain :env-conflict [{:keys [variable packages]} _]
  {:summary (str (str/join " and " packages) " all set " variable ", and a shell holds only one value of it.")
   :facts []
   :advice [(str "Keep one of " (str/join ", " packages) " in the project, or set " variable " in its :env, which wins over packages and groups.")]})

(defmethod explain :profile-conflict [{:keys [variable selected]} _]
  {:summary (str (str/join " and " selected) " all set " variable ", and a shell holds only one value of it.")
   :facts []
   :advice [(str "Select only one of them with breto profile, or move " variable " into a profile of its own.")]})

(defmethod explain :secret-unavailable [{:keys [variable]} _]
  {:summary (str "breto run could not fetch the secret of " variable ", so it started no command that needs it.")
   :facts []
   :advice [(str "Check the secret spec of " variable " in the :env of the project, its groups, its selected profiles or the command:"
                 " a :command must exit 0 within 60 seconds and print the secret on its first line,"
                 " an :env variable must be set, a :file or :credential must exist and hold it.")
            "Run the :command by hand to see what it reports on stderr, which breto passes through."]})

(defmethod explain :unknown-profile [{:keys [profile option known]} _]
  {:summary (cond option (str "The profile " profile " has no option " option ".")
                  profile (str "There is no profile " profile ".")
                  :else "Neither the project nor the configuration defines :profiles.")
   :facts (cond-> [] (seq known) (conj (str (if option "Its options: " "The profiles: ") (str/join ", " known))))
   :advice ["Define it under :profiles {\"PROFILE\" {\"OPTION\" {:env {\"NAME\" \"value\"}}}} in the configuration, .breto.edn or .breto.local.edn."]})

(defmethod explain :invalid-profiles [{:keys [file problems]} _]
  {:summary (str "The :profiles of " file " are not valid.")
   :facts (vec problems)
   :advice ["Fix them: :profiles maps each profile to its options, each a map with :env {\"NAME\" \"value\"} and optionally :description and :confirm."]})

(defmethod explain :invalid-selection [{:keys [file]} _]
  {:summary (str file " holds no selection of profiles.")
   :facts []
   :advice ["Run breto profile --clear to start over, then select the options again."]})

(defmethod explain :unknown-hash-kind [{:keys [package kind]} _]
  {:summary (str "This breto cannot verify the lock entry of " package "; a newer breto wrote it.")
   :facts [(str "The entry holds a hash of the kind " (pr-str kind) ".")]
   :advice ["Run breto update breto, then run this command again."]})

(defmethod explain :takeover-failed [{:keys [version program previous exit error command]} _]
  {:summary (str "breto " version " was installed, and it " (if error "did not start" "ended before it took over")
                 ", so the rest of breto " command " did not run.")
   :facts (cond-> []
            program (conj (str "Program: " program))
            true (conj (if error (str "Error: " error) (str "Exit code: " exit))))
   ;; the breto on PATH is the one that does not work
   :advice [(str "Go back to the version that ran until now with " (or (:file previous) "its program in the store")
                 " use breto " (:version previous) ", then run breto " command " again.")]})

(defmethod explain :store-busy [{:keys [pid]} _]
  {:summary (str "A version of this project has to be installed, and another breto run (process " pid ") holds the store.")
   :facts []
   :advice ["Enter the project again once that run finished, or run breto env without --no-wait to wait for it."]})

(defmethod explain :lockfile-format [{:keys [path error]} _]
  {:summary (str "The lock file " path " cannot be read.")
   :facts (cond-> [] error (conj error))
   :advice ["It must hold one EDN map of package names to {:version … :sha256 …}, after optional ; comment lines."
            "Restore it from version control; breto rewrites it after the next change to the store."]})

(defmethod explain :signature-tool [{:keys [cosign error package missing bin-dir]} _]
  (if missing
    {:summary (str "The definition of " package " requires a sigstore signature, and no cosign is installed to check it.")
     :facts [(str "breto looked for " cosign (when bin-dir (str " in " bin-dir)) " and on PATH.")]
     :advice ["Add \"cosign\" to :packages; breto update installs it before the signed packages, checked by its checksum."
              "Or install cosign from the system package manager, or set :cosign in the config to its path."]}
    {:summary (str "The definition of " package " requires a sigstore signature, and " cosign " could not run to check it.")
     :facts [(str "Error: " error)]
     :advice [(str "Run " cosign " version yourself to see why it does not start.")
              "Set :cosign in the config to a cosign that works, or remove it to use the one breto installs."]}))

(defmethod explain :bundle-missing [{:keys [package version bundle assets]} _]
  {:summary (str "Release " version " of " package " has no signature bundle named " bundle ".")
   :facts (cond-> [] (seq assets) (conj (str "Signature-like assets in the release: "
                                             (str/join ", " (or (seq (filter #(re-find #"(?i)sig|bundle|\.pem$" %) assets)) ["none"])))))
   :advice ["Correct :bundle in the definition if upstream renamed it."
            "If upstream stopped signing, or started later, scope :signature with a :history entry."]})

(defn- explain-sigstore-invalid [signed bundle-url identity issuer repository stderr]
  {:summary (str "The sigstore signature of " signed " does not verify.")
   :facts (cond-> [(str "Bundle: " bundle-url) (str "Expected signer: " identity " via " issuer)]
            repository (conj (str "Expected workflow repository: " repository))
            (not (str/blank? stderr)) (conj (str "cosign: " stderr)))
   :advice (into (cond-> []
                   repository (conj "A signature by the expected workflow but run from another repository means some other repository that calls the shared workflow signed it: do not install it."))
                 ["If cosign names another signer, upstream changed its release workflow; compare with the project's documentation before changing :identity."
                  "A signature that verifies for nobody means the download or the bundle was altered: do not install it."
                  "Do not bypass this with --no-verify unless upstream confirms the change."])})

(defmethod explain :signature-invalid [{:keys [signed bundle-url identity issuer repository stderr fingerprint reasons wrong-key]} _]
  (if fingerprint
    {:summary (str "The OpenPGP signature of " signed " does not verify against the pinned key " fingerprint ".")
     :facts (cond-> (mapv #(str "Reason: " %) reasons)
              bundle-url (conj (str "Signature: " bundle-url)))
     :advice (cond-> []
               wrong-key (conj "A signature by another key means upstream changed its signing key, or somebody else signed: confirm a new key from upstream's own announcement before changing :fingerprint and :key.")
               true (into ["A signature that does not match means the download or the signature was altered, or the mirror serves a broken copy: do not install it; try again later or another mirror."
                           "Do not bypass this with --no-verify unless upstream confirms the change."]))}
    (explain-sigstore-invalid signed bundle-url identity issuer repository stderr)))

(defmethod explain :unsafe-name [{:keys [kind value]} _]
  {:summary (str "The " (name kind) " " (pr-str value) " cannot name a directory in the store.")
   :facts ["Names and versions must be one path segment: not empty, no slash or control character, no leading dot or surrounding space."]
   :advice (if (= :version kind)
             ["Check the version the source reports, e.g. with breto info PKG and the :source URL; adjust :tag-prefix or the :json :version path."]
             ["Name the package as breto list shows it."])})

(defmethod explain :usage [_ _]
  {:summary "The command line is incomplete."
   :facts []
   :advice ["breto help lists every command with its arguments."]})

(defmethod explain :not-a-registry [{:keys [dir]} _]
  {:summary (str "breto lock found groups in " dir ", and the configuration does not read that directory as a registry.")
   :facts ["lock only locks the groups breto loaded from a directory under :registries or :extra-registries; writing the file now would drop every entry."
           "A published registry such as {:github \"OWNER/REPO\"} is read from its installed release, not from a clone of the repository."]
   :advice [(str "Name the directory as a registry, e.g. in a config passed with --config or BRETO_CONFIG: {:extra-registries [\"" dir "\"]}")]})

(defmethod explain :no-previous [{:keys [package active installed]} _]
  {:summary (str "No installed version of " package " is older than the active " (or active "one") ".")
   :facts [(str "Installed versions: " (if (seq installed) (str/join ", " installed) "none"))]
   :advice [(str "breto install " package "@VERSION installs an older release, which then becomes active.")
            "breto gc keeps only :keep versions; raise :keep to keep more to roll back to."]})

(defmethod explain :test-failed [{:keys [package version args command exit timed-out start-error expect output]} _]
  {:summary (str "A test in the definition of " package " failed against version " version ".")
   :facts (cond-> [(str "It ran " (str/join " " command)
                        (cond start-error (str ", which could not start: " start-error)
                              timed-out ", which was stopped at its timeout"
                              (and exit (not= 0 exit)) (str ", which exited with " exit)
                              expect (str ", which did not print " (pr-str expect))
                              :else ""))]
            (not (str/blank? output)) (conj (str "Its output ends with: " (let [o (str/trim output)] (subs o (max 0 (- (count o) 400)))))))
   :advice [(str "Run " (str/join " " args) " with version " version " installed to see the whole output.")
            "If the release is broken, list the version under :skip; if the test asks for something this platform lacks, give the platform entry :tests of its own."]})

(def ^:private toolchains
  "The package that provides the program a source installs with."
  {:uv-missing ["uv" "uv"] :go-missing ["go" "go"] :cargo-missing ["rustup" "rustup"]
   :npm-missing ["npm" "node"] :ghcup-missing ["ghcup" "ghcup"] :coursier-missing ["coursier" "coursier"]})

(doseq [[problem [program provider]] toolchains]
  (defmethod explain problem [{:keys [package]} _]
    {:summary (str package " is built from its source with " program ", which is not installed.")
     :facts []
     :advice [(str "breto install " provider " installs it; add " provider " to :packages to keep it.")]}))

(defmethod explain :perl-missing [{:keys [package]} _]
  {:summary (str package " is installed by TeX Live's installer, which runs on the perl of relocatable-perl, and that is not installed.")
   :facts []
   :advice ["breto install relocatable-perl installs it; add relocatable-perl to :packages to keep it."]})

(defmethod explain :texlive-failed [{:keys [package output]} _]
  {:summary (str "TeX Live's installer failed to install " package " from the repository breto assembled out of verified downloads.")
   :facts (cond-> [] (not (str/blank? output)) (conj (str "Its output ends with: " (let [o (str/trim output)] (subs o (max 0 (- (count o) 400)))))))
   :advice ["install-tl needs tar on PATH, and on Linux the C library its binaries were built for."
            "Rerun with --debug for the whole output; the installer's log is install-tl.log in the work directory."]})

(defmethod explain :texlive-release [{:keys [package year releases frozen?]} _]
  {:summary (str "The mirror served a signed TeX Live package database for " package " that is not the frozen database of " year ".")
   :facts [(str "Its 00texlive.config names " (if (seq releases) (str/join ", " (map #(str "release/" %) releases)) "no release")
                (if frozen? " and frozen/1." " and not frozen/1."))]
   :advice ["TeX Live signs every year's database with one key, so the mirror served another year's database or a mid-year snapshot."
            "Use a mirror that keeps systems/texlive/YEAR/tlnet-final of the year, or report the mirror."]})

(defmethod explain :texlive-selection [{:keys [package missing invalid]} _]
  {:summary (str "The scheme or collections the definition of " package " selects do not match TeX Live's package database.")
   :facts (cond-> []
            (seq missing) (conj (str "Not in the database: " (str/join ", " missing)))
            (seq invalid) (conj (str "Names breto refuses as file names: " (str/join ", " invalid))))
   :advice ["Correct :scheme or :collections; tlmgr info --list collections of that year names them."]})

(defmethod explain :npm-addon-mismatch [{:keys [package addon expected actual]} _]
  {:summary (if actual
              (str package " pins the prebuilt addon of " addon " " expected ", and npm resolved " addon " " actual ".")
              (str package " pins the prebuilt addon of " addon " " expected ", and npm installed no " addon "."))
   :facts []
   :advice [(str "A release of " package " that moved " addon " needs the addon pin of its definition moved too: its :version and the SHA-256 of each target.")
            "Until the definition follows, install the version of the package the pin was made for."]})

(defmethod explain :npm-addon-unsupported [{:keys [package addon target supported]} _]
  {:summary (str "The definition of " package " pins no prebuilt addon of " addon " for " target ", the platform and ABI of the node it was installed with.")
   :facts [(str "Pinned targets: " (str/join ", " supported))]
   :advice [(str "Add the SHA-256 of the asset for " target " to the pin, if upstream publishes one.")
            "A node of another major version has another ABI; one the pin covers works."]})

(defmethod explain :npm-addon-failed [{:keys [package addon output]} _]
  {:summary (str "node could not place the prebuilt addon of " addon " for " package ".")
   :facts (cond-> [] (not (str/blank? output)) (conj (str "Its output ends with: " (let [o (str/trim output)] (subs o (max 0 (- (count o) 400)))))))
   :advice ["An addon built for another platform, C library or node ABI does not load; check the asset the pin names."
            "Rerun with --debug for the whole output."]})

(defmethod explain :env-unwritable [{:keys [project env]} _]
  {:summary (str "breto could not link the environment of " project " in " env ".")
   :facts []
   :advice ["Another program may have changed that directory meanwhile; run the command again."
            (str "If it fails again, check that " env " and the directories above it are yours and writable, and rerun with --debug.")]})

(defmethod explain :script-mode [{:keys [file]} _]
  {:summary (str "breto could not make " file " executable.")
   :facts []
   :advice ["Run umask 022 in this shell, then the command again."
            (str "Or make the directories above " file " yours and writable only by you; breto then sets the mode itself, whatever the umask.")
            "If the file system keeps other permissions than asked for, set :env-dir to a directory on another one."]})

(defn- output-tail
  "The last 400 characters of `output`, as a fact, or nil when it is blank."
  [output]
  (when-not (str/blank? output)
    (str "Its output ends with: " (let [o (str/trim output)] (subs o (max 0 (- (count o) 400)))))))

(def ^:private build-tools
  "The program each build problem names, and what it builds from."
  {:go-failed "go" :cargo-failed "cargo" :npm-failed "npm" :uv-failed "uv"
   :ghcup-failed "ghcup" :coursier-failed "coursier"})

(doseq [[problem program] build-tools]
  (defmethod explain problem [{:keys [package command output]} _]
    {:summary (str program " failed to build " (or package "the package") " from its source.")
     :facts (cond-> []
              (seq command) (conj (str "It ran " (str/join " " command) "."))
              (output-tail output) (conj (output-tail output)))
     :advice ["Rerun with --debug for the whole output."
              "If this release does not build, list its version under :skip or install a version that does."]}))

(defmethod explain :modules-moved [{:keys [package problems]} _]
  {:summary (str "The go modules of " (or package "the package") " do not match what the release pins.")
   :facts (mapv str problems)
   :advice ["A release whose go.mod or go.sum disagrees with its modules does not build reproducibly; list its version under :skip or install another one."]})

(defmethod explain :asset-name [{:keys [package asset]} _]
  {:summary (str "The asset name breto built for " package ", " (pr-str asset) ", is no file name.")
   :facts ["An asset name is one file name: not blank, without / or \\, and neither . nor .."]
   :advice ["Check the :asset pattern and the :vars it uses; a :vars value read from an upstream document may hold a path or be empty."]})

(defmethod explain :timed-out [{:keys [program timeout]} _]
  {:summary (str program " ran longer than " timeout " seconds and was stopped.")
   :facts []
   :advice ["A slow network or a hung program stops it; run the command again."
            "Rerun with --debug to see what it was doing."]})

(defmethod explain :cannot-start [{:keys [program error]} _]
  {:summary (str program " could not start.")
   :facts (cond-> [] error (conj error))
   :advice [(str "Check that " program " is installed and on PATH; breto install puts a package's programs on PATH.")]})

(defmethod explain :command-cannot-start [{:keys [command dir program error]} _]
  {:summary (str "The command " command " could not start.")
   :facts (cond-> [(str "It runs " program " in " dir ".")] error (conj error))
   :advice [(str "Check that " program " is on PATH or in the project, and executable.")
            (str "Check that :dir of " command " in the project file names a directory that exists.")]})

(defmethod explain :output-too-large [{:keys [program limit]} _]
  {:summary (str program " printed more output than breto reads.")
   :facts (cond-> [] limit (conj (str "breto reads at most " limit " bytes of a program's output.")))
   :advice ["Rerun with --debug to see which command it was."]})

(defmethod explain :default [_ _]
  {:summary "breto failed in a way it has no explanation for."
   :facts []
   :advice ["Rerun with --debug for every request and the full stack trace."
            "Please report it with that output."]})

(defn diagnose
  "The explanation for a failure, for `ex-info` data or any exception."
  [e probes]
  (let [data (if (instance? clojure.lang.ExceptionInfo e) (ex-data e) {})
        explanation (try (explain data probes)
                         (catch Exception _ (explain {} probes)))
        file (fs-failure/find-in e)]
    (assoc (cond-> explanation
             (and file (nil? (:breto/problem data)) (not (identical? file e)))
             (update :facts conj (str "A file operation failed on " (fs-failure/describe file))))
           :message (or (fs-failure/describe e) (ex-message e))
           :problem (:breto/problem data)
           :stage (:stage data))))
