;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.draft
  "Drafts a package definition from the latest GitHub release of an
  upstream: the asset of each platform, the command inside each archive, the
  tag prefix, the license, what can verify a download and a version test.
  Every function here is pure over the API responses and the archive
  listings that `breto.commands/draft` collects. Whatever cannot be decided
  from them comes back as a TODO the draft prints, never as a guess."
  (:require [breto.package :as package]
            [clojure.string :as str]))

(def platforms
  "The platforms a draft looks for, in the order definitions list them."
  ["linux-x86_64" "linux-aarch64" "darwin-x86_64" "darwin-aarch64"])

(defn- tokens
  "A pattern matching any of `alternatives` as a whole token of a
  lower-case asset name, between non-alphanumeric characters."
  [& alternatives]
  (re-pattern (str "(?<![a-z0-9])(?:" (str/join "|" alternatives) ")(?![a-z0-9])")))

(def ^:private os-tokens
  {:linux (tokens "linux")
   :darwin (tokens "darwin" "macos" "osx" "mac" "apple")
   :windows (tokens "windows" "win" "win32" "win64" "mingw\\w*" "msvc")})

(def ^:private arch-tokens
  {:x86_64 (tokens "x86[_-]64" "amd64" "x64")
   :aarch64 (tokens "aarch64" "arm64")
   :universal (tokens "universal2?")})

(def ^:private musl (tokens "musl\\w*"))

(def ^:private skipped-suffixes
  "Assets that are no program for a platform: checksums, signatures,
  certificates, bills of materials, documents and installers."
  [".sha256" ".sha256sum" ".sha512" ".sha512sum" ".sha1" ".md5" ".b3" ".asc" ".sig" ".gpg" ".pem"
   ".cert" ".crt" ".pub" ".sigstore" ".sigstore.json" ".bundle" ".jsonl" ".json" ".txt" ".pdf"
   ".deb" ".rpm" ".apk" ".msi" ".exe" ".dmg" ".pkg" ".appimage" ".snap" ".flatpak" ".vsix" ".sh"
   ".yaml" ".yml" ".html" ".md"])

(def ^:private skipped-names
  (tokens "sbom" "checksums?" "sha256sums?" "sha512sums?" "src" "source" "sources"))

(defn- program?
  "Whether the asset `name` can be the program of some platform."
  [name]
  (let [lower (str/lower-case name)]
    (not (or (some #(str/ends-with? lower %) skipped-suffixes)
             (re-find skipped-names lower)))))

(defn split-tag
  "[prefix version] of a release tag: the version starts at its first
  digit, and what comes before it is the definition's :tag-prefix. Nil for
  a tag without a digit."
  [tag]
  (when-let [[_ prefix version] (re-matches #"(\D*)(\d.*)" (str tag))]
    [prefix version]))

(defn templated
  "`s` with the release's `tag` written as {tag} and its `version` as
  {version}, so a definition names the assets of every later release. A
  version is only replaced where no digit or dot continues it, so 1.2 does
  not match inside 1.20."
  [s tag version]
  (let [quoted #(str "(?<![0-9.])" (java.util.regex.Pattern/quote %) "(?![0-9])")
        s (if (and tag (not= tag version) (str/includes? s tag)) (str/replace s tag "{tag}") s)]
    (if (str/blank? version) s (str/replace s (re-pattern (quoted version)) "{version}"))))

(defn- strip-archive-suffix [lower]
  (str/replace lower #"\.(tar\.(gz|xz|bz2|zst)|tgz|txz|tbz2|tzst|tar|zip|gz|bz2|zst|xz)$" ""))

(def ^:private noise
  "What an asset name holds beside the name of the program: the platform,
  its C library and vendor, and separators."
  [(tokens "x86[_-]64" "amd64" "x64" "aarch64" "arm64" "universal2?")
   (tokens "linux" "darwin" "macos" "osx" "mac" "apple" "unknown" "pc" "static")
   (tokens "musl\\w*" "gnu\\w*")])

(defn residue
  "What the asset `name` says beside the platform, the version and the
  archive suffix, with separators as dashes: \"cosign\" for
  cosign-linux-amd64, \"cosign-pivkey-pkcs11key\" for
  cosign-linux-pivkey-pkcs11key-amd64. The asset whose residue is the
  package's own name is its plain build."
  [name tag version]
  (let [lower (strip-archive-suffix (str/lower-case name))
        lower (cond-> lower
                (seq tag) (str/replace (str/lower-case tag) " ")
                (seq version) (str/replace (str/lower-case version) " "))
        lower (reduce #(str/replace %1 %2 " ") lower noise)]
    (-> lower
        (str/replace #"(?<![a-z0-9])v(?![a-z0-9])" " ")
        (str/replace #"[-_.\s]+" "-")
        (str/replace #"^-+|-+$" ""))))

(defn- os-of [lower]
  (let [found (filter #(re-find (os-tokens %) lower) [:linux :darwin :windows])]
    (when (= 1 (count found)) (first found))))

(defn- archs-of
  "The architectures an asset name says it runs on: one of x86_64 and
  aarch64, both for a universal macOS build, or nil."
  [lower os]
  (let [x86 (re-find (arch-tokens :x86_64) lower)
        arm (re-find (arch-tokens :aarch64) lower)]
    (cond
      (and x86 (not arm)) #{"x86_64"}
      (and arm (not x86)) #{"aarch64"}
      (and (= :darwin os) (re-find (arch-tokens :universal) lower)) #{"x86_64" "aarch64"})))

(def ^:private format-rank
  "Tar archives first: breto unpacks zip entries as plain files, so a link
  in a zip does not survive. A bare binary needs no unpacking at all."
  {:tar 0 :raw 1 :zip 2 :gz 3 :bz2 3 :zst 3})

(defn- candidate
  "The facts about one asset that decide whether it is the build of a
  platform, or nil when it is no program."
  [{:keys [name size digest]} {:keys [tag version package]}]
  (when (program? name)
    (let [lower (str/lower-case name)
          os (os-of lower)
          archs (archs-of lower os)
          rest-name (residue name tag version)]
      {:name name :size size :digest digest :os os :archs archs
       :plain? (contains? #{package ""} rest-name)
       :universal? (= 2 (count archs))
       :musl? (boolean (re-find musl lower))
       :format (package/archive-type lower)})))

(defn- rank
  "The order of preference among the builds of one platform: the plain
  build before a variant, an arch-specific build before a universal one,
  musl (statically linked) before glibc on linux, then by `format-rank`."
  [os {:keys [plain? universal? musl? format]}]
  [(if plain? 0 1) (if universal? 1 0) (if (and (= :linux os) (not musl?)) 1 0) (format-rank format 4)])

(defn choose
  "The asset of `platform` among `assets`, the release's assets as the API
  lists them: {:asset name ...} when one build is preferred over the others,
  {:ambiguous [names]} when several tie for the best, and {:missing true
  :near [names]} when none names the platform, with the assets that name
  its operating system but no architecture."
  [assets platform release]
  (let [[os arch] (str/split platform #"-" 2)
        os (keyword os)
        all (keep #(candidate % release) assets)
        fitting (filter #(and (= os (:os %)) (contains? (:archs %) arch)) all)]
    (if (empty? fitting)
      {:missing true :near (vec (sort (map :name (filter #(and (= os (:os %)) (nil? (:archs %))) all))))}
      (let [best (first (sort-by #(rank os %) fitting))
            tied (filter #(= (rank os %) (rank os best)) fitting)]
        (if (next tied)
          {:ambiguous (vec (sort (map :name tied)))}
          (assoc best :asset (:name best)))))))

(defn chosen-assets
  "The assets of `release` that `draft` takes for some platform, each once,
  as the API lists them: what inspecting the archives has to look at."
  [release package]
  (let [tag (:tag_name release)
        ctx {:tag tag :version (second (split-tag tag)) :package package}
        names (distinct (keep #(:asset (choose (:assets release) % ctx)) platforms))
        by-name (into {} (map (juxt :name identity)) (:assets release))]
    (mapv by-name names)))

(def ^:private per-asset-checksums
  "Checksum files beside an asset, by suffix, in the order a draft takes them."
  [".sha256" ".sha256sum" ".sha512" ".sha512sum"])

(def ^:private release-checksum
  #"(?i)^(?:.*[-_.])?(?:sha256sums?|sha512sums?|sha256sum|checksums?)(?:\.txt)?$")

(defn- all-have [names chosen suffix]
  (and (seq chosen) (every? #(names (str % suffix)) chosen)))

(defn verification
  "What can verify the `chosen` asset names among `assets`: {:methods [...]}
  with the methods found, strongest first, or [:none]; the :checksum entry
  a definition takes, as a template; the :bundle a cosign signature is read
  from and what it signs (:of); and the :notes a reviewer must act on."
  [assets chosen {:keys [tag version]}]
  (let [names (set (map :name assets))
        digests (into {} (map (juxt :name :digest)) assets)
        per-asset (some #(when (all-have names chosen %) %) per-asset-checksums)
        release-wide (first (sort (filter #(re-matches release-checksum %) names)))
        checksum-file (when-not per-asset release-wide)
        bundle-suffix (some #(when (all-have names chosen %) %) [".sigstore.json" ".sigstore" ".bundle"])
        checksum-bundle (when (and checksum-file (not bundle-suffix))
                          (some #(when (names (str checksum-file %)) %) [".sigstore.json" ".sigstore" ".bundle"]))
        cosign-signature? (and (not bundle-suffix) (not checksum-bundle)
                               (all-have names chosen ".sig")
                               (some #(all-have names chosen %) [".pem" ".cert" ".crt"]))
        gpg? (or (some #(all-have names chosen %) [".asc" ".gpg"])
                 (and (all-have names chosen ".sig") (not cosign-signature?))
                 (and checksum-file (some #(names (str checksum-file %)) [".asc" ".sig" ".gpg"])))
        digest? (and (seq chosen) (every? #(str/starts-with? (str (digests %)) "sha256:") chosen))
        methods (cond-> []
                  (or bundle-suffix checksum-bundle) (conj :cosign-bundle)
                  cosign-signature? (conj :cosign-signature)
                  gpg? (conj :gpg)
                  (or per-asset checksum-file) (conj :checksum)
                  digest? (conj :github-digest))]
    (cond-> {:methods (if (seq methods) methods [:none]) :notes []}
      per-asset (assoc :checksum (str "{asset}" per-asset))
      checksum-file (assoc :checksum (templated checksum-file tag version))
      bundle-suffix (assoc :bundle (str "{asset}" bundle-suffix) :of :asset)
      checksum-bundle (assoc :bundle (str (templated checksum-file tag version) checksum-bundle) :of :checksum)
      (or bundle-suffix checksum-bundle)
      (update :notes conj "a cosign bundle signs the release; fill in :identity and :issuer from the release workflow and uncomment :signature")
      cosign-signature?
      (update :notes conj "the release has cosign .sig and certificate files; breto verifies only sigstore bundles, so they are not used")
      gpg?
      (update :notes conj "the release has OpenPGP signatures; to check them, pin the signer's key as :signature {:openpgp {:fingerprint … :key …} :bundle …}, since the release listing does not name the key")
      (empty? methods)
      (update :notes conj "nothing can verify the downloads: no checksum file, no signature and no GitHub digest; breto refuses to install them unless the definition says :verify false"))))

(defn license
  "The upstream license as an SPDX id from the repository's API answer,
  with a note when GitHub could not identify it."
  [repo]
  (let [id (get-in repo [:license :spdx_id])]
    (cond
      (nil? (:license repo)) {:spdx nil :note "GitHub detected no license file"}
      (or (nil? id) (= "NOASSERTION" id))
      {:spdx nil :note (str "GitHub could not map the license to an SPDX id (NOASSERTION"
                            (when-let [n (get-in repo [:license :name])] (str ", " n)) ")")}
      :else {:spdx id})))

(defn binary-in
  "The command in an unpacked archive, from the relative paths of its
  executable regular files: the one named like the package, else the only
  executable. {:path p}, {:ambiguous [paths]} or {:none true}."
  [executables package]
  (let [named (filter #(= package (last (str/split % #"/"))) executables)]
    (cond
      (= 1 (count named)) {:path (first named)}
      (next named) {:ambiguous (vec (sort named))}
      (= 1 (count executables)) {:path (first executables)}
      (seq executables) {:ambiguous (vec (sort executables))}
      :else {:none true})))

(defn existing
  "The first definition among `definitions`, each {:name :source :file},
  that a draft of `package` from `repo` would duplicate: one of that name,
  or one whose :source names the same GitHub repository."
  [definitions package repo]
  (let [same-repo? #(and (string? %) (= (str/lower-case %) (str/lower-case repo)))]
    (or (some #(when (= package (:name %)) (assoc % :by :name)) definitions)
        (some #(when (same-repo? (get-in % [:source :github])) (assoc % :by :source)) definitions))))

(defn package-name
  "The name a draft gives the package of `repo`: the repository's name, in
  lower case."
  [repo]
  (str/lower-case (last (str/split repo #"/"))))

(defn- bins-of
  "The :bins of one platform from what inspecting its archive found, and
  the TODO when it found nothing usable."
  [{:keys [format asset]} listing package tag version]
  (when (#{:tar :zip} format)
    (let [found (when (:executables listing) (binary-in (:executables listing) package))]
      (cond
        (:path found)
        (let [path (:path found)
              link (last (str/split path #"/"))]
          (cond-> {:inspected path}
            (not= path package) (assoc :bins {link (templated path tag version)})))

        (:ambiguous found)
        {:todo (str "pick the command among " (str/join ", " (:ambiguous found)) " in " asset " and add it to :bins")}

        (:none found)
        {:todo (str asset " holds no executable file")}

        :else
        {:todo (str "the path of " package " inside " asset " was not inspected"
                    (when-let [why (:skipped listing)] (str " (" why ")"))
                    "; add :bins unless it is " package " at the top")}))))

(defn draft
  "The draft of `package` from `repo` and `release`, the API answers for
  the repository and its latest release, with `listings`, by asset name,
  the {:executables [...]} of each archive collected so far, or the
  {:skipped reason} it was not inspected for. Returns the definition as
  ordered [key value] pairs under :entries, per platform the chosen asset
  and its TODO, the license, the verification and the header TODOs."
  [{:keys [repo-name repo release package listings]}]
  (let [tag (:tag_name release)
        [prefix version] (split-tag tag)
        ctx {:tag tag :version version :package package}
        assets (:assets release)
        choices (into {} (for [p platforms] [p (choose assets p ctx)]))
        chosen (into {} (filter (comp :asset val)) choices)
        verified (verification assets (distinct (map (comp :asset val) chosen)) ctx)
        per-platform (into {} (for [[p c] chosen]
                                [p (merge {:asset (templated (:asset c) tag version)}
                                          (bins-of c (get listings (:asset c)) package tag version))]))
        all-bins (distinct (keep :bins (vals per-platform)))
        shared-bins (when (and (= 1 (count all-bins)) (every? :bins (vals per-platform))) (first all-bins))
        link (or (some-> (first all-bins) keys first) package)
        lic (license repo)
        description (some-> (:description repo) str/trim not-empty (str/replace #"\.$" ""))
        header-todos (cond-> []
                       (nil? version) (conj (str "the tag " tag " holds no version; set :tag-prefix by hand"))
                       (nil? description) (conj "GitHub has no description of the repository; write a :description")
                       (:note lic) (conj (str "license: " (:note lic) "; read the repository's license file"))
                       true (into (:notes verified))
                       (:archived repo) (conj "GitHub marks the repository as archived; it may get no more releases")
                       (:prerelease release) (conj (str "the latest release " tag " is marked as a pre-release")))
        missing (for [p platforms
                      :let [c (choices p)]
                      :when (not (:asset c))]
                  (if (:ambiguous c)
                    (str p ": several assets fit equally well, " (str/join ", " (:ambiguous c)) "; pick one and add the platform")
                    (str p ": no asset names this platform"
                         (when (seq (:near c)) (str "; these name the operating system but no architecture: " (str/join ", " (:near c))))
                         "; add the platform by hand if it has a build")))]
    {:package package
     :repo repo-name
     :tag tag
     :version version
     :license (:spdx lic)
     :verification (:methods verified)
     :signature (when (:bundle verified) {:bundle (:bundle verified) :of (:of verified)})
     :todos (vec (concat header-todos missing))
     :inspected (vec (for [p platforms :let [path (:inspected (per-platform p))] :when path] [p path]))
     :platform-todos (into {} (keep (fn [[p e]] (when (:todo e) [p (:todo e)]))) per-platform)
     :entries (cond-> []
                description (conj [:description description])
                true (conj [:source {:github repo-name}])
                (and prefix (not= "v" prefix)) (conj [:tag-prefix prefix])
                (:checksum verified) (conj [:checksum (:checksum verified)])
                shared-bins (conj [:bins shared-bins])
                true (conj [:tests [{:args [link "--version"] :expect "{version}"}]])
                (seq per-platform)
                (conj [:platforms (vec (for [p platforms
                                             :let [e (per-platform p)]
                                             :when e]
                                         [p (cond-> {:asset (:asset e)}
                                              (and (:bins e) (not shared-bins)) (assoc :bins (:bins e)))]))]))}))

(defn- edn
  "`x` as EDN the way definitions are written: without commas, map entries
  in the order given."
  [x]
  (cond
    (map? x) (str "{" (str/join " " (for [[k v] (if (sorted? x) x (sort-by (comp str key) x))] (str (edn k) " " (edn v)))) "}")
    (vector? x) (str "[" (str/join " " (map edn x)) "]")
    :else (pr-str x)))

(defn- entry-map
  "A platform entry with :asset first."
  [{:keys [asset bins]}]
  (str "{:asset " (pr-str asset) (when bins (str " :bins " (edn bins))) "}"))

(defn- close
  "The physical lines `lines` with the closing brace of the definition
  after the last one, before a comment it ends with."
  [lines]
  (let [last-line (peek lines)]
    (conj (pop lines)
          (if-let [at (str/index-of last-line " ;; TODO ")]
            (str (subs last-line 0 at) "}" (subs last-line at))
            (str last-line "}")))))

(defn render
  "The draft as the text of a definition file: the SPDX header metio's
  registry uses, comments with what was found and every TODO, and the
  definition. A cosign bundle is written commented out, since its signer
  identity is not in the release listing."
  [{:keys [repo tag license verification signature todos platform-todos entries inspected]}]
  (let [platform-lines (fn [pairs]
                         (vec (map-indexed (fn [i [p e]]
                                             (str (if (zero? i) " :platforms {" "             ") (pr-str p) " " (entry-map e)
                                                  (when (= i (dec (count pairs))) "}")
                                                  (when-let [t (platform-todos p)] (str " ;; TODO " t))))
                                           pairs)))
        signature-line (when signature
                         (str " ;; TODO :signature {:bundle " (pr-str (:bundle signature))
                              (when (= :checksum (:of signature)) " :of :checksum")
                              " :identity \"TODO\" :issuer \"TODO\"}"))
        lines (reduce (fn [lines [k v]]
                        (cond-> lines
                          (and (= :tests k) signature-line) (conj signature-line)
                          (= :platforms k) (into (platform-lines v))
                          (not= :platforms k) (conj (str " " (edn k) " " (edn v)))))
                      [] entries)
        lines (close (update lines 0 #(str "{" (subs % 1))))]
    ;; REUSE-IgnoreStart
    (str ";; SPDX-FileCopyrightText: The breto Authors\n"
         ";; SPDX-License-Identifier: 0BSD\n" ; REUSE-IgnoreEnd
         "\n"
         ";; Drafted by breto draft from " repo " " tag "; review it, then delete these comments.\n"
         ";; Upstream license: " (or license "unknown") "\n"
         ";; Verification found: " (str/join " " (map pr-str verification)) "\n"
         (when (seq inspected)
           (str ";; Command paths read from the unpacked archives of " (str/join ", " (map first inspected)) "\n"))
         (str/join (for [t todos] (str ";; TODO " t "\n")))
         "\n"
         (str/join "\n" lines)
         "\n")))
