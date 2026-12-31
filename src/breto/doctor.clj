;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.doctor
  "Checks of the environment, configuration and store, each with what to do
  when it fails."
  (:require [babashka.fs :as fs]
            [breto.document :as document]
            [breto.github :as github]
            [breto.groups :as groups]
            [breto.hooks :as hooks]
            [breto.install :as install]
            [breto.package :as package]
            [breto.registry :as registry]
            [breto.remote :as remote]
            [breto.report :as report]
            [breto.search :as search]
            [breto.share :as share]
            [breto.signature :as signature]
            [breto.store :as store]
            [clojure.string :as str]))

(defn- check [level title detail & advice]
  {:level level :title title :detail detail :advice (vec advice)})

(defn tools-check []
  (for [tool ["tar" "gzip" "xz" "bzip2" "zstd"]]
    (if (fs/which tool)
      (check :ok (str tool " is installed") (str (fs/which tool)))
      (check (if (= "tar" tool) :fail :warn) (str tool " is missing")
             (str "Archives that need " tool " cannot be unpacked.")
             (str "Install " tool " with the system package manager.")))))

(defn- writable-dir-check [label dir]
  (cond
    (not (fs/exists? dir))
    (check :warn (str label " does not exist yet") dir
           "breto creates it on the first install; nothing to do unless that fails.")

    (not (fs/writable? dir))
    (check :fail (str label " is not writable") dir
           (str "Fix its ownership or permissions, e.g. chown -R \"$USER\" " dir))

    :else (check :ok (str label " is writable") dir)))

(defn dirs-check [{:keys [store bin-dir]}]
  (let [path-dirs (set (map #(str (fs/normalize (fs/absolutize %)))
                            (str/split (or (System/getenv "PATH") "") #":")))]
    [(writable-dir-check "The store" store)
     (writable-dir-check "The bin directory" bin-dir)
     (if (contains? path-dirs (str (fs/normalize (fs/absolutize bin-dir))))
       (check :ok "The bin directory is on PATH" bin-dir)
       (check :warn "The bin directory is not on PATH" bin-dir
              (str "Add it to PATH in the shell profile: export PATH=\"" bin-dir ":$PATH\"")))]))

(defn load-check
  "The failure to load the definitions and groups, from its diagnosis."
  [{:keys [message summary facts advice]}]
  (apply check :fail "The definitions do not load, so the checks below see none" (str/join "; " (cons (or summary message) facts))
         advice))

(defn- defined?
  "Whether a registry defines `name`, also when its definition does not load."
  [registry name]
  (or (contains? registry name) (contains? (registry/broken registry) name)))

(defn broken-check
  "The definitions and groups that do not load, which every command leaves
  out."
  ([registry] (broken-check registry nil))
  ([registry groups]
   (if-let [broken (seq (concat (registry/broken registry) (groups/broken groups)))]
     (check :fail "Definitions do not load, so their packages and groups are left out" (str/join ", " (map key broken))
            (str "Each one: " (str/join "; " (map (comp ex-message val) broken)))
            "A registry can use a form only a newer breto reads; breto update breto installs it."
            "Otherwise fix the definition; breto info PKG shows the problem.")
     (check :ok "Every definition loads" nil))))

(defn config-check [config-path {:keys [registries packages] :as config} registry]
  (concat
   [(if (fs/exists? config-path)
      (check :ok "The configuration file exists" config-path)
      (check :warn "There is no configuration file" config-path
             "Without one, breto reads its default registry and has no package list; see the README for its keys."))]
   (for [dir registries]
     (cond
       (and (remote/remote? dir) (false? (:signature dir)) (remote/dir config dir))
       (check :warn "A published registry is not signed" (remote/label dir)
              "Its downloads are checked against its checksum file alone; :signature names the signer of a signed one.")
       (remote/remote? dir)
       (if-let [installed (remote/dir config dir)]
         (check :ok "A published registry is installed" (str (remote/label dir) " in " installed))
         (check :fail "A published registry is not installed" (remote/label dir)
                "Run breto update, which installs it first."))
       (fs/directory? dir)
       (check :ok "A registry directory exists" dir)
       :else
       (check :fail "A registry directory is missing" dir
              "Fix the path under :registries, or clone the registry there.")))
   (when-let [unknown (seq (remove (partial defined? registry) packages))]
     [(check :fail "Configured packages have no definition" (str/join ", " unknown)
             "Fix the names under :packages, or add definitions to a registry.")])))

(defn- dangling-links [dir]
  (if (fs/directory? dir)
    (->> (fs/list-dir dir)
         (filter fs/sym-link?)
         (remove fs/exists?)
         (map str))
    []))

(defn store-check [{:keys [store bin-dir] :as config} registry]
  (let [installed (store/installed-packages config)
        orphans (remove (partial defined? registry) installed)
        leftovers (for [name installed
                        entry (fs/list-dir (store/package-dir config name))
                        :when (re-find #"^\.(work|staging)-" (str (fs/file-name entry)))]
                    (str entry))
        dangling (filter #(str/starts-with? (str (fs/read-link %)) (str store))
                         (dangling-links bin-dir))]
    [(if (seq dangling)
       (check :fail "Links in the bin directory point at missing files" (str/join ", " dangling)
              "breto update reinstalls what the configuration lists; delete links for packages you no longer use.")
       (check :ok "Every link into the store resolves" bin-dir))
     (if (seq leftovers)
       (check :warn "Interrupted installs left work directories behind" (str/join ", " leftovers)
              "breto gc removes the ones no running install holds.")
       (check :ok "No interrupted installs" store))
     (if (seq orphans)
       (check :warn "The store holds packages no registry defines" (str/join ", " orphans)
              "These are usually renamed or dropped packages. Delete their directories once nothing links into them.")
       (check :ok "Every package in the store has a definition" store))]))

(defn revoked-check
  "A failure for each installed version that its definition revokes, with
  the reason, else one passing check."
  [config registry]
  (let [revoked (for [name (store/installed-packages config)
                      :let [pkg (get registry name)
                            active (store/current-version config name)]
                      {:keys [version]} (store/versions config name)
                      :let [reason (package/revocation pkg version)]
                      :when reason]
                  (check :fail (str name " " version " is installed and revoked" (when (= version active) ", and it is active"))
                         reason
                         "breto update or breto sync activates another installed version, or unlinks its commands when there is none."
                         (str "breto gc deletes it; remove " name "@" version " from :pins, groups, projects and the lock file.")))]
    (if (seq revoked)
      revoked
      [(check :ok "No installed version is revoked" (:store config))])))

(defn unverified-check
  "Configured packages whose definition installs some versions without
  verification, with the boundary below which it does."
  [{:keys [packages]} registry]
  (let [exempt (for [name packages
                     :let [pkg (get registry name)]
                     :when pkg
                     :let [scope (if (false? (:verify pkg))
                                   "every version"
                                   (some #(when (false? (get-in % [:package :verify]))
                                            (str "versions before " (:before %)))
                                         (:history pkg)))]
                     :when scope]
                 (str name " (" scope ")"))]
    (if (seq exempt)
      (check :warn "Some packages install without verification" (str/join ", " exempt)
             "Their upstreams publish neither GitHub digests nor checksums for these versions."
             "Remove :verify false from a definition once upstream publishes either.")
      (check :ok "Every configured package is verified" ""))))

(defn signature-check
  "Whether cosign can run when a configured package requires a sigstore
  signature; an OpenPGP signature needs no program.
  `which` resolves a command name to its path."
  [{:keys [packages] :as config} registry which]
  (let [signed (filter #(and (get-in registry [% :signature]) (not (get-in registry [% :signature :openpgp]))) packages)
        cosign (signature/locate config which)
        provider (first (filter #(some-> (get registry %) signature/provides-cosign?) packages))]
    (cond
      (empty? signed) (check :ok "No configured package requires a signature" "")
      cosign (check :ok (str "cosign checks the signatures of " (count signed) " packages") cosign)
      (and provider (nil? (:cosign config)))
      (check :warn "cosign is not installed yet" (str "Packages that require signatures: " (str/join ", " signed))
             (str "breto update installs " provider " first, checked by its checksum, and checks the other signatures with it."))
      :else (check :fail (str (or (:cosign config) "cosign") " is missing, but packages require signatures") (str/join ", " signed)
                   (if (:cosign config)
                     (str "Install cosign at " (:cosign config) ", or remove :cosign from the config to use the one breto installs.")
                     "Add \"cosign\" to :packages; breto installs it first and checks the other signatures with it.")))))

(defn finder-check
  "Which fuzzy finder breto install chooses packages with."
  [config which]
  (if-let [finder (search/finder config which)]
    (check :ok (str "breto install chooses packages in " (str/join " " finder)) "")
    (check :warn "No fuzzy finder is available, so breto install asks with a numbered prompt"
           (if (vector? (:finder config))
             (str (first (:finder config)) " from :finder is not on PATH")
             "Neither fzf nor sk is in the bin directory or on PATH")
           "Run breto install fzf, or set :finder to the command of another finder.")))

(defn desktop-check
  "Whether :desktop-entries is a setting breto understands. An invalid one
  turns every desktop entry off."
  [config]
  (if-let [wrong (seq (share/desktop-entries-problems config))]
    (check :fail "The desktop entry setting is invalid, so no desktop entries are linked" (str/join "; " wrong)
           "Set :desktop-entries to true, false or {:except [package names]}.")
    (check :ok "Desktop entries are configured" (str (or (:desktop-dir config) "no :desktop-dir")))))

(defn hooks-check
  "Whether the configured hooks can run. `os` is the os.name property and
  `which` resolves a command name to its path."
  [config os which]
  (let [wrong (hooks/problems config)
        configured (:hooks config)
        notify (sort (keep (fn [[event hook]] (when (= :notify hook) (name event))) configured))
        notifier (hooks/notifier config os which)]
    (cond
      (seq wrong)
      (apply check :fail "The hook settings are invalid, so no hooks run" (str/join "; " wrong)
             ["Fix :hooks, :notifier, :messages or :hook-timeout in the config."])

      (empty? configured)
      (check :ok "No hooks are configured" "")

      (and (seq notify) (nil? notifier))
      (check :fail "No desktop notifier is available" (str "Hooks that notify: " (str/join ", " notify))
             (if (= :auto (:notifier config))
               (str "breto knows notify-send for Linux and BSD and osascript for macOS; on " os
                    " set :notifier to a command with {title} and {message}, or install the one for the system.")
               "Set :notifier to a command with {title} and {message}."))

      (and (seq notify) (not (which (first notifier))))
      (check :fail (str (first notifier) " is missing") (str "Hooks that notify: " (str/join ", " notify))
             "Install it, or set :notifier to another command.")

      :else
      (check :ok "Hooks run on these events" (str/join ", " (map name (sort (keys configured))))))))

(defn token-check
  "Where the GitHub token comes from, never the token itself."
  [{:keys [token-command]} io]
  (try
    (if-let [{:keys [source]} (some-> (:github-token io) (apply []))]
      (check :ok "A GitHub token is available" (str "from " source))
      (check :warn "No GitHub token is configured" "GitHub allows 60 unauthenticated API requests an hour."
             "Set :token-command in the config, e.g. [\"gh\" \"auth\" \"token\"] or [\"gopass\" \"show\" \"--password\" \"github/token\"]."
             "Or export GITHUB_TOKEN or GH_TOKEN."))
    (catch clojure.lang.ExceptionInfo e
      (check :fail "The :token-command fails" (str (ex-message e) (some->> (:stderr (ex-data e)) (str ": ")))
             (str "Run " (str/join " " (or token-command [])) " yourself and fix what it reports.")
             "It must print the token on its first line and exit with 0."))))

(defn github-check [io]
  (try
    (let [url "https://api.github.com/rate_limit"
          {:keys [rate]} (document/read-json url ((:get-text io) url (github/api-headers io)) {:keys :keyword})
          {:keys [limit remaining]} rate]
      (cond
        (and (number? remaining) (zero? remaining))
        (check :fail "The GitHub API rate limit is used up" (str remaining " of " limit " left")
               "Set :token-command or GITHUB_TOKEN, or wait for the limit to reset.")

        (and (number? limit) (<= limit 60))
        (check :warn "GitHub API requests are unauthenticated" (str remaining " of " limit " left this hour")
               "Set :token-command or GITHUB_TOKEN; every verified GitHub download costs one request.")

        :else (check :ok "GitHub API requests are authenticated" (str remaining " of " limit " left"))))
    (catch clojure.lang.ExceptionInfo e
      (cond
        (= :token-command (:breto/problem (ex-data e)))
        (check :warn "The GitHub API was not checked" "The :token-command fails; see above.")

        (= 401 (:status (ex-data e)))
        (check :fail "GitHub rejects the token" (ex-message e)
               "The token has expired or was revoked; create a new one and store it where :token-command reads it.")

        :else
        (check :fail "GitHub's API cannot be reached" (ex-message e)
               "Check the network connection; installs from GitHub need api.github.com for verification.")))
    (catch Exception e
      (check :fail "GitHub's API cannot be reached" (ex-message e)
             "Check the network connection; installs from GitHub need api.github.com for verification."))))

(defn last-run-checks [runs]
  (if (seq runs)
    (for [{:keys [command results error running] :as run} runs
          :let [failed (filter #(= :failed (:status %)) results)]]
      (cond
        error
        (check :warn (str "The last breto " command " stopped before it finished")
               (str "breto " command " stopped: " (:message error))
               "breto report shows the diagnosis.")

        running
        (check :warn (str "The last breto " command " did not finish")
               (report/heading run)
               (str "It was interrupted, or it is still running; run breto " command " again once it is not."))

        (seq failed)
        (check :warn (str "The last breto " command " had failures")
               (str (report/heading run) "; failed: " (str/join ", " (map :package failed)))
               "breto report shows the diagnosis for each.")

        :else
        (check :ok (str "The last breto " command " succeeded") (report/heading run))))
    [(check :ok "No previous run recorded" (report/state-path))]))

(defn superseded-check
  "Configured packages whose definitions name a successor."
  [{:keys [packages]} registry]
  (let [superseded (for [name packages
                         :let [successor (get-in registry [name :superseded-by])]
                         :when successor]
                     (str name " by " successor (when-not (contains? registry successor) " (no definition)")))]
    (if (empty? superseded)
      (check :ok "No configured package is superseded" (str (count packages) " configured"))
      (check :warn "Configured packages are superseded" (str/join ", " superseded)
             "Install the successor, check that scripts call its commands, then replace the name under :packages."))))

(defn- link-owner
  "The installed package among `names` whose store directory the bin
  directory's link for `command` points into, or nil."
  [config names command]
  (let [link (fs/path (:bin-dir config) command)]
    (when (fs/sym-link? link)
      (let [target (str (fs/read-link link))]
        (some #(when (str/starts-with? target (str (store/package-dir config %) "/")) %) names)))))

(defn shared-commands-check
  "Commands that the active versions of several installed packages provide,
  grouped by those packages and the one whose command the link runs."
  [config registry]
  (let [installed (filter #(and (get registry %) (store/current-version config %))
                          (store/installed-packages config))
        providers (->> (for [name installed
                             command (keys (install/bin-targets config (get registry name)
                                                                (store/current-version config name)))]
                         {command [name]})
                       (apply merge-with into {}))
        groups (->> providers
                    (filter #(< 1 (count (val %))))
                    (group-by (fn [[command names]] [(sort names) (link-owner config names command)]))
                    (sort-by key))]
    (if (empty? groups)
      (check :ok "No two installed packages provide the same command" "")
      (check :warn "Several installed packages provide the same commands"
             (str/join "; " (for [[[names owner] entries] groups]
                              (str (str/join " and " names) " provide " (str/join ", " (sort (map key entries)))
                                   ", " (if owner (str "linked to " owner) "linked to none of them"))))
             "breto update links the commands of the package listed last under :packages."
             "breto use PKG VERSION links that package's commands until the next update."))))

(defn unconfigured-check [{:keys [packages prune] :as config}]
  (let [extra (store/prune-candidates (store/installed-packages config) packages)]
    (cond
      (empty? extra) (check :ok "The store holds only configured packages" (:store config))
      prune (check :ok "breto gc removes packages the configuration no longer lists" (str/join ", " extra))
      :else (check :warn "The store holds packages the configuration does not list" (str/join ", " extra)
                   "breto uninstall PKG removes one; :prune true in the config makes breto gc remove them all."))))

(defn run-checks [config-path config registry groups io]
  (concat (tools-check)
          (dirs-check config)
          (config-check config-path config registry)
          [(broken-check registry groups)]
          (store-check config registry)
          (revoked-check config registry)
          [(superseded-check config registry)
           (unconfigured-check config)
           (shared-commands-check config registry)
           (unverified-check config registry)
           (signature-check config registry #(some-> (fs/which %) str))
           (hooks-check config (System/getProperty "os.name") #(some-> (fs/which %) str))
           (desktop-check config)
           (finder-check config #(some-> (fs/which %) str))
           (token-check config io)
           (github-check io)]
          (last-run-checks (report/load-runs))))

(defn render [checks]
  (str/join "\n"
            (for [{:keys [level title detail advice]} checks]
              (str/join "\n"
                        (concat [(str ({:ok "[OK]  " :warn "[WARN]" :fail "[FAIL]"} level) " " title)]
                                (when (and detail (not= :ok level)) [(str "       " detail)])
                                (when (not= :ok level) (map #(str "       - " %) advice)))))))
