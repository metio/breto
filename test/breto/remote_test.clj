;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.remote-test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [breto.env :as env]
            [breto.remote :as remote]
            [breto.report :as report]
            [breto.sealed :as sealed]
            [breto.store :as store]
            [breto.support :as s]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is use-fixtures]]))

(use-fixtures :each s/with-root)

(def ^:private entry {:github "acme/toolchains"})

(def ^:private registry-base "https://github.com/acme/toolchains/releases/download/2026.1.1/")

(def ^:private tool-base "https://github.com/acme/tool/releases/download/v1.2.3/")

(defn- world
  "acme/toolchains 2026.1.1 publishing the group @lint of acme/tool, and
  acme/tool v1.2.3 as one binary."
  []
  (let [tree (s/path "published")
        _ (fs/create-dirs tree)
        _ (spit (str (fs/path tree "@lint.edn")) (pr-str {:members ["tool"]}))
        _ (spit (str (fs/path tree "tool.edn"))
                (pr-str (s/everywhere {:source {:github "acme/tool"} :asset "tool" :bins {"tool" "tool"}})))
        archive (s/path "files" "toolchains-2026.1.1.tar.gz")
        _ (fs/create-dirs (s/path "files"))
        _ (process/shell {:dir tree :extra-env {"GZIP" "-n"}} "tar" "--create" "--gzip" "--mtime=@0" "--owner=0" "--group=0"
                         "--numeric-owner" "--file" archive "@lint.edn" "tool.edn")
        sums (s/file! "SHA256SUMS" (str (s/sha256 archive) "  toolchains-2026.1.1.tar.gz\n"))
        bundle (s/file! "bundle" "{}")
        binary (s/file! "tool" "#!/bin/sh\necho tool\n")]
    {:files {(str registry-base "toolchains-2026.1.1.tar.gz") archive
             (str registry-base "toolchains_2026.1.1_SHA256SUMS") sums
             (str registry-base "toolchains_2026.1.1_SHA256SUMS.bundle") bundle
             (str tool-base "tool") binary}
     :texts {"https://github.com/acme/toolchains/releases/latest" "{\"tag_name\":\"2026.1.1\"}"
             (str registry-base "toolchains_2026.1.1_SHA256SUMS") (slurp sums)
             "https://api.github.com/repos/acme/toolchains/releases/tags/2026.1.1"
             (json/generate-string {:tag_name "2026.1.1"
                                    :assets [{:name "toolchains-2026.1.1.tar.gz" :digest nil}
                                             {:name "toolchains_2026.1.1_SHA256SUMS" :digest nil}
                                             {:name "toolchains_2026.1.1_SHA256SUMS.bundle" :digest nil}]})
             "https://github.com/acme/tool/releases/latest" "{\"tag_name\":\"v1.2.3\"}"
             "https://api.github.com/repos/acme/tool/releases/tags/v1.2.3"
             (json/generate-string {:tag_name "v1.2.3" :assets [{:name "tool" :digest (str "sha256:" (s/sha256 binary))}]})}}))

(defn- breto! [config args calls]
  (let [{:keys [files texts]} (world)]
    (s/breto! (merge {:registries [entry]} config) args
              {:io (assoc (s/fake-io files texts (atom []))
                          :run (fn [command] (swap! calls conj (vec command)) {:exit 0 :out "" :err "Verified OK"})
                          :which {"cosign" "/usr/bin/cosign"})})))

(defn- release
  "The release `version` of acme/toolchains as `files` and `texts` for
  fake-io: the archive of `world` under that version's name, and a checksum
  file listing the archive under the name `listed`."
  [version listed]
  (let [{:keys [files]} (world)
        base (str "https://github.com/acme/toolchains/releases/download/" version "/")
        archive (fs/copy (get files (str registry-base "toolchains-2026.1.1.tar.gz"))
                         (s/path "files" (str "toolchains-" version ".tar.gz")) {:replace-existing true})
        sums (s/file! (str "SHA256SUMS-" version) (str (s/sha256 archive) "  " listed "\n"))]
    {:files {(str base "toolchains-" version ".tar.gz") archive
             (str base "toolchains_" version "_SHA256SUMS") sums
             (str base "toolchains_" version "_SHA256SUMS.bundle") (s/file! (str "bundle-" version) "{}")}
     :texts {(str base "toolchains_" version "_SHA256SUMS") (slurp sums)
             (str "https://api.github.com/repos/acme/toolchains/releases/tags/" version)
             (json/generate-string {:tag_name version
                                    :assets (for [n [(str "toolchains-" version ".tar.gz")
                                                     (str "toolchains_" version "_SHA256SUMS")
                                                     (str "toolchains_" version "_SHA256SUMS.bundle")]]
                                              {:name n :digest nil})})}}))

(defn- update-to!
  "Runs breto update while the forge marks `latest` the latest release of
  acme/toolchains, serving `releases` besides those of `world`."
  [latest & releases]
  (let [{:keys [files texts]} (world)
        files (apply merge files (map :files releases))
        texts (assoc (apply merge texts (map :texts releases))
                     "https://github.com/acme/toolchains/releases/latest" (str "{\"tag_name\":\"" latest "\"}"))
        err (java.io.StringWriter.)
        result (binding [*err* err]
                 (s/breto! {:registries [entry]} ["update"]
                           {:io (assoc (s/fake-io files texts (atom []))
                                       :run (constantly {:exit 0 :out "" :err "Verified OK"})
                                       :which {"cosign" "/usr/bin/cosign"})}))]
    (update result :out str err)))

(deftest a-signed-checksum-file-of-one-release-does-not-verify-another
  (let [{:keys [out]} (update-to! "2099.1.1" (release "2099.1.1" "toolchains-2026.1.1.tar.gz"))]
    (is (nil? (store/current-version {:store (s/path "store")} "registry-acme-toolchains")) out)
    (is (str/includes? out "no entry for toolchains-2099.1.1.tar.gz"))))

(deftest update-does-not-move-a-registry-back-to-an-older-signed-release
  (let [newer (release "2026.2.1" "toolchains-2026.2.1.tar.gz")]
    (is (= 0 (:code (update-to! "2026.2.1" newer))))
    (is (= "2026.2.1" (store/current-version {:store (s/path "store")} "registry-acme-toolchains")))
    (let [{:keys [code out]} (update-to! "2026.1.1" newer)]
      (is (= 0 code) out)
      (is (= "2026.2.1" (store/current-version {:store (s/path "store")} "registry-acme-toolchains")))
      (is (not (fs/exists? (store/version-dir {:store (s/path "store")} "registry-acme-toolchains" "2026.1.1"))))
      (is (str/includes? out "older than the active 2026.2.1") out))))

(deftest the-default-definition-expects-the-release-workflow-on-main
  (let [definition (remote/definition entry)]
    (is (= "registry-acme-toolchains" (remote/package-name entry)))
    (is (= "toolchains-{version}.tar.gz" (:asset definition)))
    (is (= "toolchains_{version}_SHA256SUMS" (:checksum definition)))
    (is (= {:bundle "toolchains_{version}_SHA256SUMS.bundle"
            :identity "https://github.com/acme/toolchains/.github/workflows/release.yml@refs/heads/main"
            :issuer "https://token.actions.githubusercontent.com"
            :of :checksum}
           (:signature definition)))))

(deftest entries-with-unknown-keys-or-no-repository-are-refused
  (is (empty? (remote/problems entry)))
  (is (seq (remote/problems {:github "toolchains"})))
  (is (seq (remote/problems {:github "acme/toolchains" :url "x"})))
  (is (seq (remote/problems {:github "acme/toolchains" :signature {:identity 1}}))))

(deftest a-registry-signature-can-require-the-repository
  (let [signature {:identity-regexp "^https://ci/" :issuer "https://ci" :repository "acme/defs"}]
    (is (empty? (remote/problems {:forgejo "codeberg.org/acme/defs" :signature signature})))
    (is (seq (remote/problems {:forgejo "codeberg.org/acme/defs" :signature (assoc signature :repository "")}))))
  (let [d (remote/definition {:github "acme/defs" :signature {:repository "acme/defs"}})]
    (is (= "https://github.com/acme/defs/.github/workflows/release.yml@refs/heads/main" (get-in d [:signature :identity])))
    (is (= "acme/defs" (get-in d [:signature :repository])))))

(deftest update-installs-the-registry-before-the-groups-it-publishes
  (let [calls (atom [])
        {:keys [code out]} (breto! {:packages ["@lint"]} ["update"] calls)]
    (is (= 0 code) out)
    (is (= "2026.1.1" (store/current-version {:store (s/path "store")} "registry-acme-toolchains")))
    (is (= "1.2.3" (store/current-version {:store (s/path "store")} "tool"))
        "the member of the published group is installed in the same run")
    (is (some #(and (= "verify-blob" (second %))
                    (some #{"https://github.com/acme/toolchains/.github/workflows/release.yml@refs/heads/main"} %))
              @calls)
        "the checksums of the registry release are verified with cosign")))

(deftest a-registry-not-installed-yet-is-reported-by-other-commands
  (let [err (java.io.StringWriter.)
        {:keys [code out]} (binding [*err* err] (breto! {} ["list"] (atom [])))]
    (is (= 0 code) out)
    (is (str/includes? (str err) "acme/toolchains is not installed"))))

(deftest an-invalid-entry-fails-to-load
  (let [{:keys [code]} (try (breto! {:registries [{:github "toolchains"}]} ["list"] (atom []))
                            (catch clojure.lang.ExceptionInfo e {:code (ex-message e)}))]
    (is (str/includes? (str code) "invalid registry"))))

(deftest sync-installs-the-locked-registry-before-the-packages-it-defines
  (let [config {:packages ["@lint"] :lockfile (s/path "breto.lock")}]
    (is (= 0 (:code (breto! config ["update"] (atom [])))))
    (is (str/includes? (slurp (s/path "breto.lock")) "registry-acme-toolchains"))
    (sealed/delete-tree! (s/path "store"))
    (let [{:keys [code out]} (breto! config ["sync"] (atom []))]
      (is (= 0 code) out)
      (is (= "2026.1.1" (store/current-version {:store (s/path "store")} "registry-acme-toolchains")))
      (is (= "1.2.3" (store/current-version {:store (s/path "store")} "tool"))))))

(deftest doctor-reports-whether-the-registry-is-installed
  (is (str/includes? (:out (breto! {} ["doctor"] (atom []))) "A published registry is not installed"))
  (breto! {} ["update"] (atom []))
  (is (str/includes? (:out (breto! {} ["doctor"] (atom []))) "A published registry is installed")))

(deftest update-installs-cosign-before-a-registry-when-none-is-found
  (let [defs (s/path "defs")
        cosign-base "https://github.com/acme/cosign/releases/download/v3.0.0/"
        binary (s/file! "cosign" "#!/bin/sh\n")
        {:keys [files texts]} (world)
        calls (atom [])
        _ (fs/create-dirs defs)
        _ (spit (str (fs/path defs "cosign.edn"))
                (pr-str (s/everywhere {:source {:github "acme/cosign"} :asset "cosign" :bins {"cosign" "cosign"}})))
        {:keys [code out]} (s/breto! {:registries [(str defs) entry] :packages ["@lint"]} ["update"]
                                     {:io (assoc (s/fake-io (assoc files (str cosign-base "cosign") binary)
                                                            (assoc texts
                                                                   "https://github.com/acme/cosign/releases/latest" "{\"tag_name\":\"v3.0.0\"}"
                                                                   "https://api.github.com/repos/acme/cosign/releases/tags/v3.0.0"
                                                                   (json/generate-string {:tag_name "v3.0.0" :assets [{:name "cosign" :digest (str "sha256:" (s/sha256 binary))}]}))
                                                            (atom []))
                                                 :run (fn [command] (swap! calls conj (vec command)) {:exit 0 :out "" :err "Verified OK"})
                                                 :which (constantly nil))})]
    (is (= 0 code) out)
    (is (= "3.0.0" (store/current-version {:store (s/path "store")} "cosign")))
    (is (= "2026.1.1" (store/current-version {:store (s/path "store")} "registry-acme-toolchains")))
    (is (some #(and (= "verify-blob" (second %)) (str/ends-with? (first %) "/cosign")) @calls))))

(deftest env-installs-a-missing-registry-before-the-project-packages
  (let [project (s/path "project")
        _ (fs/create-dirs project)
        _ (spit (str (fs/path project ".breto.edn")) (pr-str {:packages ["@lint"]}))
        ;; the allowance leaves out the group files of an installed
        ;; registry, so installing it keeps the project allowed
        err (java.io.StringWriter.)
        {:keys [code out]} (binding [*err* err] (breto! {} ["env" "--dir" project] (atom [])))]
    (is (= 0 code) (str out err))
    (is (= "2026.1.1" (store/current-version {:store (s/path "store")} "registry-acme-toolchains")))
    (is (fs/directory? (store/version-dir {:store (s/path "store")} "tool" "1.2.3")))
    (is (str/includes? out "export PATH="))
    (is (not (str/includes? out "[OK]")) "stdout holds only the shell code")
    (is (not (str/includes? (str err) "is not installed")))))

(deftest env-without-installing-leaves-a-missing-registry-alone
  (let [project (s/path "project")
        _ (fs/create-dirs project)
        _ (spit (str (fs/path project ".breto.edn")) (pr-str {:packages ["tool"]}))]
    (binding [*err* (java.io.StringWriter.)]
      (try (breto! {} ["env" "--no-install" "--dir" project] (atom []))
           (catch clojure.lang.ExceptionInfo _)))
    (is (nil? (store/current-version {:store (s/path "store")} "registry-acme-toolchains")))))

(deftest install-installs-a-missing-registry-before-the-packages-it-defines
  (let [{:keys [code out]} (breto! {} ["install" "tool"] (atom []))]
    (is (= 0 code) out)
    (is (= "2026.1.1" (store/current-version {:store (s/path "store")} "registry-acme-toolchains")))
    (is (= "1.2.3" (store/current-version {:store (s/path "store")} "tool")))))

(deftest each-location-names-its-package-and-assets
  (is (= "registry-gitlab.example.com-tools-sub-registry" (remote/package-name {:gitlab "gitlab.example.com/tools/sub/registry"})))
  (is (= "registry-codeberg.org-acme-defs" (remote/package-name {:forgejo "codeberg.org/acme/defs"})))
  (is (= "registry-git.example.com-8443-acme-defs" (remote/package-name {:gitea "git.example.com:8443/acme/defs"})))
  (is (= "registry-r2.example.org-breto-defs" (remote/package-name {:url "https://r2.example.org/breto/defs/"})))
  (let [d (remote/definition {:gitlab "gitlab.example.com/tools/registry" :signature {:identity "me" :issuer "https://gitlab.example.com"}})]
    (is (= {:gitlab "gitlab.example.com/tools/registry"} (:source d)))
    (is (= "https://gitlab.example.com/api/v4/projects/tools%2Fregistry/packages/generic/registry/{version}/{asset}" (:url d)))
    (is (= "registry-{version}.tar.gz" (:asset d)))
    (is (= {:bundle "registry_{version}_SHA256SUMS.bundle" :of :checksum :identity "me" :issuer "https://gitlab.example.com"}
           (:signature d))))
  (let [d (remote/definition {:forgejo "codeberg.org/acme/defs" :signature false})]
    (is (= {:forgejo "codeberg.org/acme/defs"} (:source d)))
    (is (nil? (:url d)) "the forgejo source supplies the release download URL")
    (is (nil? (:signature d)))
    (is (= "defs_{version}_SHA256SUMS" (:checksum d))))
  (let [d (remote/definition {:url "https://r2.example.org/defs/" :signature {:identity-regexp "^https://ci.example.org/" :issuer "https://ci.example.org"}})]
    (is (= {:text "https://r2.example.org/defs/latest"} (:source d)))
    (is (= "https://r2.example.org/defs/{version}/{asset}" (:url d)))
    (is (= "^https://ci.example.org/" (get-in d [:signature :identity-regexp])))))

(deftest gitlab-dot-com-projects-are-signed-by-their-ci-by-default
  (is (empty? (remote/problems {:gitlab "gitlab.com/acme/registry"})))
  (is (= {:identity "https://gitlab.com/acme/registry//.gitlab-ci.yml@refs/heads/main" :issuer "https://gitlab.com"}
         (select-keys (:signature (remote/definition {:gitlab "gitlab.com/acme/registry"})) [:identity :issuer]))))

(deftest locations-without-a-known-signer-name-one-or-opt-out
  (is (seq (remote/problems {:forgejo "codeberg.org/acme/defs"})))
  (is (seq (remote/problems {:gitlab "gitlab.example.com/acme/defs"})))
  (is (seq (remote/problems {:url "https://example.org/defs/"})))
  (is (seq (remote/problems {:url "https://example.org/defs/" :signature {:identity "me"}})) "an issuer is needed too")
  (is (empty? (remote/problems {:forgejo "codeberg.org/acme/defs" :signature false})))
  (is (empty? (remote/problems {:url "https://example.org/defs/" :signature {:identity "me" :issuer "https://issuer"}}))))

(deftest malformed-locations-are-refused
  (is (seq (remote/problems {:github "acme/defs" :url "https://example.org/defs/"})) "one location only")
  (is (seq (remote/problems {:url "http://example.org/defs/" :signature false})) "https only")
  (is (seq (remote/problems {:url "https://example.org/defs" :signature false})) "a directory ends in /")
  (is (seq (remote/problems {:forgejo "codeberg.org/defs" :signature false})))
  (is (seq (remote/problems {:gitlab "gitlab.com/defs"})))
  (is (seq (remote/problems {:forgejo "codeberg.org/acme/defs" :signature {:identity "a" :identity-regexp "b" :issuer "c"}}))))

(defn- published-world
  "The registry release 2026.1.1 of NAME whose assets live under `base`, with
  the group @lint of acme/tool, as `files` and `texts` for fake-io."
  [name base]
  (let [tree (s/path (str "published-" name))
        _ (fs/create-dirs tree)
        _ (spit (str (fs/path tree "@lint.edn")) (pr-str {:members ["tool"]}))
        _ (spit (str (fs/path tree "tool.edn"))
                (pr-str (s/everywhere {:source {:github "acme/tool"} :asset "tool" :bins {"tool" "tool"}})))
        archive (s/path "files" (str name "-2026.1.1.tar.gz"))
        _ (fs/create-dirs (s/path "files"))
        _ (process/shell {:dir tree :extra-env {"GZIP" "-n"}} "tar" "--create" "--gzip" "--mtime=@0" "--owner=0" "--group=0"
                         "--numeric-owner" "--file" archive "@lint.edn" "tool.edn")
        sums (s/file! (str name "-sums") (str (s/sha256 archive) "  " name "-2026.1.1.tar.gz\n"))
        binary (s/file! "tool" "#!/bin/sh\necho tool\n")]
    {:files {(str base name "-2026.1.1.tar.gz") archive
             (str base name "_2026.1.1_SHA256SUMS") sums
             (str base name "_2026.1.1_SHA256SUMS.bundle") (s/file! (str name "-bundle") "{}")
             (str tool-base "tool") binary}
     :texts {(str base name "_2026.1.1_SHA256SUMS") (slurp sums)
             "https://github.com/acme/tool/releases/latest" "{\"tag_name\":\"v1.2.3\"}"
             "https://api.github.com/repos/acme/tool/releases/tags/v1.2.3"
             (json/generate-string {:tag_name "v1.2.3" :assets [{:name "tool" :digest (str "sha256:" (s/sha256 binary))}]})}}))

(deftest update-installs-a-registry-from-a-plain-directory
  (let [entry {:url "https://r2.example.org/defs/" :signature false}
        {:keys [files texts]} (published-world "defs" "https://r2.example.org/defs/2026.1.1/")
        calls (atom [])
        {:keys [code out]} (s/breto! {:registries [entry] :packages ["@lint"]} ["update"]
                                     {:io (assoc (s/fake-io files (assoc texts "https://r2.example.org/defs/latest" "2026.1.1\n") (atom []))
                                                 :run (fn [command] (swap! calls conj (vec command)) {:exit 0 :out "" :err ""})
                                                 :which (constantly nil))})]
    (is (= 0 code) out)
    (is (= "2026.1.1" (store/current-version {:store (s/path "store")} "registry-r2.example.org-defs")))
    (is (= "1.2.3" (store/current-version {:store (s/path "store")} "tool")))
    (is (not-any? #(= "verify-blob" (second %)) @calls) "an unsigned registry runs no cosign")))

(deftest update-installs-a-signed-registry-from-forgejo
  (let [entry {:forgejo "codeberg.org/acme/defs" :signature {:identity "https://ci.example.org/defs" :issuer "https://ci.example.org"}}
        {:keys [files texts]} (published-world "defs" "https://codeberg.org/acme/defs/releases/download/2026.1.1/")
        calls (atom [])
        {:keys [code out]} (s/breto! {:registries [entry] :packages ["@lint"]} ["update"]
                                     {:io (assoc (s/fake-io files (assoc texts "https://codeberg.org/api/v1/repos/acme/defs/releases/latest"
                                                                         "{\"tag_name\":\"2026.1.1\"}")
                                                            (atom []))
                                                 :run (fn [command] (swap! calls conj (vec command)) {:exit 0 :out "" :err "Verified OK"})
                                                 :which {"cosign" "/usr/bin/cosign"})})]
    (is (= 0 code) out)
    (is (= "2026.1.1" (store/current-version {:store (s/path "store")} "registry-codeberg.org-acme-defs")))
    (is (some #(and (= "verify-blob" (second %)) (some #{"https://ci.example.org/defs"} %)) @calls))))

(defn- finished-calls
  "The hook calls of two runs of breto update without arguments, which install
  the published registry and the packages in separate batches."
  [config]
  (let [calls (atom [])
        hooked (merge {:hooks {:finished ["end" "{installed}" "{failed}" "{current}" "{summary}"]}} config)
        run! #(let [{:keys [files texts]} (world)]
                (reset! calls [])
                (binding [*err* (java.io.StringWriter.)]
                  (s/breto! (merge {:registries [entry]} hooked) ["update"]
                            {:io (assoc (s/fake-io files texts (atom []))
                                        :run (constantly {:exit 0 :out "" :err "Verified OK"})
                                        :which {"cosign" "/usr/bin/cosign"}
                                        :run-hook (fn [inv] (swap! calls conj (:command inv)) {:exit 0 :err ""}))}))
                @calls)]
    [(run!) (run!)]))

(deftest an-update-in-several-batches-finishes-once
  (let [[first-run second-run] (finished-calls {:packages ["@lint"]})]
    (is (= [["end" "2" "0" "0" "breto update: 2 installed"]] first-run)
        "the registry and its tool were installed in two batches")
    (is (= [] second-run) "every batch found its packages up to date")))

(deftest a-failure-in-any-batch-finishes-the-update
  (s/define! "gone" {:source {:github "acme/gone"} :asset "gone"})
  (let [[first-run second-run] (finished-calls {:packages ["@lint" "gone"]
                                                :registries [entry (s/path "packages")]})]
    (is (= [["end" "2" "1" "0"]] (map #(subvec % 0 4) first-run)))
    (is (= [["end" "0" "1" "2"]] (map #(subvec % 0 4) second-run))
        "the registry batch found everything current, the package batch failed")
    (is (str/includes? (peek (first second-run)) "2 up to date"))))

(defn- holding-the-store-lock
  "Holds the lock of the test store on another thread until the returned
  promise is delivered, running `during` while holding it, and returns once
  the lock is held."
  ([] (holding-the-store-lock (fn [])))
  ([during]
   (let [held (promise) release (promise)]
     (future (store/with-store-lock {:store (s/path "store")} (fn [_])
               #(do (deliver held true) (during) @release)))
     @held
     release)))

(deftest env-without-installing-does-not-wait-for-the-store-lock
  (let [project (s/path "project")
        _ (fs/create-dirs project)
        _ (spit (str (fs/path project ".breto.edn")) (pr-str {:packages ["tool"]}))
        release (holding-the-store-lock)
        run (future (binding [*err* (java.io.StringWriter.)]
                      (try (breto! {} ["env" "--no-install" "--dir" project] (atom []))
                           (catch clojure.lang.ExceptionInfo e e))))
        result (deref run 5000 ::waited)]
    (deliver release true)
    (deref run 10000 nil)
    (is (not= ::waited result) "env --no-install never waits for another run")))

(deftest env-without-waiting-gives-up-while-another-run-holds-the-store
  (let [project (s/path "project")
        _ (fs/create-dirs project)
        _ (spit (str (fs/path project ".breto.edn")) (pr-str {:packages ["tool"]}))
        release (holding-the-store-lock)
        run (future (let [err (java.io.StringWriter.)]
                      (binding [*err* err]
                        (try (assoc (breto! {} ["env" "--no-wait" "--dir" project] (atom [])) :err (str err))
                             (catch clojure.lang.ExceptionInfo e {:problem (:breto/problem (ex-data e))})))))
        result (deref run 5000 ::waited)]
    (deliver release true)
    (deref run 10000 nil)
    (is (not= ::waited result) "env --no-wait gives up at once")
    (is (or (= :store-busy (:problem result)) (str/includes? (str (:err result) (:out result)) "is changing the store"))
        (pr-str result))))

(deftest install-waiting-for-a-run-that-installs-the-registry-sees-its-packages
  (let [{:keys [code out]} (breto! {} ["update"] (atom []))
        _ (is (= 0 code) out)
        config {:store (s/path "store")}
        installed (store/package-dir config "registry-acme-toolchains")
        aside (s/path "aside")
        _ (fs/move installed aside)
        started (promise)
        release (holding-the-store-lock #(do @started (Thread/sleep 500) (fs/move aside installed)))
        run (future (binding [*err* (java.io.StringWriter.)] (breto! {} ["install" "tool"] (atom []))))]
    (deliver started true)
    (deliver release true)
    (let [{:keys [code out]} (deref run 10000 {:code ::waited})]
      (is (= 0 code) out)
      (is (= "1.2.3" (store/current-version config "tool"))))))

(deftest a-named-update-sees-the-packages-of-the-registry-it-installs-first
  (let [{:keys [code out]} (breto! {} ["update" "tool"] (atom []))]
    (is (= 0 code) out)
    (is (= "1.2.3" (store/current-version {:store (s/path "store")} "tool")))))

(defn- refusing-breto!
  "Runs breto with `config` while cosign refuses every signature."
  [config args]
  (let [{:keys [files texts]} (world)]
    (s/breto! (merge {:registries [entry]} config) args
              {:io (assoc (s/fake-io files texts (atom []))
                          :run (constantly {:exit 1 :out "" :err "Error: none of the expected identities matched"})
                          :which {"cosign" "/usr/bin/cosign"})})))

(defn- saved-statuses [command]
  (->> (report/load-runs) (filter #(= command (:command %))) first :results
       (map (juxt :package :status))))

(deftest install-reports-a-registry-that-failed-to-install
  (let [{:keys [code out]} (refusing-breto! {} ["install" "tool"])]
    (is (= 1 code) out)
    (is (str/includes? out "registry-acme-toolchains") out)
    (is (some #(= ["registry-acme-toolchains" :failed] %) (saved-statuses "install")))))

(deftest install-of-another-package-still-reports-the-failed-registry
  (let [defs (s/path "defs")
        _ (fs/create-dirs defs)
        _ (spit (str (fs/path defs "tool.edn"))
                (pr-str (s/everywhere {:source {:github "acme/tool"} :asset "tool" :bins {"tool" "tool"}})))
        {:keys [code out]} (refusing-breto! {:registries [(str defs) entry]} ["install" "tool"])]
    (is (= 1 code) out)
    (is (some #(= ["registry-acme-toolchains" :failed] %) (saved-statuses "install")))))

(deftest test-reports-a-registry-that-failed-to-install
  (let [{:keys [code out]} (refusing-breto! {} ["test" "tool"])]
    (is (= 1 code) out)
    (is (some #(= ["registry-acme-toolchains" :failed] %) (saved-statuses "test")))))

(deftest sync-and-prune-keep-the-cosign-installed-for-a-published-registry
  (let [defs (s/path "defs")
        cosign-base "https://github.com/acme/cosign/releases/download/v3.0.0/"
        binary (s/file! "cosign" "#!/bin/sh\n")
        {:keys [files texts]} (world)
        lockfile (str (s/path "breto.lock"))
        _ (fs/create-dirs defs)
        _ (spit (str (fs/path defs "cosign.edn"))
                (pr-str (s/everywhere {:source {:github "acme/cosign"} :asset "cosign" :bins {"cosign" "cosign"}})))
        config {:registries [(str defs) entry] :packages ["@lint"] :lockfile lockfile :prune true}
        run! (fn [args]
               (s/breto! config args
                         {:io (assoc (s/fake-io (assoc files (str cosign-base "cosign") binary)
                                                (assoc texts
                                                       "https://github.com/acme/cosign/releases/latest" "{\"tag_name\":\"v3.0.0\"}"
                                                       "https://api.github.com/repos/acme/cosign/releases/tags/v3.0.0"
                                                       (json/generate-string {:tag_name "v3.0.0" :assets [{:name "cosign" :digest (str "sha256:" (s/sha256 binary))}]}))
                                                (atom []))
                                     :run (fn [_] {:exit 0 :out "" :err "Verified OK"})
                                     :which (constantly nil))}))]
    (doseq [args [["update"] ["gc"] ["sync"] ["gc"]]
            :let [{:keys [code out]} (run! args)]]
      (is (= 0 code) (str args out))
      (is (not (str/includes? out "cosign removed")) (str args out))
      (is (= "3.0.0" (store/current-version {:store (s/path "store")} "cosign")) (str args)))))

(deftest env-without-installing-records-a-new-project-while-another-run-holds-the-store
  (let [{:keys [code out]} (breto! {} ["install" "tool"] (atom []))]
    (is (= 0 code) out))
  (doseq [flag ["--no-install" "--no-wait"]]
    (let [project (s/path (str "project" flag))
          _ (fs/create-dirs project)
          _ (spit (str (fs/path project ".breto.edn")) (pr-str {:packages ["tool"]}))
          release (holding-the-store-lock)
          run (future (binding [*err* (java.io.StringWriter.)]
                        (breto! {} ["env" flag "--dir" project] (atom []))))
          result (deref run 5000 ::waited)]
      (deliver release true)
      (deref run 10000 nil)
      (is (not= ::waited result) (str "env " flag " never waits for another run"))
      (is (= 0 (:code result)) (pr-str result))
      (is (env/recorded? {:env-dir (s/path "envs")} project) flag))))
