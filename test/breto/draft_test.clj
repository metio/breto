;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.draft-test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [breto.diagnose :as diagnose]
            [breto.draft :as draft]
            [breto.registry :as registry]
            [breto.support :as s]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(defn- fixture
  "The API answers recorded on 2026-12-02 for `repo`, trimmed to the fields
  a draft reads: {:repo ... :release ...}."
  [repo]
  (let [base (str "test/fixtures/draft/" (str/replace repo "/" "_"))
        read #(json/parse-string (slurp (str base "." % ".json")) true)]
    {:repo (read "repo") :release (read "release")}))

(defn- drafted
  "The draft of `repo` from its fixture, with `listings` by asset name."
  ([repo] (drafted repo {}))
  ([repo listings]
   (let [{:keys [repo release]} (fixture repo)]
     (draft/draft {:repo-name (:full_name repo) :repo repo :release release
                   :package (draft/package-name (:full_name repo)) :listings listings}))))

(defn- entries [result] (into {} (:entries result)))

(defn- platform-entries [result] (into {} (:platforms (entries result))))

(defn- valid-text?
  "Whether breto validate accepts the rendered draft, from a registry
  directory holding only it."
  [result]
  (let [dir (s/path "draft-registry")]
    (fs/create-dirs dir)
    (spit (str (fs/path dir (str (:package result) ".edn"))) (draft/render result))
    (let [problems (registry/validate dir)]
      (fs/delete-tree dir)
      (or (empty? problems) problems))))

(deftest tectonic-takes-musl-on-linux-and-its-tag-prefix
  (let [listing {:executables ["tectonic"]}
        result (drafted "tectonic-typesetting/tectonic"
                        (zipmap ["tectonic-0.17.0-x86_64-unknown-linux-musl.tar.gz"
                                 "tectonic-0.17.0-aarch64-unknown-linux-musl.tar.gz"
                                 "tectonic-0.17.0-x86_64-apple-darwin.tar.gz"
                                 "tectonic-0.17.0-aarch64-apple-darwin.tar.gz"]
                                (repeat listing)))]
    (is (= "tectonic@" (:tag-prefix (entries result))))
    (is (= {"linux-x86_64" {:asset "tectonic-{version}-x86_64-unknown-linux-musl.tar.gz"}
            "linux-aarch64" {:asset "tectonic-{version}-aarch64-unknown-linux-musl.tar.gz"}
            "darwin-x86_64" {:asset "tectonic-{version}-x86_64-apple-darwin.tar.gz"}
            "darwin-aarch64" {:asset "tectonic-{version}-aarch64-apple-darwin.tar.gz"}}
           (platform-entries result)))
    (testing "an unknown license is a TODO, not a guess"
      (is (nil? (:license result)))
      (is (some #(str/includes? % "NOASSERTION") (:todos result))))
    (testing "no checksum file: GitHub's digests are what verifies it"
      (is (= [:github-digest] (:verification result)))
      (is (not (contains? (entries result) :checksum))))
    (is (= [{:args ["tectonic" "--version"] :expect "{version}"}] (:tests (entries result))))
    (is (empty? (:platform-todos result)))
    (is (true? (valid-text? result)))))

(deftest typst-names-the-command-inside-each-archive
  (let [listings (into {} (for [triple ["x86_64-unknown-linux-musl" "aarch64-unknown-linux-musl"
                                        "x86_64-apple-darwin" "aarch64-apple-darwin"]]
                            [(str "typst-" triple ".tar.xz") {:executables [(str "typst-" triple "/typst")]}]))
        result (drafted "typst/typst" listings)]
    (is (= {:asset "typst-x86_64-unknown-linux-musl.tar.xz" :bins {"typst" "typst-x86_64-unknown-linux-musl/typst"}}
           (get (platform-entries result) "linux-x86_64")))
    (is (= "Apache-2.0" (:license result)))
    (is (not (contains? (entries result) :tag-prefix)) "v is the default prefix")
    (is (= [:github-digest] (:verification result)))
    (is (true? (valid-text? result)))))

(deftest kind-is-a-bare-binary-with-a-checksum-beside-each-asset
  (let [result (drafted "kubernetes-sigs/kind")]
    (is (= {"linux-x86_64" {:asset "kind-linux-amd64"} "linux-aarch64" {:asset "kind-linux-arm64"}
            "darwin-x86_64" {:asset "kind-darwin-amd64"} "darwin-aarch64" {:asset "kind-darwin-arm64"}}
           (platform-entries result)))
    (is (= "{asset}.sha256sum" (:checksum (entries result))))
    (is (= [:checksum :github-digest] (:verification result)))
    (is (empty? (:platform-todos result)) "a bare binary needs no inspection")
    (is (true? (valid-text? result)))))

(deftest ripgrep-links-the-only-executable-under-its-own-name
  (let [listing (fn [triple] {:executables [(str "ripgrep-16.0.0-" triple "/rg")]})
        result (drafted "BurntSushi/ripgrep"
                        (into {} (for [triple ["x86_64-unknown-linux-musl" "aarch64-unknown-linux-musl"
                                               "x86_64-apple-darwin" "aarch64-apple-darwin"]]
                                   [(str "ripgrep-16.0.0-" triple ".tar.gz") (listing triple)])))]
    (is (= "" (:tag-prefix (entries result))))
    (is (= "{asset}.sha256" (:checksum (entries result))))
    (is (= {:asset "ripgrep-{version}-x86_64-unknown-linux-musl.tar.gz"
            :bins {"rg" "ripgrep-{version}-x86_64-unknown-linux-musl/rg"}}
           (get (platform-entries result) "linux-x86_64"))
        "musl is preferred over gnu")
    (is (= [{:args ["rg" "--version"] :expect "{version}"}] (:tests (entries result))))
    (is (true? (valid-text? result)))))

(deftest cosign-takes-the-plain-build-and-reports-its-bundle
  (let [result (drafted "sigstore/cosign")
        text (draft/render result)]
    (is (= "cosign-linux-amd64" (:asset (get (platform-entries result) "linux-x86_64")))
        "cosign-linux-pivkey-pkcs11key-amd64 is a variant")
    (is (= [:cosign-bundle :checksum :github-digest] (:verification result)))
    (is (= "cosign_checksums.txt" (:checksum (entries result))))
    (is (str/includes? text ";; TODO :signature {:bundle \"{asset}.sigstore.json\" :identity \"TODO\" :issuer \"TODO\"}"))
    (is (true? (valid-text? result)))))

(deftest archives-that-were-not-inspected-carry-a-todo
  (let [result (drafted "typst/typst" {"typst-x86_64-apple-darwin.tar.xz" {:skipped "--no-inspect"}})
        text (draft/render result)]
    (is (= 4 (count (:platform-todos result))))
    (is (str/includes? (get (:platform-todos result) "darwin-x86_64") "--no-inspect"))
    (is (not-any? :bins (vals (platform-entries result))) "no guessed :bins")
    (is (str/includes? text "\"darwin-aarch64\" {:asset \"typst-aarch64-apple-darwin.tar.xz\"}}} ;; TODO"))
    (is (true? (valid-text? result)))))

(def ^:private release
  {:tag_name "v1.2.3"})

(defn- assets [& names]
  (vec (for [n names] {:name n :size 10 :digest (str "sha256:" (apply str (repeat 64 "a")))})))

(deftest ambiguous-assets-are-reported-not-picked
  (let [ctx {:tag "v1.2.3" :version "1.2.3" :package "tool"}
        listed (assets "tool-1.2.3-linux-amd64.tar.gz" "tool-1.2.3-linux-x86_64.tar.gz" "tool-1.2.3-darwin-arm64.tar.gz")]
    (is (= {:ambiguous ["tool-1.2.3-linux-amd64.tar.gz" "tool-1.2.3-linux-x86_64.tar.gz"]}
           (draft/choose listed "linux-x86_64" ctx)))
    (let [result (draft/draft {:repo-name "acme/tool" :repo {:license {:spdx_id "MIT"} :description "A tool."}
                               :release (assoc release :assets listed) :package "tool" :listings {}})]
      (is (= ["darwin-aarch64"] (map first (:platforms (entries result)))))
      (is (some #(str/starts-with? % "linux-x86_64: several assets fit equally well") (:todos result)))
      (is (some #(str/starts-with? % "darwin-x86_64: no asset names this platform") (:todos result)))
      (is (= "A tool" (:description (entries result))) "the trailing period goes"))))

(deftest assets-without-an-architecture-are-named-but-not-taken
  (is (= {:missing true :near ["tool-linux.tar.gz"]}
         (draft/choose (assets "tool-linux.tar.gz" "tool-windows-amd64.zip" "tool-linux-amd64.deb")
                       "linux-x86_64" {:tag "v1" :version "1" :package "tool"}))))

(deftest a-universal-macos-build-serves-both-architectures
  (let [listed (assets "tool-darwin-universal.tar.gz" "tool-darwin-arm64.tar.gz")
        ctx {:tag "v1.0.0" :version "1.0.0" :package "tool"}]
    (is (= "tool-darwin-universal.tar.gz" (:asset (draft/choose listed "darwin-x86_64" ctx))))
    (is (= "tool-darwin-arm64.tar.gz" (:asset (draft/choose listed "darwin-aarch64" ctx)))
        "an arch-specific build is preferred")))

(deftest an-archive-is-preferred-over-installers-and-checksums
  (is (= "tool-linux-amd64.tar.gz"
         (:asset (draft/choose (assets "tool-linux-amd64.deb" "tool-linux-amd64.rpm" "tool-linux-amd64.tar.gz"
                                       "tool-linux-amd64.tar.gz.sha256" "tool-linux-amd64.tar.gz.sigstore.json"
                                       "tool-linux-amd64.sbom.json")
                               "linux-x86_64" {:tag "v1.0.0" :version "1.0.0" :package "tool"})))))

(deftest verification-methods-are-found-or-none-is-said
  (let [ctx {:tag "v1.2.3" :version "1.2.3"}
        plain [{:name "tool-linux-amd64" :digest nil}]]
    (testing "nothing at all"
      (let [v (draft/verification plain ["tool-linux-amd64"] ctx)]
        (is (= [:none] (:methods v)))
        (is (some #(str/includes? % ":verify false") (:notes v)))))
    (testing "a GPG signature beside the asset"
      (let [v (draft/verification (conj plain {:name "tool-linux-amd64.asc"}) ["tool-linux-amd64"] ctx)]
        (is (= [:gpg] (:methods v)))
        (is (some #(str/includes? % ":signature {:openpgp") (:notes v)))))
    (testing "a signature without a certificate is GPG, with one it is cosign"
      (is (= [:gpg] (:methods (draft/verification (conj plain {:name "tool-linux-amd64.sig"}) ["tool-linux-amd64"] ctx))))
      (is (= [:cosign-signature]
             (:methods (draft/verification (conj plain {:name "tool-linux-amd64.sig"} {:name "tool-linux-amd64.pem"})
                                           ["tool-linux-amd64"] ctx)))))
    (testing "a release-wide checksum file with the version in its name"
      (let [v (draft/verification (conj plain {:name "tool_1.2.3_SHA256SUMS"}) ["tool-linux-amd64"] ctx)]
        (is (= [:checksum] (:methods v)))
        (is (= "tool_{version}_SHA256SUMS" (:checksum v)))))
    (testing "a bundle over the checksum file signs the checksums"
      (let [v (draft/verification (conj plain {:name "checksums.txt"} {:name "checksums.txt.sigstore.json"})
                                  ["tool-linux-amd64"] ctx)]
        (is (= [:cosign-bundle :checksum] (:methods v)))
        (is (= {:bundle "checksums.txt.sigstore.json" :of :checksum} (select-keys v [:bundle :of])))))
    (testing "a per-asset checksum must exist for every chosen asset"
      (is (= [:none] (:methods (draft/verification [{:name "a-linux-amd64"} {:name "a-linux-arm64"}
                                                    {:name "a-linux-amd64.sha256"}]
                                                   ["a-linux-amd64" "a-linux-arm64"] ctx)))))))

(deftest licenses-come-from-the-api-or-are-a-todo
  (is (= {:spdx "MIT"} (draft/license {:license {:spdx_id "MIT"}})))
  (is (nil? (:spdx (draft/license {:license {:spdx_id "NOASSERTION" :name "Other"}}))))
  (is (str/includes? (:note (draft/license {:license nil})) "no license file")))

(deftest the-command-is-found-by-name-or-as-the-only-executable
  (is (= {:path "bin/tool"} (draft/binary-in ["bin/helper" "bin/tool"] "tool")))
  (is (= {:path "dist/tl"} (draft/binary-in ["dist/tl"] "tool")))
  (is (= {:ambiguous ["a/tool" "b/tool"]} (draft/binary-in ["b/tool" "a/tool"] "tool")))
  (is (= {:ambiguous ["x" "y"]} (draft/binary-in ["y" "x"] "tool")))
  (is (= {:none true} (draft/binary-in [] "tool"))))

(deftest tags-split-into-prefix-and-version
  (is (= ["v" "1.2.3"] (draft/split-tag "v1.2.3")))
  (is (= ["tectonic@" "0.17.0"] (draft/split-tag "tectonic@0.17.0")))
  (is (= ["" "16.0.0"] (draft/split-tag "16.0.0")))
  (is (nil? (draft/split-tag "nightly"))))

(deftest templates-replace-the-version-only-where-it-stands-alone
  (is (= "tool-{version}-linux" (draft/templated "tool-1.2-linux" "v1.2" "1.2")))
  (is (= "tool-1.20-linux" (draft/templated "tool-1.20-linux" "v1.2" "1.2")))
  (is (= "tool-{tag}-linux" (draft/templated "tool-v1.2-linux" "v1.2" "1.2"))))

(deftest existing-definitions-are-found-by-name-or-repository
  (let [defs [{:name "typst" :source {:github "typst/typst"} :file "packages/typst.edn"}
              {:name "rg" :source {:github "BurntSushi/ripgrep"} :file "packages/rg.edn"}]]
    (is (= :name (:by (draft/existing defs "typst" "someone/typst"))))
    (is (= {:name "rg" :by :source :file "packages/rg.edn"}
           (select-keys (draft/existing defs "ripgrep" "burntsushi/ripgrep") [:name :by :file])))
    (is (nil? (draft/existing defs "tectonic" "tectonic-typesetting/tectonic")))))

;; The command, over a fake GitHub

(defn- api-texts
  "The API answers of `repo` from its fixture, by URL."
  [repo]
  (let [{r :repo rel :release} (fixture repo)]
    {(str "https://api.github.com/repos/" repo) (json/generate-string r)
     (str "https://api.github.com/repos/" repo "/releases/latest") (json/generate-string rel)}))

(defn- problem-of [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(deftest draft-prints-a-valid-definition
  (let [{:keys [code out]} (s/breto! {} ["draft" "kubernetes-sigs/kind"]
                                     {:io (s/fake-io {} (api-texts "kubernetes-sigs/kind") (atom []))})]
    (is (= 0 code))
    (is (str/includes? out ";; Upstream license: Apache-2.0"))
    (is (str/includes? out " :checksum \"{asset}.sha256sum\"\n"))
    (is (str/ends-with? out "\"darwin-aarch64\" {:asset \"kind-darwin-arm64\"}}}\n"))))

(deftest draft-writes-out-and-refuses-to-overwrite
  (let [out (s/path "kind.edn")
        io {:io (s/fake-io {} (api-texts "kubernetes-sigs/kind") (atom []))}]
    (is (= 0 (:code (s/breto! {} ["draft" "kubernetes-sigs/kind" "--out" out] io))))
    (is (str/includes? (slurp out) "{:description \"Kubernetes IN Docker"))
    (is (= :usage (:breto/problem (problem-of #(s/breto! {} ["draft" "kubernetes-sigs/kind" "--out" out] io)))))))

(defn- tarball!
  "A tar.gz at `name` holding the executable `path`."
  [name path]
  (let [src (fs/path s/*root* "src")
        file (fs/path src path)
        out (fs/path s/*root* "assets" name)]
    (fs/create-dirs (fs/parent file))
    (spit (str file) "#!/bin/sh\n")
    (fs/set-posix-file-permissions file "rwxr-xr-x")
    (fs/create-dirs (fs/parent out))
    (process/shell "tar" "--create" "--gzip" "--file" (str out) "--directory" (str src) ".")
    (fs/delete-tree src)
    (str out)))

(deftest draft-inspects-archives-without-running-them
  (let [assets {"tool-1.0.0-linux-amd64.tar.gz" (tarball! "a.tar.gz" "tool-1.0.0/bin/tool")}
        release {:tag_name "v1.0.0"
                 :assets [{:name "tool-1.0.0-linux-amd64.tar.gz" :size 200 :digest nil}]}
        texts {"https://api.github.com/repos/acme/tool" (json/generate-string {:full_name "acme/tool" :description "A tool"
                                                                              :license {:spdx_id "MIT"}})
               "https://api.github.com/repos/acme/tool/releases/latest" (json/generate-string release)}
        files {"https://github.com/acme/tool/releases/download/v1.0.0/tool-1.0.0-linux-amd64.tar.gz"
               (get assets "tool-1.0.0-linux-amd64.tar.gz")}
        requests (atom [])
        {:keys [code out]} (s/breto! {} ["draft" "acme/tool"] {:io (s/fake-io files texts requests)})]
    (is (= 0 code))
    (is (str/includes? out "\n :bins {\"tool\" \"tool-{version}/bin/tool\"}\n") "the same on every platform, so shared")
    (is (str/includes? out "{\"linux-x86_64\" {:asset \"tool-{version}-linux-amd64.tar.gz\"}}}"))
    (is (str/includes? out ";; Command paths read from the unpacked archives of linux-x86_64"))
    (is (str/includes? out ";; Verification found: :none"))
    (testing "--no-inspect downloads nothing"
      (reset! requests [])
      (let [{:keys [out]} (s/breto! {} ["draft" "acme/tool" "--no-inspect"] {:io (s/fake-io files texts requests)})]
        (is (str/includes? out "was not inspected (--no-inspect)"))
        (is (not-any? #(str/starts-with? % "https://github.com/") @requests))))
    (testing "a download that does not match GitHub's digest is not unpacked"
      (let [texts (assoc texts "https://api.github.com/repos/acme/tool/releases/latest"
                         (json/generate-string (assoc-in release [:assets 0 :digest] (str "sha256:" (apply str (repeat 64 "0"))))))
            {:keys [out]} (s/breto! {} ["draft" "acme/tool"] {:io (s/fake-io files texts (atom []))})]
        (is (str/includes? out "does not match GitHub's digest"))))
    (testing "an archive above the cap is not downloaded"
      (let [texts (assoc texts "https://api.github.com/repos/acme/tool/releases/latest"
                         (json/generate-string (assoc-in release [:assets 0 :size] (* 200 1024 1024))))
            requests (atom [])
            {:keys [out]} (s/breto! {} ["draft" "acme/tool"] {:io (s/fake-io files texts requests)})]
        (is (str/includes? out "larger than 128 MiB"))
        (is (not-any? #(str/starts-with? % "https://github.com/") @requests))))))

(deftest draft-refuses-a-package-that-exists
  (testing "in a configured registry, by name"
    (s/define! "kind" {:source {:github "kubernetes-sigs/kind"} :asset "kind-linux-amd64"})
    (let [requests (atom [])
          data (problem-of #(s/breto! {} ["draft" "kubernetes-sigs/kind"] {:io (s/fake-io {} {} requests)}))]
      (is (= :already-defined (:breto/problem data)))
      (is (= "kind" (:package data)))
      (is (empty? @requests) "refused before asking GitHub")))
  (testing "in --dir, by its repository under another name"
    (let [dir (s/path "checkout")]
      (fs/create-dirs dir)
      (spit (str (fs/path dir "tt.edn")) (pr-str {:source {:github "Tectonic-Typesetting/tectonic"} :asset "x"}))
      (let [data (problem-of #(s/breto! {} ["draft" "tectonic-typesetting/tectonic" "--dir" dir]
                                        {:io (s/fake-io {} {} (atom []))}))]
        (is (= {:breto/problem :already-defined :package "tt" :by :source}
               (select-keys data [:breto/problem :package :by])))
        (is (str/ends-with? (:file data) "tt.edn"))))))

(deftest draft-explains-a-repository-without-a-release
  (let [texts {"https://api.github.com/repos/acme/none" (json/generate-string {:full_name "acme/none"})}
        data (problem-of #(s/breto! {} ["draft" "acme/none"] {:io (s/fake-io {} texts (atom []))}))]
    (is (= {:breto/problem :no-github-release :repo "acme/none"} (select-keys data [:breto/problem :repo])))
    (is (str/includes? (:summary (diagnose/diagnose (ex-info "x" data) {})) "no published release"))))

(deftest draft-explains-a-release-without-a-fitting-asset
  (let [texts {"https://api.github.com/repos/acme/win" (json/generate-string {:full_name "acme/win"})
               "https://api.github.com/repos/acme/win/releases/latest"
               (json/generate-string {:tag_name "v1.0.0" :assets [{:name "win-windows-amd64.zip"}]})}
        data (problem-of #(s/breto! {} ["draft" "acme/win"] {:io (s/fake-io {} texts (atom []))}))]
    (is (= :no-matching-assets (:breto/problem data)))
    (is (= ["win-windows-amd64.zip"] (:assets data)))))

(deftest draft-passes-on-a-rate-limit
  (let [reset "1796230000"
        texts {"https://api.github.com/repos/acme/tool"
               (fn [_] (throw (ex-info "GET https://api.github.com/repos/acme/tool returned 403"
                                       {:breto/problem :http-status :url "https://api.github.com/repos/acme/tool"
                                        :status 403 :headers {"x-ratelimit-remaining" "0" "x-ratelimit-limit" "60"
                                                              "x-ratelimit-reset" reset}
                                        :body "{\"message\":\"API rate limit exceeded\"}"})))}
        data (problem-of #(s/breto! {} ["draft" "acme/tool"] {:io (s/fake-io {} texts (atom []))}))]
    (is (= 403 (:status data)))
    (is (str/includes? (:summary (diagnose/diagnose (ex-info "x" data) {})) "rate limit"))))

(deftest draft-needs-one-repository
  (doseq [args [["draft"] ["draft" "tool"] ["draft" "a/b" "c/d"] ["draft" "a/b" "--name" "Bad Name"]]]
    (is (= :usage (:breto/problem (problem-of #(s/breto! {} args {:io (s/fake-io {} {} (atom []))})))) (pr-str args))))
