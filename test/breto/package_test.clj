;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.package-test
  (:require [breto.package :as package]
            [breto.support :as s]
            [breto.source :as source]
            [breto.template :as template]
            [clojure.test :refer [deftest is testing]]))

(deftest render-replaces-placeholders
  (is (= "helm-v3.19.0-linux" (template/render "{name}-{tag}-linux" {:name "helm" :tag "v3.19.0"}))))

(deftest render-rejects-unknown-placeholders
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown placeholder \{os\}"
                        (template/render "x-{os}" {}))))

(deftest render-keeps-replacement-text-literal
  (is (= "a$1b" (template/render "a{tag}b" {:tag "$1"}))))

(deftest render-fills-in-one-pass
  (is (= "{version}-1" (template/render "{tag}-{version}" {:tag "{version}" :version "1"}))))

(deftest render-keeps-braces-that-name-no-lowercase-key
  (is (= "sh ${HOME} {Foo} {a_b} {x1} 1" (template/render "sh ${HOME} {Foo} {a_b} {x1} {version}" {:version "1"}))))

(deftest archive-type-by-suffix
  (is (= :tar (package/archive-type "eza.tar.gz")))
  (is (= :tar (package/archive-type "tcard.x86_64-linux.tgz")))
  (is (= :tar (package/archive-type "helix-25.07.1-x86_64-linux.tar.xz")))
  (is (= :zip (package/archive-type "tofu_1.10.0_linux_amd64.zip")))
  (is (= :raw (package/archive-type "kind-linux-amd64")))
  (is (= :gz (package/archive-type "taplo-linux-x86_64.gz")))
  (is (= :bz2 (package/archive-type "restic_0.19.1_linux_amd64.bz2")))
  (is (= :tar (package/archive-type "ollama-linux-amd64.tar.zst")))
  (is (= :tar (package/archive-type "tool.tzst")))
  (is (= :zst (package/archive-type "codex-x86_64-unknown-linux-musl.zst")))
  (is (= "codex-x86_64-unknown-linux-musl" (package/unpacked-name "codex-x86_64-unknown-linux-musl.zst"))))

(deftest single-compressed-files-unpack-under-their-name-without-the-suffix
  (is (= "taplo-linux-x86_64" (package/unpacked-name "taplo-linux-x86_64.gz")))
  (is (= "restic" (package/unpacked-name "restic.bz2")))
  (is (= "eza.tar.gz" (package/unpacked-name "eza.tar.gz")))
  (is (= "kind-linux-amd64" (package/unpacked-name "kind-linux-amd64"))))

(deftest normalize-fills-github-defaults
  (let [pkg (s/normalize {:name "eza" :source {:github "eza-community/eza"}
                                :asset "eza_x86_64-unknown-linux-gnu.tar.gz"})]
    (is (= "v" (:tag-prefix pkg)))
    (is (= :binary (:layout pkg)))
    (is (= {"eza" "eza"} (:bins pkg)))
    (is (= "https://github.com/eza-community/eza/releases/download/{tag}/{asset}" (:url pkg)))))

(deftest normalize-defaults-raw-assets-to-the-downloaded-file
  (is (= {"kind" "{asset}"}
         (:bins (s/normalize {:name "kind" :source {:github "kubernetes-sigs/kind"}
                                    :asset "kind-linux-amd64"})))))

(deftest normalize-defaults-compressed-assets-to-the-decompressed-file
  (is (= {"restic" "restic_{version}_linux_amd64"}
         (:bins (s/normalize {:name "restic" :source {:github "restic/restic"}
                                    :asset "restic_{version}_linux_amd64.bz2"})))))

(deftest normalize-rejects-incomplete-definitions
  (testing "non-github sources need a url"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":url is required"
                          (s/normalize {:name "kubectl" :source {:text "https://dl.k8s.io/release/stable.txt"}
                                              :asset "kubectl"}))))
  (testing "exactly one source kind"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":source must have exactly one"
                          (s/normalize {:name "x" :source {:github "a/b" :text "u"} :asset "x"})))))

(deftest tag-and-version-round-trip
  (let [pkg {:name "kustomize" :tag-prefix "kustomize/"}]
    (is (= "v5.7.1" (package/version-of-tag pkg "kustomize/v5.7.1")))
    (is (= "kustomize/v5.7.1" (package/tag-of-version pkg "v5.7.1")))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"does not start with"
                          (package/version-of-tag pkg "v5.7.1")))))

(deftest artifact-encodes-slashes-in-the-url-only
  (let [pkg (s/normalize {:name "kustomize" :source {:github "kubernetes-sigs/kustomize"}
                                :tag-prefix "kustomize/"
                                :asset "kustomize_{version}_linux_amd64.tar.gz"})
        artifact (package/artifact pkg {:tag "kustomize/v5.7.1" :version "v5.7.1"})]
    (is (= "kustomize_v5.7.1_linux_amd64.tar.gz" (:asset artifact)))
    (is (= "https://github.com/kubernetes-sigs/kustomize/releases/download/kustomize%2Fv5.7.1/kustomize_v5.7.1_linux_amd64.tar.gz"
           (:url artifact)))))

(deftest artifact-resolves-checksums-next-to-the-asset
  (let [pkg (s/normalize {:name "kubectl" :source {:text "https://dl.k8s.io/release/stable.txt"}
                                :asset "kubectl"
                                :url "https://dl.k8s.io/release/{tag}/bin/linux/amd64/{asset}"
                                :checksum "{asset}.sha256"})]
    (is (= "https://dl.k8s.io/release/v1.34.1/bin/linux/amd64/kubectl.sha256"
           (:checksum-url (package/artifact pkg {:tag "v1.34.1" :version "1.34.1"}))))))

(deftest artifact-passes-absolute-checksum-urls-through
  (let [pkg (s/normalize {:name "x" :source {:github "a/x"} :asset "x.tar.gz"
                                :checksum "https://sums.example/{version}/SUMS"})]
    (is (= "https://sums.example/1.0.0/SUMS"
           (:checksum-url (package/artifact pkg {:tag "v1.0.0" :version "1.0.0"}))))))

(deftest bin-paths-follow-the-layout
  (let [artifact {:bins {"hx" "hx" "kind" "kind-linux-amd64" "ansible" "bin/ansible-wrapper"}}]
    (is (= {"hx" "hx" "kind" "kind" "ansible" "ansible"}
           (package/bin-paths {:name "x" :layout :binary} artifact)))
    (is (= {"hx" "hx" "kind" "kind-linux-amd64" "ansible" "bin/ansible-wrapper"}
           (package/bin-paths {:name "x" :layout :tree} artifact)))))

(deftest a-single-binary-is-kept-under-the-package-name
  (is (= {"kubectl-oidc_login" "kubelogin"}
         (package/bin-paths {:name "kubelogin" :layout :binary} {:bins {"kubectl-oidc_login" "kubelogin"}})))
  (is (= {"kind" "kind"}
         (package/bin-paths {:name "kind" :layout :binary} {:bins {"kind" "kind-linux-amd64"}})))
  (is (= {"ansible" "ansible-wrapper" "ansible-wrapper" "ansible-wrapper"}
         (package/bin-paths {:name "ansible-wrapper" :layout :binary}
                            {:bins {"ansible" "ansible-wrapper" "ansible-wrapper" "ansible-wrapper"}}))))

(deftest matcher-captures-the-version
  (let [m (re-matcher (template/matcher "ble-{name}-{version}.tar.xz" {:name "nightly"})
                      "ble-nightly-20261027+c70c0e4.tar.xz")]
    (is (.matches m))
    (is (= "20261027+c70c0e4" (.group m "version"))))
  (is (not (re-matches (template/matcher "ble-nightly-{version}.tar.xz" {}) "ble-nightly.tar.xz"))))

(def ^:private iamb
  (s/normalize {:name "iamb" :source {:github "ulyssa/iamb"}
                      :asset "iamb-{version}-x86_64-unknown-linux-musl.tar.gz" :strip 1
                      :history [{:before "0.0.12" :asset "iamb-x86_64-unknown-linux-musl.tgz"}
                                {:before "0.0.13" :asset "iamb-x86_64-unknown-linux-musl-binary.zip" :strip 0}]}))

(deftest history-applies-every-boundary-above-a-version
  (is (= "iamb-0.13.1-x86_64-unknown-linux-musl.tar.gz"
         (:asset (package/artifact (package/at iamb "0.13.1") {:tag "v0.13.1" :version "0.13.1"}))))
  (is (= ["iamb-x86_64-unknown-linux-musl-binary.zip" 0]
         ((juxt :asset :strip) (package/at iamb "0.0.12"))))
  (testing "an older version inherits keys from later boundaries and overrides them with its own"
    (is (= ["iamb-x86_64-unknown-linux-musl.tgz" 0]
           ((juxt :asset :strip) (package/at iamb "0.0.11")))))
  (is (= iamb (package/at iamb nil))))

(deftest history-recomputes-defaults-per-version
  (let [pkg (s/normalize {:name "x" :source {:github "new/x"} :asset "x.tar.gz"
                                :history [{:before "2.0" :source {:github "old/x"}}]})]
    (is (= "https://github.com/old/x/releases/download/{tag}/{asset}" (:url (package/at pkg "1.0"))))
    (is (= "https://github.com/new/x/releases/download/{tag}/{asset}" (:url (package/at pkg "2.0"))))))

(deftest history-entries-are-validated
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"needs a :before"
                        (s/normalize {:name "x" :source {:github "a/x"} :asset "x" :history [{:asset "y"}]})))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":url is required"
                        (s/normalize {:name "x" :source {:github "a/x"} :asset "x"
                                            :history [{:before "1.0" :source {:text "https://t"}}]}))))

(deftest rolling-releases-use-their-fixed-tag
  (let [pkg (s/normalize {:name "blesh" :source {:github "akinomyoga/ble.sh" :tag "nightly"}
                                :asset "ble-nightly-{version}.tar.xz" :layout :tree :bins {}})]
    (is (= "nightly" (package/tag-of-version pkg "20261027+c70c0e4")))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must contain \{version\}"
                          (s/normalize (assoc pkg :asset "ble-nightly.tar.xz" :history []))))))

(deftest gitlab-sources-read-the-latest-release-permalink
  (let [pkg (s/normalize {:name "glab" :source {:gitlab "gitlab.com/gitlab-org/cli"}
                                :asset "glab_{version}_linux_amd64.tar.gz"
                                :url "https://gitlab.com/gitlab-org/cli/-/releases/{tag}/downloads/{asset}"})
        io {:get-text (fn [url _]
                        (is (= "https://gitlab.com/api/v4/projects/gitlab-org%2Fcli/releases/permalink/latest" url))
                        "{\"tag_name\":\"v1.125.0\"}")}]
    (is (= {:tag "v1.125.0" :version "1.125.0"} (source/latest pkg io)))))

(deftest several-binaries-are-kept-under-command-names
  (is (= {"bin/tool-linux" "a-tool" "bin/helper" "helper"}
         (package/stored-files {:name "tool"} {:bins {"z-tool" "bin/tool-linux" "a-tool" "bin/tool-linux"
                                                      "helper" "bin/helper"}}))))

(deftest skip-lists-must-hold-version-strings
  (is (thrown? clojure.lang.ExceptionInfo
               (s/normalize {:name "x" :source {:github "a/x"} :asset "x" :skip "0.5.1"}))))

(deftest bins-stay-inside-the-release-and-the-bin-directory
  (doseq [bins [{"../evil" "tool"} {"sub/tool" "tool"} {".hidden" "tool"} {"tool" "/etc/passwd"} {"tool" "a/../../x"}]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":bins must map plain command names"
                          (s/normalize {:name "t" :source {:github "a/t"} :asset "t" :bins bins}))
        (pr-str bins)))
  (is (s/normalize {:name "t" :source {:github "a/t"} :asset "t.tar.gz" :bins {"t" "t-1.0/bin/t"}})))

(deftest a-var-pattern-whose-group-is-empty-is-reported
  (let [pkg (s/normalize {:name "x" :source {:github "a/x"} :asset "x-{major}"
                                :vars {:major {:match "(\\d+)x|1"}}})]
    (is (= :invalid-package
           (try (package/artifact pkg {:tag "v1.0" :version "1.0"}) nil
                (catch clojure.lang.ExceptionInfo e (:breto/problem (ex-data e))))))))

(deftest signatures-of-a-file-need-an-archive-asset
  (let [sig {:bundle "b" :identity "me" :issuer "iss" :of {:file "tool"}}
        normalize (fn [asset] (try (s/normalize {:name "tool" :source {:github "a/tool"} :asset asset :signature sig})
                                   (catch clojure.lang.ExceptionInfo e (:breto/problem (ex-data e)))))]
    (is (map? (normalize "tool.tar.gz")))
    (is (map? (normalize "tool.zip")))
    (is (= :invalid-package (normalize "tool")))
    (is (= :invalid-package (normalize "tool.gz")))
    (is (= :invalid-package
           (try (s/normalize {:name "tool" :source {:github "a/tool"} :asset "tool.tar.gz"
                                    :signature (assoc sig :of {:file "../tool"})})
                (catch clojure.lang.ExceptionInfo e (:breto/problem (ex-data e))))))))

(deftest a-signature-repository-is-owner-and-name
  (let [sig {:bundle "b" :identity "me" :issuer "iss"}
        normalize (fn [signature] (try (s/normalize {:name "tool" :source {:github "a/tool"} :asset "tool" :signature signature})
                                       (catch clojure.lang.ExceptionInfo e (:breto/problem (ex-data e)))))]
    (doseq [v ["" "  " "acme" "acme/tool/x" "https://github.com/acme/tool" 42 nil]]
      (is (= :invalid-package (normalize (assoc sig :repository v))) (pr-str v)))
    (doseq [v ["acme/tool" "docker/github-builder"]]
      (is (map? (normalize (assoc sig :repository v))) v))
    (is (= :invalid-package (normalize {:openpgp {:fingerprint "F" :key "K"} :bundle "b" :repository "a/b"})))))

(deftest json-checksums-render-their-path
  (let [pkg (s/normalize {:name "zig" :source {:text "https://ziglang.org/download/index.json" :match "x"}
                                :tag-prefix "" :asset "zig-{version}.tar.xz" :url "https://ziglang.org/download/{version}/{asset}"
                                :checksum {:json "https://ziglang.org/download/index.json" :hash ["{version}" "x86_64-linux" :shasum]}})
        artifact (package/artifact pkg {:tag "0.17.0" :version "0.17.0"})]
    (is (= "https://ziglang.org/download/index.json" (:checksum-url artifact)))
    (is (= ["0.17.0" "x86_64-linux" :shasum] (:checksum-path artifact)))))

(deftest json-checksums-need-a-url-and-a-path
  (doseq [checksum [{:json "u"} {:json "u" :hash []} {:hash ["a"]} {:json "u" :hash ["a"] :extra 1} {:json "u" :hash [1.5]} 42]]
    (is (= :invalid-package
           (try (s/normalize {:name "x" :source {:github "a/x"} :asset "x" :checksum checksum}) nil
                (catch clojure.lang.ExceptionInfo e (:breto/problem (ex-data e)))))
        (pr-str checksum))))

(deftest text-checksums-quote-the-values-they-template
  (let [pkg (s/normalize {:name "cmdline-tools" :source {:text "https://example.org/r.xml" :match "x"}
                          :tag-prefix "" :asset "tools+{version}(mac).zip" :url "https://dl.example.org/{asset}"
                          :checksum {:text "https://example.org/{version}/r.xml"
                                     :match "<checksum>([0-9a-f]{40})</checksum><url>{asset}</url>"}})
        artifact (package/artifact pkg {:tag "1.2" :version "1.2"})
        pattern (re-pattern (:checksum-match artifact))]
    (is (= "https://example.org/1.2/r.xml" (:checksum-url artifact)))
    (is (nil? (:checksum-path artifact)))
    (is (re-find pattern (str "<checksum>" (apply str (repeat 40 "a")) "</checksum><url>tools+1.2(mac).zip</url>")))
    (is (nil? (re-find pattern (str "<checksum>" (apply str (repeat 40 "a")) "</checksum><url>toolss1X2mac.zip</url>"))))))

(deftest text-checksums-need-a-url-and-a-pattern
  (doseq [checksum [{:text "u"} {:match "a"} {:text "u" :match ""} {:text "u" :match "("} {:text "u" :match "a" :hash ["a"]}
                    {:text 1 :match "a"} {:text "u" :json "u" :match "a"}]]
    (is (= :invalid-package
           (try (s/normalize {:name "x" :source {:github "a/x"} :asset "x" :checksum checksum}) nil
                (catch clojure.lang.ExceptionInfo e (:breto/problem (ex-data e)))))
        (pr-str checksum)))
  (is (map? (s/normalize {:name "x" :source {:github "a/x"} :asset "x"
                          :checksum {:text "u" :match "<a>([0-9a-f]{40})</a>\\s*{asset}"}}))))

(deftest vars-read-from-a-document-come-from-the-release
  (let [pkg (s/normalize {:name "jdtls" :source {:text "https://example.org/latest.txt"} :tag-prefix ""
                                :asset "jdtls-{version}-{build}.tar.gz" :url "https://example.org/{version}/{asset}"
                                :vars {:build {:text "https://example.org/{version}/latest.txt" :match "-(\\d+)\\.tar"}}})]
    (is (= "jdtls-1.63.0-202610191322.tar.gz"
           (:asset (package/artifact pkg {:tag "1.63.0" :version "1.63.0" :fetched {:build "202610191322"}}))))
    (testing "a release built without fetching keeps the placeholder"
      (is (= "jdtls-1.63.0-{build}.tar.gz" (:asset (package/artifact pkg {:tag "1.63.0" :version "1.63.0"})))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"matched in a document"
                          (s/normalize (assoc-in pkg [:vars :build] {:text "u"}))))))

(deftest commands-of-a-package-have-the-shape-of-project-commands
  (let [base {:name "tools" :source {:github "acme/tools"} :asset "tools.jar"}]
    (is (= {"check" {:run ["check"]}}
           (:commands (s/normalize (assoc base :commands {"check" {:run ["check"]}})))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":commands maps names to commands"
                          (s/normalize (assoc base :commands ["check"]))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"command check needs :run"
                          (s/normalize (assoc base :commands {"check" {}}))))))
