;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.check-test
  (:require [breto.support :as s]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is use-fixtures]]))

(use-fixtures :each s/with-root)

(defn- github-world
  "acme/tool at v1.2.3 with `assets`, each a name, [name digest] or
  [name digest created-at]."
  [assets]
  {(str "https://github.com/acme/tool/releases/latest") "{\"tag_name\":\"v1.2.3\"}"
   "https://api.github.com/repos/acme/tool/releases/tags/v1.2.3"
   (json/generate-string {:tag_name "v1.2.3"
                          :assets (for [a assets]
                                    (if (vector? a)
                                      (cond-> {:name (first a) :digest (second a)}
                                        (get a 2) (assoc :created_at (get a 2)))
                                      {:name a :digest nil}))})})

(defn- run-check [definition texts]
  (s/define! "tool" (merge {:source {:github "acme/tool"} :asset "tool-{version}-linux.tar.gz"} definition))
  (s/breto! {:packages ["tool"]} ["check"] {:io (s/fake-io {} texts (atom []))}))

(deftest digests-make-a-release-verifiable
  (let [{:keys [code out]} (run-check {} (github-world [["tool-1.2.3-linux.tar.gz" "sha256:abc"]]))]
    (is (= 0 code))
    (is (str/includes? out "[OK] tool 1.2.3 verifiable by its GitHub digest"))))

(deftest checksum-files-in-the-release-count
  (let [{:keys [code out]} (run-check {:checksum "SHA256SUMS"}
                                      (github-world ["tool-1.2.3-linux.tar.gz" "SHA256SUMS"]))]
    (is (= 0 code))
    (is (str/includes? out "verifiable by its checksum file"))))

(deftest missing-assets-suggest-the-closest-name
  (let [{:keys [code out]} (run-check {} (github-world ["tool-1.2.3-x86_64-linux.tar.gz" "tool-1.2.3-darwin.tar.gz"]))]
    (is (= 1 code))
    (is (str/includes? out "has no asset named tool-1.2.3-linux.tar.gz"))
    (is (str/includes? out "\"tool-{version}-x86_64-linux.tar.gz\""))))

(deftest releases-without-any-similar-asset-suggest-skipping
  (let [{:keys [out]} (run-check {} (github-world ["other.zip"]))]
    (is (str/includes? out ":skip [\"1.2.3\"]"))))

(deftest unverifiable-releases-suggest-a-history-exemption
  (let [{:keys [code out]} (run-check {} (github-world ["tool-1.2.3-linux.tar.gz" "tool_1.2.3_sha256.txt"]))]
    (is (= 1 code))
    (is (str/includes? out "Nothing can verify tool-1.2.3-linux.tar.gz"))
    (is (str/includes? out "Set :checksum to \"tool_{version}_sha256.txt\""))
    (is (str/includes? out "{:before \"1.2.4\" :verify false}"))))

(deftest exempt-releases-pass-and-say-so
  (let [{:keys [code out]} (run-check {:history [{:before "1.2.4" :verify false}]}
                                      (github-world ["tool-1.2.3-linux.tar.gz"]))]
    (is (= 0 code))
    (is (str/includes? out "installs unverified, as its definition says"))))

(deftest a-named-checksum-file-that-is-missing-fails
  (let [{:keys [code out]} (run-check {:checksum "SHA256SUMS"} (github-world [["tool-1.2.3-linux.tar.gz" "sha256:abc"]]))]
    (is (= 0 code) "the digest verifies it, so the missing file does not matter"))
  (let [{:keys [code out]} (run-check {:checksum "SHA256SUMS"} (github-world ["tool-1.2.3-linux.tar.gz"]))]
    (is (= 1 code))
    (is (str/includes? out "checksum file the package names does not exist"))))

(deftest assets-outside-github-are-checked-by-their-url
  (s/define! "tool" {:source {:text "https://example.com/stable.txt"} :tag-prefix ""
                     :asset "tool" :url "https://example.com/{version}/{asset}" :checksum "{asset}.sha256"})
  (let [texts {"https://example.com/stable.txt" "1.0\n" "https://example.com/1.0/tool.sha256" "abc"}
        files {"https://example.com/1.0/tool" (s/file! "tool" "x")}
        {:keys [code out]} (s/breto! {:packages ["tool"]} ["check"] {:io (s/fake-io files texts (atom []))})]
    (is (= 0 code))
    (is (str/includes? out "verifiable by its checksum file")))
  (let [{:keys [code out]} (s/breto! {:packages ["tool"]} ["check"]
                                     {:io (s/fake-io {} {"https://example.com/stable.txt" "1.0\n"} (atom []))})]
    (is (= 1 code))
    (is (str/includes? out "(download)"))))

(deftest check-all-covers-the-whole-registry
  (s/define! "a" {:source {:github "acme/a"} :asset "a"})
  (s/define! "b" {:source {:github "acme/b"} :asset "b"})
  (let [{:keys [events]} (s/breto! {:packages []} ["check" "--all"])]
    (is (= ["a" "b"] (keep #(when (= :start (:type %)) (:package %)) events)))))

(deftest a-signed-checksum-file-must-exist-despite-a-digest
  (let [sig {:of :checksum :bundle "SHA256SUMS.sigstore.json"
             :identity "https://github.com/acme/tool/.github/workflows/release.yaml@refs/tags/{tag}"
             :issuer "https://token.actions.githubusercontent.com"}
        {:keys [code out]} (run-check {:checksum "SHA256SUMS" :signature sig}
                                      (github-world [["tool-1.2.3-linux.tar.gz" "sha256:abc"] "SHA256SUMS.sigstore.json"]))]
    (is (= 1 code) out)
    (is (str/includes? out "checksum file the package names does not exist"))))

(deftest platforms-checks-the-asset-of-each-platform
  (s/define! "tool" {:source {:github "acme/tool"}
                     :platforms {"linux-x86_64" {:asset "tool-{version}-linux.tar.gz"}
                                 "darwin-aarch64" {:asset "tool-{version}-darwin-arm64.tar.gz"}}})
  (s/define! "other" {:source {:github "acme/other"} :platforms {"linux-x86_64" {:asset "other"}}})
  (let [texts (github-world [["tool-1.2.3-linux.tar.gz" "sha256:abc"]])
        check! #(s/breto! {:packages ["tool"]} (into ["check"] %) {:io (s/fake-io {} texts (atom []))})]
    (let [{:keys [code out]} (check! ["--platforms" "linux-x86_64,darwin-aarch64"])]
      (is (= 1 code))
      (is (str/includes? out "Checking darwin-aarch64:"))
      (is (str/includes? out "has no asset named tool-1.2.3-darwin-arm64.tar.gz")))
    (is (= 0 (:code (check! ["--platforms" "linux-x86_64"]))))
    (let [{:keys [code out]} (check! ["--platforms" "darwin-aarch64" "other"])]
      (is (= 1 code))
      (is (str/includes? out "other has no release for darwin-aarch64")))))

(deftest pre-digest-releases-nothing-verifies-wait-for-a-newer-release
  (let [{:keys [code out]} (run-check {} (github-world [["tool-1.2.3-linux.tar.gz" nil "2025-05-27T10:00:00Z"]]))]
    (is (= 0 code) out)
    (is (str/includes? out "[WAIT] tool 1.2.3 waits for a newer release: its asset was uploaded 2025-05-27"))
    (is (str/includes? out "breto check: 1 waiting"))
    (is (not (str/includes? out "[FAIL]")))))

(deftest assets-uploaded-in-the-digest-era-without-a-digest-fail
  (let [{:keys [code out]} (run-check {} (github-world [["tool-1.2.3-linux.tar.gz" nil "2025-06-01T00:00:00Z"]]))]
    (is (= 1 code))
    (is (str/includes? out "Nothing can verify tool-1.2.3-linux.tar.gz"))
    (is (not (str/includes? out "[WAIT]")))))

(deftest assets-without-an-upload-time-fail
  (let [{:keys [code]} (run-check {} (github-world ["tool-1.2.3-linux.tar.gz"]))]
    (is (= 1 code))))

(deftest pre-digest-releases-naming-a-missing-checksum-file-fail
  (let [{:keys [code out]} (run-check {:checksum "SHA256SUMS"}
                                      (github-world [["tool-1.2.3-linux.tar.gz" nil "2020-01-01T00:00:00Z"]]))]
    (is (= 1 code))
    (is (str/includes? out "checksum file the package names does not exist"))))

(deftest pre-digest-releases-missing-their-asset-fail
  (let [{:keys [code out]} (run-check {} (github-world [["tool-1.2.3-darwin.tar.gz" nil "2020-01-01T00:00:00Z"]]))]
    (is (= 1 code))
    (is (str/includes? out "has no asset named tool-1.2.3-linux.tar.gz"))))

(deftest a-waiting-package-does-not-hide-another-failure
  (s/define! "tool" {:source {:github "acme/tool"} :asset "tool-{version}-linux.tar.gz"})
  (s/define! "other" {:source {:github "acme/other"} :asset "other"})
  (let [texts (merge (github-world [["tool-1.2.3-linux.tar.gz" nil "2020-01-01T00:00:00Z"]])
                     {"https://github.com/acme/other/releases/latest" "{\"tag_name\":\"v1.0.0\"}"
                      "https://api.github.com/repos/acme/other/releases/tags/v1.0.0"
                      (json/generate-string {:tag_name "v1.0.0" :assets [{:name "other" :digest nil :created_at "2026-01-01T00:00:00Z"}]})})
        {:keys [code out]} (s/breto! {:packages ["tool" "other"]} ["check"] {:io (s/fake-io {} texts (atom []))})]
    (is (= 1 code))
    (is (str/includes? out "1 waiting, 1 failed"))))

(deftest update-still-refuses-a-pre-digest-release
  (s/define! "tool" {:source {:github "acme/tool"} :asset "tool-{version}-linux.tar.gz"})
  (let [texts (github-world [["tool-1.2.3-linux.tar.gz" nil "2020-01-01T00:00:00Z"]])
        files {"https://github.com/acme/tool/releases/download/v1.2.3/tool-1.2.3-linux.tar.gz"
               (s/file! "tool-1.2.3-linux.tar.gz" "x")}
        {:keys [code out]} (s/breto! {:packages ["tool"]} ["update"] {:io (s/fake-io files texts (atom []))})]
    (is (= 1 code) out)
    (is (str/includes? out "There is nothing to verify tool-1.2.3-linux.tar.gz against"))))
