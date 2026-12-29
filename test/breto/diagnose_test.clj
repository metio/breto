;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.diagnose-test
  (:require [breto.checksum :as checksum]
            [breto.diagnose :as diagnose]
            [breto.report :as report]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defn- advice [data probes]
  (str/join "\n" (:advice (diagnose/diagnose (ex-info "failed" data) probes))))

(deftest a-failed-file-operation-names-the-file-and-the-cause
  (let [e (try (babashka.fs/delete "/nonexistent-breto-test/stamp.d/0123") nil (catch Exception e e))
        d (diagnose/diagnose e {})]
    (is (= "/nonexistent-breto-test/stamp.d/0123: it does not exist (NoSuchFileException)" (:message d))))
  (testing "inside another failure, it becomes a fact"
    (let [e (ex-info "wrapped" {} (try (babashka.fs/delete "/nonexistent-breto-test/x") nil (catch Exception e e)))
          d (diagnose/diagnose e {})]
      (is (= "wrapped" (:message d)))
      (is (some #(str/includes? % "/nonexistent-breto-test/x: it does not exist") (:facts d))))))

(deftest an-environment-that-cannot-be-linked-names-it
  (let [d (diagnose/diagnose (ex-info "could not link the environment of /p: /e/stamp.d/1: it does not exist (NoSuchFileException)"
                                      {:breto/problem :env-unwritable :project "/p" :env "/e"})
                             {})]
    (is (str/includes? (:summary d) "/p"))
    (is (str/includes? (:summary d) "/e"))
    (is (str/includes? (:message d) "/e/stamp.d/1: it does not exist"))))

(deftest a-script-that-cannot-be-made-executable-names-it-and-the-umask
  (let [{:keys [summary advice]} (diagnose/diagnose (ex-info "/e/commands/a cannot be given rwxr-xr-x"
                                                             {:breto/problem :script-mode :file "/e/commands/a"})
                                                    {})]
    (is (str/includes? summary "/e/commands/a"))
    (is (str/includes? (str/join "\n" advice) "umask 022"))))

(deftest a-missing-asset-names-the-closest-one-as-a-template
  (let [probes {:assets (fn [repo tag]
                          (is (= ["ulyssa/iamb" "v0.13.1"] [repo tag]))
                          [{:name "iamb-0.13.1-x86_64-unknown-linux-musl.tar.gz"}
                           {:name "iamb-0.13.1-aarch64-unknown-linux-gnu.tar.gz"}
                           {:name "SHA256SUMS"}])}
        d (diagnose/diagnose (ex-info "GET … returned 404"
                                      {:breto/problem :http-status :status 404 :stage :download
                                       :url "https://github.com/ulyssa/iamb/releases/download/v0.13.1/iamb-x86_64-unknown-linux-musl.tgz"
                                       :source {:github "ulyssa/iamb"} :tag "v0.13.1" :version "0.13.1"
                                       :asset "iamb-x86_64-unknown-linux-musl.tgz"})
                             probes)]
    (is (= :download (:stage d)))
    (is (str/includes? (str/join (:facts d)) "iamb-0.13.1-x86_64-unknown-linux-musl.tar.gz"))
    (is (str/includes? (str/join (:advice d)) "\"iamb-{version}-x86_64-unknown-linux-musl.tar.gz\""))
    (is (str/includes? (str/join (:advice d)) ":history"))))

(deftest a-moved-repository-is-detected
  (is (str/includes? (advice {:breto/problem :http-status :status 406 :stage :resolve
                              :url "https://github.com/ellie/atuin/releases/latest"
                              :source {:github "ellie/atuin"}}
                             {:repo (fn [_] {:full_name "atuinsh/atuin"})})
                     "{:github \"atuinsh/atuin\"}")))

(deftest a-vanished-repository-is-detected
  (is (str/includes? (:summary (diagnose/diagnose (ex-info "x" {:breto/problem :http-status :status 404 :stage :resolve
                                                               :url "u" :source {:github "gone/away"}})
                                                  {:repo (fn [_] (throw (ex-info "404" {:breto/problem :http-status :status 404})))}))
                     "does not exist")))

(deftest a-failed-repository-lookup-does-not-claim-the-repository-is-gone
  (doseq [failure [(ex-info "403" {:breto/problem :http-status :status 403 :headers {"x-ratelimit-remaining" "0"}})
                   (ex-info "network" {:breto/problem :network :exception "connect"})
                   (ex-info "500" {:breto/problem :http-status :status 500})
                   (RuntimeException. "boom")]]
    (let [d (diagnose/diagnose (ex-info "x" {:breto/problem :http-status :status 404 :stage :resolve
                                             :url "u" :source {:github "a/b"}})
                               {:repo (fn [_] (throw failure))})]
      (is (not (str/includes? (:summary d) "does not exist")) (ex-message failure))
      (is (not (str/includes? (str/join (:advice d)) ":source")) (ex-message failure)))))

(defn- github-refusal [status headers body]
  (diagnose/diagnose (ex-info "x" (cond-> {:breto/problem :http-status :status status :stage :resolve
                                           :url "https://api.github.com/repos/bridgecrewio/checkov/releases?per_page=100"
                                           :headers headers}
                                    body (assoc :body body)))
                     {}))

(deftest a-used-up-rate-limit-recommends-a-token
  (let [d (github-refusal 403 {"x-ratelimit-remaining" "0" "x-ratelimit-reset" "1793145600"} nil)]
    (is (str/includes? (:summary d) "rate limit is used up"))
    (is (some #(str/includes? % "2026-") (:facts d)))
    (is (str/includes? (str/join (:advice d)) "GITHUB_TOKEN"))))

(deftest a-429-with-no-requests-left-is-the-used-up-limit
  (is (str/includes? (:summary (github-refusal 429 {"x-ratelimit-remaining" "0"} nil)) "rate limit is used up")))

(deftest a-403-with-requests-left-is-not-a-used-up-limit
  (testing "the headers of the checkov listing refused in packages CI on 2026-12-01"
    (let [d (github-refusal 403 {"x-ratelimit-limit" "5000" "x-ratelimit-remaining" "4989" "x-ratelimit-used" "11"
                                 "x-ratelimit-resource" "core" "x-ratelimit-reset" "1796114754"}
                            nil)]
      (is (not (str/includes? (:summary d) "used up")))
      (is (not (str/includes? (:summary d) "secondary")))
      (is (= "GitHub's API refused the request without saying why." (:summary d)))
      (is (some #{"The core limit had 4989 requests left of 5000, 11 used."} (:facts d)))
      (is (some #(str/includes? % "resets at 2026-12-01T08:45:54Z") (:facts d)))
      (is (not (str/includes? (str/join (:advice d)) "GITHUB_TOKEN")))
      (is (str/includes? (str/join (:advice d)) "waiting does not help"))))
  (testing "GitHub's message is the summary"
    (let [d (github-refusal 403 {"x-ratelimit-remaining" "4989"}
                            "{\"message\":\"Although you appear to have the correct authorization credentials, the `x` organization has an IP allow list enabled.\",\"documentation_url\":\"https://docs.github.com\"}")]
      (is (= "GitHub's API refused the request: Although you appear to have the correct authorization credentials, the `x` organization has an IP allow list enabled."
             (:summary d)))))
  (testing "a body that is not JSON is shown as it came"
    (is (= "GitHub's API refused the request: Forbidden." (:summary (github-refusal 403 {} "Forbidden")))))
  (testing "escaped quotes in the message are unescaped"
    (is (str/includes? (:summary (github-refusal 403 {} "{\"message\":\"say \\\"no\\\"\"}")) "say \"no\""))))

(deftest a-retry-after-is-the-secondary-limit
  (let [d (github-refusal 403 {"x-ratelimit-remaining" "4000" "retry-after" "60"} nil)]
    (is (str/includes? (:summary d) "secondary rate limit"))
    (is (some #{"The server asked to wait 60 seconds before retrying."} (:facts d)))
    (is (str/includes? (str/join (:advice d)) "Wait 60 seconds"))
    (is (str/includes? (str/join (:advice d)) ":delay"))
    (is (not (str/includes? (str/join (:advice d)) "GITHUB_TOKEN"))))
  (testing "as an HTTP date"
    (is (str/includes? (str/join (:advice (github-refusal 429 {"retry-after" "Tue, 01 Dec 2026 08:00:00 GMT"} nil)))
                       "Wait until Tue, 01 Dec 2026 08:00:00 GMT"))))

(deftest a-message-naming-the-secondary-limit-is-the-secondary-limit
  (let [d (github-refusal 403 {"x-ratelimit-remaining" "4000"}
                          "{\"message\":\"You have exceeded a secondary rate limit. Please wait a few minutes before you try again.\"}")]
    (is (str/includes? (:summary d) "secondary rate limit"))
    (is (some #(str/includes? % "You have exceeded a secondary rate limit") (:facts d)))
    (is (str/includes? (str/join (:advice d)) "at least a minute"))))

(deftest a-refusal-elsewhere-shows-what-the-server-said
  (let [d (diagnose/diagnose (ex-info "x" {:breto/problem :http-status :status 403 :stage :download
                                           :url "https://example.org/a.tar.gz" :headers {} :body "Access denied"})
                             {})]
    (is (= "The request was refused with status 403." (:summary d)))
    (is (some #{"The server said: Access denied"} (:facts d)))))

(deftest tag-prefix-mismatches-suggest-a-prefix
  (is (= "mimir-" (diagnose/suggest-tag-prefix "mimir-3.2.3")))
  (is (= "kustomize/v" (diagnose/suggest-tag-prefix "kustomize/v5.8.3")))
  (is (str/includes? (advice {:breto/problem :tag-prefix :tag "mimir-3.2.3" :tag-prefix "v"} {})
                     ":tag-prefix \"mimir-\"")))

(deftest missing-binaries-suggest-strip-or-bins
  (testing "the binary sits one directory deeper"
    (is (= 1 (diagnose/suggest-strip ["eza-0.23/eza" "eza-0.23/LICENSE"] "eza" 0)))
    (is (str/includes? (advice {:breto/problem :path-missing :path "eza" :strip 0 :asset "eza.tar.gz"
                                :listing ["eza-0.23/eza" "eza-0.23/LICENSE"]} {})
                       ":strip 1")))
  (testing "the binary has another name"
    (is (str/includes? (advice {:breto/problem :path-missing :path "yq" :strip 0 :asset "yq.tar.gz"
                                :listing ["yq.1" "yq_linux_amd64" "install-man-page.sh"]} {})
                       "{\"yq\" \"yq_linux_amd64\"}"))))

(deftest missing-checksums-point-at-checksum-like-assets
  (is (str/includes? (advice {:breto/problem :no-checksum :source {:github "a/tool"} :repo "a/tool"
                              :tag "v1.0.0" :version "1.0.0" :asset "tool_linux.tar.gz"}
                             {:assets (fn [_ _] [{:name "tool_linux.tar.gz"} {:name "tool_1.0.0_checksums.txt"}])})
                     "Set :checksum to \"tool_{version}_checksums.txt\"")))

(deftest unverifiable-installs-suggest-a-history-entry
  (let [text (advice {:breto/problem :no-checksum :source {:github "a/tool"} :repo "a/tool"
                      :tag "v0.4.0" :version "0.4.0" :asset "tool.tar.gz"}
                     {:assets (fn [_ _] [{:name "tool.tar.gz"}])})]
    (is (str/includes? text "{:before \"0.4.1\" :verify false}"))
    (is (str/includes? text "--no-verify"))
    (is (not (str/includes? text "Set :checksum")))))

(deftest assets-missing-from-a-fresh-release-are-taken-as-still-uploading
  (let [data {:breto/problem :http-status :status 404 :stage :download :source {:github "VSCodium/vscodium"}
              :repo "VSCodium/vscodium" :tag "1.143.17232" :version "1.143.17232"
              :asset "VSCodium-linux-x64-1.143.17232.tar.gz"
              :url "https://github.com/VSCodium/vscodium/releases/download/1.143.17232/VSCodium-linux-x64-1.143.17232.tar.gz"}
        probes (fn [published now]
                 {:assets (fn [_ _] [{:name "vscodium-reh-linux-x64-1.143.17232.tar.gz"}])
                  :published (fn [_ _] published)
                  :now (constantly (java.time.Instant/parse now))})
        fresh (diagnose/diagnose (ex-info "404" data) (probes "2026-10-28T08:54:31Z" "2026-10-28T09:25:00Z"))
        old (diagnose/diagnose (ex-info "404" data) (probes "2026-10-25T08:54:31Z" "2026-10-28T09:25:00Z"))]
    (is (str/ends-with? (:summary fresh) "it was published 30 minutes ago."))
    (is (str/starts-with? (first (:advice fresh)) "Upstream may still be uploading its builds."))
    (is (not (str/includes? (:summary old) "published")))
    (is (not-any? #(str/includes? % "still uploading") (:advice old)))
    (testing "a release published hours ago"
      (is (str/includes? (:summary (diagnose/diagnose (ex-info "404" data) (probes "2026-10-28T02:00:00Z" "2026-10-28T09:25:00Z")))
                         "published 7 hours ago")))))

(deftest rejected-tokens-are-named
  (let [d (diagnose/diagnose (ex-info "x" {:breto/problem :http-status :status 401 :stage :verify
                                           :url "https://api.github.com/repos/a/b/releases/tags/v1"})
                             {})]
    (is (= "GitHub's API rejected the token breto sent." (:summary d)))
    (is (some #(str/includes? % "expired") (:advice d)))))

(deftest checksum-mismatches-warn-against-bypassing
  (is (str/includes? (advice {:breto/problem :checksum-mismatch :asset "a" :expected "0" :actual "1"} {})
                     "Do not bypass")))

(deftest checksum-patterns-that-miss-or-repeat-say-to-adjust-the-match
  (let [missing (diagnose/diagnose (ex-info "failed" {:breto/problem :checksum-entry-missing :asset "a.zip"
                                                       :url "https://example.org/r.xml" :pattern "<url>\\Qa.zip\\E</url>"})
                                   {})
        ambiguous (diagnose/diagnose (ex-info "failed" {:breto/problem :checksum-ambiguous :asset "a.zip"
                                                         :checksum-url "https://example.org/r.xml" :pattern "([0-9a-f]{40})"
                                                         :entries ["aa" "bb"]})
                                     {})]
    (is (str/includes? (:summary missing) "pattern"))
    (is (some #(str/includes? % "https://example.org/r.xml") (:facts missing)))
    (is (str/includes? (str/join "\n" (:advice missing)) ":match"))
    (is (str/includes? (:summary ambiguous) "more than once"))
    (is (some #(str/includes? % "aa, bb") (:facts ambiguous)))
    (is (str/includes? (str/join "\n" (:advice ambiguous)) ":match"))))

(deftest missing-compressors-are-named
  (is (str/includes? (advice {:breto/problem :unpack-failed :file "x.tar.xz"
                              :stderr "tar (child): xz: Cannot exec: No such file or directory"} {})
                     "Install xz")))

(deftest unknown-packages-suggest-similar-names
  (is (str/includes? (str/join (:facts (diagnose/diagnose (ex-info "x" {:breto/problem :unknown-package :package "kubectl-netshot"
                                                                         :known ["kubectl" "kubectl-netshoot" "helm"]})
                                                          {})))
                     "kubectl-netshoot")))

(deftest failing-probes-never-hide-the-diagnosis
  (let [d (diagnose/diagnose (ex-info "GET x returned 404" {:breto/problem :http-status :status 404 :stage :download
                                                            :url "x" :source {:github "a/b"} :tag "v1" :asset "b"})
                             {:assets (fn [_ _] (throw (Exception. "offline")))})]
    (is (str/includes? (:summary d) "no asset named b"))))

(deftest unexpected-exceptions-still-get-advice
  (let [d (diagnose/diagnose (NullPointerException. "boom") {})]
    (is (= "boom" (:message d)))
    (is (str/includes? (str/join (:advice d)) "--debug"))))

(deftest reports-summarise-and-explain-failures
  (let [text (report/render {:command "update"
                             :results [{:package "kind" :version "0.33.0" :status :current}
                                       {:package "helm" :version "4.3.2" :status :installed}
                                       {:package "iamb" :version "0.13.1" :status :failed
                                        :diagnosis {:message "GET u returned 404" :stage :download
                                                    :summary "The release has no asset named a."
                                                    :facts ["Closest assets: b"] :advice ["Set :asset to \"b\"."]}}]})]
    (is (str/includes? text "[OK] helm 4.3.2 installed"))
    (is (str/includes? text "[FAIL] iamb 0.13.1 (download)"))
    (is (str/includes? text "  - Set :asset to \"b\"."))
    (is (str/ends-with? text "breto update: 1 up to date, 1 installed, 1 failed"))))

(deftest platform-spellings-count-as-equal
  (is (= ["go-jsonnet_0.22.0_linux_amd64.tar.gz"]
         (diagnose/closest "go-jsonnet_Linux_x86_64.tar.gz"
                           ["go-jsonnet_0.22.0_linux_386.tar.gz" "go-jsonnet_0.22.0_linux_amd64.tar.gz"
                            "go-jsonnet_0.22.0_linux_arm64.tar.gz"]
                           1)))
  (is (= ["tool-aarch64-apple-darwin.zip"]
         (diagnose/closest "tool-arm64-macos.zip" ["tool-x86_64-apple-darwin.zip" "tool-aarch64-apple-darwin.zip"] 1))))

(deftest pem-files-count-as-signature-like-assets
  (let [d (diagnose/diagnose (ex-info "x" {:breto/problem :bundle-missing :package "p" :version "1" :bundle "p.sigstore.json"
                                            :assets ["p" "cert.pem" "README"]})
                             {})]
    (is (some #(str/includes? % "cert.pem") (:facts d)))))

(deftest project-file-problems-are-explained
  (let [invalid (diagnose/diagnose (ex-info "x" {:breto/problem :invalid-project :file "/p/.breto.edn"
                                                  :problems [":packages must be a non-empty vector"]})
                                   {})
        missing (diagnose/diagnose (ex-info "x" {:breto/problem :no-project :dir "/p"}) {})]
    (is (str/includes? (:summary invalid) "/p/.breto.edn"))
    (is (some #(str/includes? % ":packages must be") (:facts invalid)))
    (is (str/includes? (:summary missing) "/p"))
    (is (not-any? #(str/includes? % "Please report") (concat (:advice invalid) (:advice missing))))))

(deftest missing-toolchains-name-the-package-that-provides-them
  (doseq [[problem provider] {:uv-missing "uv" :go-missing "go" :cargo-missing "rustup"
                              :npm-missing "node" :ghcup-missing "ghcup" :coursier-missing "coursier"}]
    (let [{:keys [summary advice]} (diagnose/diagnose (ex-info "x" {:breto/problem problem :package "alpha"}) {})]
      (is (str/includes? summary "alpha"))
      (is (some #(str/includes? % (str "breto install " provider)) advice)))))

(deftest every-problem-breto-throws-has-an-explanation
  (let [thrown (->> (file-seq (java.io.File. "src"))
                    (filter #(str/ends-with? (str %) ".clj"))
                    (mapcat #(re-seq #":breto/problem :([a-z0-9-]+)" (slurp %)))
                    (map (comp keyword second))
                    (remove #{:hook})
                    set)]
    (is (seq thrown))
    (doseq [p thrown]
      (is (contains? (methods diagnose/explain) p) (str p " has no explanation")))))

(deftest a-failed-build-names-its-tool-and-the-end-of-its-output
  (let [d (diagnose/diagnose (ex-info "x" {:breto/problem :cargo-failed :package "foo" :command ["cargo" "install"] :output "error: linker failed"}) {})]
    (is (str/includes? (:summary d) "cargo failed to build foo"))
    (is (some #(str/includes? % "error: linker failed") (:facts d)))))

(deftest a-link-inside-a-version-is-named
  (let [d (diagnose/diagnose (ex-info "x" {:breto/problem :link-in-tree :path "/store/tool/1.0.0/.breto" :root "/store/tool/1.0.0"}) {})]
    (is (str/includes? (:summary d) "/store/tool/1.0.0/.breto"))))

(deftest a-hash-only-a-newer-breto-verifies-says-to-update-breto
  (let [e (try (checksum/known-kind! {:sha256 "ab" :hash-kind "invented"} "tool" "1.2" {}) nil
               (catch clojure.lang.ExceptionInfo e e))
        {:keys [message summary facts advice]} (diagnose/diagnose e {})]
    (is (= "this breto cannot verify the lock entry of tool 1.2; run breto update breto" message))
    (is (str/includes? summary "newer breto"))
    (is (some #(str/includes? % "invented") facts))
    (is (some #(str/includes? % "breto update breto") advice)))
  (is (nil? (checksum/known-kind! {:sha256 "ab"} "tool" "1.2" {}))))

(deftest a-breto-that-did-not-take-over-names-the-way-back
  (let [explain #(diagnose/diagnose (ex-info "x" (merge {:breto/problem :takeover-failed :version "2" :program "/s/breto/2/breto" :command "update"
                                                         :previous {:version "1" :file "/s/breto/1/breto"}} %)) {})]
    (is (some #(str/includes? % "/s/breto/1/breto use breto 1") (:advice (explain {:exit 3}))))
    (is (= ["Program: /s/breto/2/breto" "Exit code: 3"] (:facts (explain {:exit 3}))))
    (is (= ["Program: /s/breto/2/breto" "Error: no such file"] (:facts (explain {:error "no such file"}))))))
