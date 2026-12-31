;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.released-test
  (:require [babashka.fs :as fs]
            [breto.pinned :as pinned :refer [at]]
            [breto.released :as released]
            [breto.support :as s]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [are deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(def ^:private tik "metio/tik")

(def ^:private table (pinned/table {tik "2.0.0"}))

(defn- tik-package [& [more]]
  (s/normalize (merge {:name "tik" :source {:github tik} :tag-prefix "" :asset "tik"} more)))

(defn- entry [{:keys [tag sums]}]
  {[tik tag "SHA256SUMS"] sums})

(defn- problem
  "The data of the refusal `f` throws, or what it returns."
  [f]
  (try (f) (catch clojure.lang.ExceptionInfo e (ex-data e))))

(defn- look
  "What the manifests of `io` say about `version` of tik: the sequence that
  lists it, or the problem."
  [io version]
  (let [pkg (tik-package)
        release {:tag version :version version}
        found (problem #(released/listed! io pkg version (released/required io pkg release)))]
    (or (:sequence (when-not (:breto/problem found) found)) (:breto/problem found))))

(defn- opened
  "The channel releases whose manifest was downloaded, in order."
  [requests]
  (keep #(second (re-matches #"https://github.com/metio/channel/releases/download/([^/]+)/manifest" %)) requests))

;; Signatures

(def ^:private signed
  (delay (let [read #(fs/read-all-bytes (fs/path "test/fixtures/manifest" %))]
           {:keys (edn/read-string (slurp "test/fixtures/manifest/keys.edn"))
            :message (read "manifest")
            :composite (read "manifest.mldsa87-p384.sig")
            :slh-dsa (read "manifest.slh-dsa-sha2-256s.sig")})))

(defn- flipped [content]
  (let [copy (aclone ^bytes content)]
    (aset-byte copy 30 (byte (bit-xor 1 (aget copy 30))))
    copy))

(deftest both-signatures-of-one-pinned-pair-are-needed
  (let [{[signer other] :keys :keys [message composite slh-dsa]} @signed
        none (byte-array 0)]
    (is (true? (released/verify [signer] message composite slh-dsa)))
    (is (true? (released/verify [other signer] message composite slh-dsa)) "any pinned pair counts")
    (are [case pairs message composite slh-dsa] (false? (released/verify pairs message composite slh-dsa))
      "no pair" [] message composite slh-dsa
      "another pair" [other] message composite slh-dsa
      "a changed byte" [signer] (flipped message) composite slh-dsa
      "no composite signature" [signer] message none slh-dsa
      "no SLH-DSA signature" [signer] message composite none
      "exchanged signatures" [signer] message slh-dsa composite
      "a changed composite signature" [signer] message (flipped composite) slh-dsa
      "a changed SLH-DSA signature" [signer] message composite (flipped slh-dsa)
      "the halves of two pairs" [(assoc signer :slh-dsa (:slh-dsa other)) (assoc other :slh-dsa (:slh-dsa signer))]
      message composite slh-dsa)
    (testing "another context"
      (with-redefs [released/context "metio-release"]
        (is (false? (released/verify [signer] message composite slh-dsa)))))))

(deftest the-session-of-a-run-uses-the-built-in-table-and-the-real-verifier
  (is (= {:table breto.pins/table :verify released/verify} (dissoc (released/session) :state))))

;; Rows

(defn- row [table pkg version & [release]]
  (let [found (problem #(released/required {:manifests (pinned/session table)} pkg
                                           (merge {:tag version :version version} release)))]
    (or (:breto/problem found) (some-> found (select-keys [:repository :tag :checksums]) vals vec))))

(deftest the-row-follows-the-definition-of-the-version
  (are [case expected definition version] (= expected (row table (tik-package definition) version))
    "the pinned repository" [tik "2.1.0" "SHA256SUMS"] {} "2.1.0"
    ":since itself" [tik "2.0.0" "SHA256SUMS"] {} "2.0.0"
    "below :since" nil {} "1.9.0"
    "another case" [tik "2.1.0" "SHA256SUMS"] {:source {:github "Metio/TIK"}} "2.1.0"
    "another repository" nil {:source {:github "acme/tik"}} "2.1.0"
    "a pinned download of another source" [tik "2.1.0" "SHA256SUMS"]
    {:source {:text "https://example.org/v" :match "(.+)"} :url "https://GitHub.com/Metio/tik/releases/download/{version}/tik"} "2.1.0"
    "another host serving the same release" [tik "2.1.0" "SHA256SUMS"]
    {:source {:github "acme/tik"} :url "https://redirect.github.com/metio/tik/releases/download/{version}/tik"} "2.1.0"
    "a percent-encoded path" [tik "2.1.0" "SHA256SUMS"]
    {:source {:text "https://example.org/v" :match "(.+)"} :url "https://github.com/%6detio/t%69k/releases/download/{version}/tik"} "2.1.0"
    "a path through another repository" [tik "2.1.0" "SHA256SUMS"]
    {:source {:github "acme/tik"} :url "https://github.com/acme/../metio//tik/releases/download/{version}/tik"} "2.1.0"
    "the latest download" :manifest-source
    {:source {:text "https://example.org/v" :match "(.+)"} :url "https://github.com/metio/tik/releases/latest/download/tik"} "2.1.0"
    "a raw file" :manifest-source {:source {:github "acme/tik"} :url "https://github.com/metio/tik/raw/main/tik"} "2.1.0"
    "a history entry with a pinned source" [tik "2.1.0" "SHA256SUMS"]
    {:source {:github "acme/tik"} :history [{:before "3" :source {:github tik}}]} "2.1.0"
    "a history entry leaving the pinned source" nil {:history [{:before "3" :source {:github "acme/tik"}}]} "2.1.0"
    "an unsigned registry" [tik "2.1.0" "SHA256SUMS"] {:signature nil} "2.1.0"))

(deftest a-rolling-release-of-a-pinned-repository-is-refused
  (is (= :manifest-source (row table (tik-package {:source {:github tik :tag "nightly"} :asset "tik-{version}"}) "2.1.0" {:tag "nightly"}))))

(deftest a-faulty-table-refuses-its-repositories-only
  (let [faulty (assoc table :keys [])]
    (is (= :manifest-pins (row faulty (tik-package) "2.1.0")))
    (is (= :manifest-pins (row faulty (tik-package) "1.0.0")))
    (is (nil? (row faulty (tik-package {:source {:github "acme/tik"}}) "2.1.0")))))

(deftest the-checksum-file-is-named-by-the-row
  (let [table (assoc-in table [:repositories tik :checksums] "tik_{version}_SUMS")]
    (is (= [tik "2.1.0" "tik_2.1.0_SUMS"] (row table (tik-package {:checksum "other"}) "2.1.0")))))

(deftest an-io-without-a-session-uses-the-built-in-table
  (is (nil? (released/required {} (tik-package) {:tag "2.1.0" :version "2.1.0"}))))

;; The covering manifest

(deftest the-lowest-manifest-at-or-after-the-publication-covers-a-release
  (let [[a b c :as releases] [(pinned/release "2.1.0" (at 2 5) "tik") (pinned/release "2.2.0" (at 3) "tik")
                              (pinned/release "2.3.0" (at 3 1) "tik")]
        io (pinned/io (pinned/world {tik (conj releases (pinned/release "2.4.0" (at 9) "tik"))}
                                    [(pinned/channel-release 1 (at 1) {}) (pinned/channel-release 2 (at 2) {})
                                     (pinned/channel-release 3 (at 3) (merge (entry a) (entry b)))
                                     (pinned/channel-release 4 (at 4) (entry c))])
                      table)]
    (is (= 3 (look io "2.1.0")) "before an instant")
    (is (= 3 (look io "2.2.0")) "on it")
    (is (= 4 (look io "2.3.0")) "after it")
    (is (= :manifest-waiting (look io "2.4.0")))))

(deftest a-release-its-covering-manifest-omits-stays-out
  (let [a (pinned/release "2.1.0" (at 2) "tik")
        io (pinned/io (pinned/world {tik [a]} [(pinned/channel-release 1 (at 3) {}) (pinned/channel-release 2 (at 4) (entry a))]) table)]
    (is (= :manifest-unlisted (look io "2.1.0")) "a later manifest listing it changes nothing")))

(deftest a-manifest-published-after-the-release-may-not-cover-it-yet
  (let [a (pinned/release "2.1.0" (at 2 6) "tik")
        requests (atom [])
        io (pinned/io (pinned/world {tik [a]} [(pinned/channel-release 1 (at 2) {} {:published (at 2 12)})
                                               (pinned/channel-release 2 (at 3) (entry a) {:published (at 3 12)})])
                      table requests)]
    (is (= 2 (look io "2.1.0")))
    (is (= ["manifest-1" "manifest-2"] (opened @requests)))))

(deftest only-complete-final-releases-with-a-sequence-count
  (let [a (pinned/release "2.1.0" (at 2) "tik")
        good (pinned/channel-release 2 (at 3) (entry a))]
    (doseq [[case other] {"a draft" (assoc good :draft true) "a prerelease" (assoc good :prerelease true)
                          "a missing signature" (update good :assets dissoc "manifest.slh-dsa-sha2-256s.sig")
                          "another tag" (assoc good :tag "manifest-02") "no manifest tag" (assoc good :tag "v2")}]
      (is (= :manifest-waiting (look (pinned/io (pinned/world {tik [a]} [(pinned/channel-release 1 (at 1) {}) other]) table) "2.1.0"))
          case))))

(deftest the-first-valid-release-of-a-sequence-counts
  (let [a (pinned/release "2.1.0" (at 2) "tik")
        plain #(pinned/channel-release 1 (at 3) (entry a) %)
        again #(pinned/channel-release 1 (at 3) {} (merge {:tag "manifest-1.1"} %))
        look (fn [& manifests] (look (pinned/io (pinned/world {tik [a]} manifests) table) "2.1.0"))]
    (is (= 1 (look (plain {}) (again {}))))
    (is (= 1 (look (again {}) (plain {}))) "whatever the order of publication")
    (is (= :manifest-unlisted (look (plain {:signer 9}) (again {}))) "an invalid one is passed over")
    (is (= :manifest-waiting (look (pinned/channel-release 1 (at 1) {} {:published (at 3)})
                                   (pinned/channel-release 1 (at 4) (entry a) {:tag "manifest-1.1"})))
        "a second one is no manifest, even where the first covers nothing")))

(deftest a-manifest-has-to-carry-the-sequence-of-its-tag-and-parse
  (let [a (pinned/release "2.1.0" (at 2) "tik")
        look (fn [more] (look (pinned/io (pinned/world {tik [a]} [(pinned/channel-release 1 (at 3) (entry a) more)]) table) "2.1.0"))]
    (is (= :manifest-unverified (look {:text (pinned/manifest 2 (at 3) (entry a))})))
    (is (= :manifest-unverified (look {:text "nonsense"})))
    (testing "one over the size limit is never parsed"
      (let [text (apply str (repeat 1048577 "x"))
            io (pinned/io (pinned/world {tik [a]} [(pinned/channel-release 1 (at 3) (entry a) {:text text})]) table)
            pkg (tik-package)
            release {:tag "2.1.0" :version "2.1.0"}]
        (is (= {"manifest-1" "an asset is larger than 1048576 bytes"}
               (:invalid (problem #(released/listed! io pkg "2.1.0" (released/required io pkg release))))))))))

(deftest one-damaged-manifest-is-passed-over-and-three-end-the-search
  (let [a (pinned/release "2.1.0" (at 2) "tik")
        requests (atom [])
        io (fn [bad] (reset! requests [])
             (pinned/io (pinned/world {tik [a]} (concat (for [n (range 1 (inc bad))] (pinned/channel-release n (at (+ 2 n)) {} {:signer 9}))
                                                        [(pinned/channel-release (inc bad) (at 20) (entry a))]))
                        table requests))]
    (is (= 2 (look (io 1) "2.1.0")))
    (is (= 3 (look (io 2) "2.1.0")))
    (is (= :manifest-unverified (look (io 3) "2.1.0")))
    (is (= 3 (count (opened @requests))))))

(deftest a-channel-weeks-late-ends-the-search-at-sixteen
  (let [a (pinned/release "2.1.0" (at 30) "tik")
        requests (atom [])
        ;; every manifest is published on day 40, with instants from day 10 on
        io (pinned/io (pinned/world {tik [a]} (for [n (range 1 31)] (pinned/channel-release n (at (+ 9 n)) {} {:published (at 40 n)})))
                      table requests)]
    (is (= :manifest-unverified (look io "2.1.0")))
    (is (= 16 (count (opened @requests))))))

(deftest the-channel-is-read-page-by-page-and-once
  (let [old (pinned/release "2.1.0" (at 5) "tik")
        new (pinned/release "2.2.0" (at 249) "tik")
        requests (atom [])
        io (pinned/io (pinned/world {tik [old new]} (for [n (range 1 251)]
                                                      (pinned/channel-release n (at n) (merge (when (= n 5) (entry old)) (when (= n 249) (entry new))))))
                      table requests)
        listings #(count (filter (fn [url] (str/includes? url "metio/channel/releases?")) @requests))]
    (is (= 249 (look io "2.2.0")))
    (is (= 1 (listings)))
    (is (= 5 (look io "2.1.0")))
    (is (= 3 (listings)))
    (is (= 5 (look io "2.1.0")))
    (is (= 3 (listings)))
    (is (= ["manifest-249" "manifest-5"] (opened @requests)) "no manifest in between is opened, and none twice")))

(deftest the-search-agrees-with-one-over-every-manifest
  (let [random (java.util.Random. 7)
        hours #(at 1 %)]
    (dotimes [_ 6]
      (let [instants (reductions + (repeatedly 60 #(+ 12 (.nextInt random 24))))
            late (inc (.nextInt random 60))
            invalid (set (filter (fn [_] (zero? (.nextInt random 20))) (range 1 61)))
            releases (for [i (range 25)] (pinned/release (str "2." i ".0") (hours (.nextInt random (last instants))) "tik"))
            covering (fn [{:keys [published]}]
                       (first (keep-indexed (fn [i h] (when (and (not (invalid (inc i))) (<= 0 (compare (hours h) published))) (inc i))) instants)))
            by-sequence (group-by covering releases)
            io (pinned/io (pinned/world {tik (sort-by :published releases)}
                                        (map-indexed (fn [i h]
                                                       (pinned/channel-release (inc i) (hours h) (into {} (map entry) (by-sequence (inc i)))
                                                                               {:published (hours (+ h (.nextInt random late)))
                                                                                :signer (if (invalid (inc i)) 9 1)}))
                                                     instants))
                          table)]
        (doseq [release releases :when (covering release)]
          (is (= (covering release) (look io (:tag release)))))))))

(deftest a-channel-that-cannot-be-reached-is-an-error-of-its-own
  (let [world (pinned/world {tik [(pinned/release "2.1.0" (at 2) "tik")]} [])
        world (update world :texts dissoc "https://api.github.com/repos/metio/channel/releases?per_page=100&page=1")]
    (is (= :http-status (look (pinned/io world table) "2.1.0")))))

;; The newest covered release

(defn- newest [io & [opts more]]
  (let [found (problem #(released/newest (tik-package more) io opts))]
    (or (:breto/problem found) (select-keys found [:version :pending :kept?]))))

(deftest the-newest-listed-release-is-chosen-and-a-newer-one-waits
  (let [a (pinned/release "2.1.0" (at 2) "tik")
        b (pinned/release "2.2.0" (at 5) "tik")
        world (pinned/world {tik [a b]} [(pinned/channel-release 1 (at 3) (entry a))])
        io #(pinned/io world table)
        pending {:version "2.2.0" :instant (at 3)}]
    (is (= {:version "2.1.0" :pending pending} (newest (io))))
    (is (= {:version "2.1.0" :pending pending} (newest (io) {:active "2.0.0" :recorded? true})))
    (is (= {:version "2.1.0" :pending pending} (newest (io) {:active "2.1.0" :recorded? true})))
    (testing "a newer active version stays"
      (is (= {:version "2.2.0" :pending pending :kept? true} (newest (io) {:active "2.2.0"})))
      (is (= {:version "2.3.0" :kept? true} (newest (io) {:active "2.3.0"}))))
    (testing "unless it is revoked"
      (is (= {:version "2.1.0"} (newest (io) {:active "2.2.0"} {:revoked {"2.2.0" "leaked"}}))))
    (testing ":skip and :revoked name releases that are never chosen"
      (is (= :manifest-waiting (newest (io) nil {:skip ["2.1.0"]}))))))

(deftest nothing-below-since-is-chosen
  (let [old (pinned/release "1.9.0" (at 4) "tik" {:latest true})
        a (pinned/release "2.1.0" (at 2) "tik")
        manifests [(pinned/channel-release 1 (at 3) (entry a)) (pinned/channel-release 2 (at 5) (entry old))]]
    (is (= {:version "2.1.0"} (newest (pinned/io (pinned/world {tik [a old]} manifests) table))))
    (is (= :manifest-waiting (newest (pinned/io (pinned/world {tik [old]} manifests) table))))
    (testing "an active one below it stays, and waits for nothing"
      (is (= {:version "1.9.0" :kept? true} (newest (pinned/io (pinned/world {tik [old]} manifests) table) {:active "1.9.0"}))))))

(deftest a-release-whose-definition-names-another-repository-is-not-chosen
  (let [a (pinned/release "2.1.0" (at 2) "tik")
        io (pinned/io (pinned/world {tik [a]} [(pinned/channel-release 1 (at 3) (entry a))]) table)]
    (is (= :manifest-waiting (newest io nil {:history [{:before "2.2.0" :source {:github "acme/tik"}}]})))))

(deftest an-unlisted-release-is-passed-over
  (let [a (pinned/release "2.1.0" (at 2) "tik")
        b (pinned/release "2.2.0" (at 2 1) "tik")
        io #(pinned/io (pinned/world {tik %} [(pinned/channel-release 1 (at 3) (entry a))]) table)]
    (is (= {:version "2.1.0" :pending {:version "2.2.0" :instant (at 3)}} (newest (io [a b]))))
    (is (= :manifest-unlisted (newest (io [b]))))))

(deftest after-a-change-of-keys-the-last-trusted-manifest-decides
  (let [releases (for [n (range 1 200)] (pinned/release (str "2." n ".0") (at n 1) "tik"))
        manifests (for [n (range 1 200)]
                    (pinned/channel-release n (at n 2) (entry (nth releases (dec n))) {:signer (if (< n 120) 1 2)}))
        requests (atom [])
        world (pinned/world {tik releases} manifests)]
    (is (= {:version "2.119.0" :pending {:version "2.199.0" :instant (at 119 2)}} (newest (pinned/io world table requests))))
    (is (> 15 (count (opened @requests))))
    (is (= {:version "2.199.0"} (newest (pinned/io world (pinned/table {tik "2.0.0"} 1 2)))))
    (is (= :manifest-unverified (newest (pinned/io world (pinned/table {tik "2.0.0"} 3)))))
    (is (= :manifest-unverified (look (pinned/io world table) "2.150.0")))))

(deftest a-source-without-a-listing-offers-one-release
  (let [a (pinned/release "2.1.0" (at 2) "tik")
        old (pinned/release "1.9.0" (at 2) "tik")
        world (pinned/world {tik [old a]} [(pinned/channel-release 1 (at 3) (entry a))])
        choose (fn [version & [opts]]
                 (newest (pinned/io (assoc-in world [:texts "https://example.org/v"] version) table) opts
                         {:source {:text "https://example.org/v" :match "(\\S+)"}
                          :url "https://github.com/metio/tik/releases/download/{version}/tik"}))]
    (is (= {:version "2.1.0"} (choose "2.1.0")))
    (is (= :manifest-waiting (choose "1.9.0")))
    (is (= {:version "2.1.0" :kept? true} (choose "1.9.0" {:active "2.1.0"})))))

(deftest other-packages-choose-as-without-a-table
  (let [requests (atom [])
        io (pinned/io (pinned/world {"acme/tik" [(pinned/release "1.0.0" (at 2) "tik")]} []) table requests)]
    (is (= {:version "1.0.0"} (newest io nil {:source {:github "acme/tik"}})))
    (is (= ["https://github.com/acme/tik/releases/latest"] @requests))))

(deftest a-checksum-file-has-to-be-the-listed-one-and-name-the-asset
  (let [url "https://github.com/metio/tik/releases/download/2.1.0/SHA256SUMS"
        hash (str/join (repeat 64 "a"))
        ask (fn [text & [sha256]]
              (let [file (s/file! "sums" text)]
                (problem #(released/asset-hash! (s/fake-io {url file} {} (atom []))
                                                {:url url :sequence 1 :sha256 (or sha256 (s/sha256 file))}
                                                "tik" (s/path "got")))))]
    (is (= hash (ask (str hash "  tik\n"))))
    (is (= hash (ask (str hash " *./tik\n" (str/join (repeat 64 "b")) "  other\n"))))
    (is (= :manifest-digest (:breto/problem (ask (str hash "  tik\n") (str/join (repeat 64 "0"))))))
    (doseq [[case text] {"another asset" (str hash "  tik2\n") "a lone hash" (str hash "\n")
                         "an MD5 hash" (str (subs hash 32) "  tik\n") "a SHA-512 hash" (str hash hash "  tik\n")
                         "two hashes" (str hash "  tik\n" (str/join (repeat 64 "b")) "  tik\n")
                         "another directory" (str hash "  a/tik\n")}]
      (is (= :checksum-entry-missing (:breto/problem (ask text))) case))))
