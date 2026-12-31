;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.pinned-test
  "Whole commands of a breto that pins repositories, against a fake GitHub and
  release-manifest channel."
  (:require [babashka.fs :as fs]
            [breto.install :as install]
            [breto.lockfile :as lockfile]
            [breto.pinned :as pinned :refer [at]]
            [breto.platform :as platform]
            [breto.report :as report]
            [breto.store :as store]
            [breto.support :as s :refer [path]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(def ^:private tik "metio/tik")
(def ^:private table (pinned/table {tik "2.0.0"}))

(defn- entry [repository {:keys [tag sums]}]
  {[repository tag "SHA256SUMS"] sums})

(defn- define! [& [more]]
  (s/define! "tik" (merge {:source {:github tik} :tag-prefix "" :asset "tik" :checksum "SHA256SUMS"} more)))

(defn- tik-world
  "tik 1.9.0, 2.1.0 and 2.2.0; the one manifest, of day 3, lists 2.1.0, and
  2.2.0 is newer. `manifests` replaces the channel."
  [& [manifests]]
  (define!)
  (let [[old a b :as releases] [(pinned/release "1.9.0" (at 1) "tik") (pinned/release "2.1.0" (at 2) "tik")
                                (pinned/release "2.2.0" (at 5) "tik")]]
    (assoc (pinned/world {tik releases} (or manifests [(pinned/channel-release 1 (at 3) (entry tik a))]))
           :old old :a a :b b)))

(defn- run
  "Runs breto over `world` with a session of its own."
  [world args & [{:keys [requests config] :or {requests (atom [])}}]]
  (binding [*err* (java.io.StringWriter.)]
    (s/breto! (merge {:packages ["tik"]} config) args {:io (pinned/io world table requests)})))

(defn- active [] (store/current-version {:store (path "store")} "tik"))
(defn- recorded [version] (:manifest (store/read-meta {:store (path "store")} "tik" version)))

(defn- foreign
  "A platform other than the one running the tests."
  []
  (first (remove #{(platform/detect)} (sort platform/known))))

(defn- lock
  "Runs breto lock over a registry whose group pins tik at `version`."
  [world version platforms & args]
  (fs/create-dirs (path "shared"))
  (spit (path "shared" "@base.edn") (pr-str {:members [(str "tik@" version)]}))
  (run world (into ["lock" (path "shared") "--platforms" (str/join "," platforms)] args)
    {:config {:registries [(path "packages") (path "shared")]}}))

(def ^:private wait-line
  (str "[WAIT] tik 2.2.0 waits for a release manifest; the newest one is of " (at 3)))

(defn- tampered
  "`world` with other bytes as the checksum file of 2.1.0."
  [world text]
  (assoc-in world [:files "https://github.com/metio/tik/releases/download/2.1.0/SHA256SUMS"] (s/file! "tampered" text)))

(deftest install-takes-the-newest-listed-release-and-names-the-one-that-waits
  (let [{:keys [code out]} (run (tik-world) ["install" "tik"])]
    (is (= 0 code) out)
    (is (str/includes? out "[OK] tik 2.1.0 installed"))
    (is (str/includes? out wait-line))
    (is (= "2.1.0" (active)))
    (is (= 1 (recorded "2.1.0")))))

(deftest a-named-version-has-to-be-listed
  (let [world (tik-world)]
    (let [{:keys [code out]} (run world ["install" "tik@2.2.0"])]
      (is (= 1 code))
      (is (str/includes? out "tik 2.2.0 is newer than the newest release manifest") out)
      (is (str/includes? out (at 3)))
      (is (nil? (active))))
    (testing "pins name a version too"
      (is (= 1 (:code (run world ["update"] {:config {:pins {"tik" "2.2.0"}}})))))
    (testing "one below :since installs as without a manifest"
      (is (= 0 (:code (run world ["install" "tik@1.9.0"]))))
      (is (= "1.9.0" (active)))
      (is (nil? (recorded "1.9.0"))))
    (testing "and gives way to the newest listed one"
      (is (= 0 (:code (run world ["update"]))))
      (is (= "2.1.0" (active))))))

(deftest an-unlisted-release-is-refused
  (let [{:keys [code out]} (run (tik-world [(pinned/channel-release 1 (at 6) {})]) ["install" "tik@2.1.0"])]
    (is (= 1 code))
    (is (str/includes? out "does not list it, so it counts as never released") out)
    (is (str/includes? out "metio/tik/2.1.0/SHA256SUMS"))))

(deftest a-definition-cannot-turn-the-manifest-off
  (doseq [definition [{:verify false} {:history [{:before "9" :verify false}]} {:checksum nil}]]
    (let [world (tik-world)]
      (define! definition)
      (is (= 1 (:code (run world ["install" "tik@2.2.0"]))) (pr-str definition))
      (is (= 1 (:code (run (tampered world "x") ["install" "tik@2.1.0"]))) (pr-str definition))
      (let [{:keys [code out]} (run world ["install" "tik@2.1.0"])]
        (is (= 0 code) (pr-str definition))
        (is (not (str/includes? out "without verification")) out))
      (is (= {:manifest 1 :verified true}
             (select-keys (store/read-meta {:store (path "store")} "tik" "2.1.0") [:manifest :verified])))
      (fs/delete-tree (path "store") {:force true}))))

(deftest no-verify-skips-the-manifest-once-and-says-so
  (let [world (tik-world)
        {:keys [code out]} (run world ["install" "tik" "--no-verify"])]
    (is (= 0 code) out)
    (is (= "2.2.0" (active)))
    (is (str/includes? out "[WARN] tik: --no-verify skipped the release manifest"))
    (testing "the newer active version stays, waiting"
      (let [{:keys [code out]} (run world ["update"])]
        (is (= 0 code) out)
        (is (str/includes? out wait-line))
        (is (= "2.2.0" (active)))))
    (testing "named, it is looked up again and refused"
      (is (= 1 (:code (run world ["install" "tik@2.2.0"])))))
    (testing "once a manifest lists it, it is fetched anew and recorded"
      (let [listed (tik-world [(pinned/channel-release 1 (at 3) (entry tik (:a world)))
                               (pinned/channel-release 2 (at 6) (entry tik (:b world)))])
            {:keys [code out]} (run listed ["update"])]
        (is (= 0 code) out)
        (is (str/includes? out "[OK] tik 2.2.0 installed"))
        (is (= 2 (recorded "2.2.0")))))
    (testing "a version below :since warns of nothing"
      (is (not (str/includes? (:out (run world ["install" "tik@1.9.0" "--no-verify"])) "--no-verify skipped"))))))

(deftest a-revoked-active-version-gives-way-to-an-older-one
  (let [world (tik-world)]
    (run world ["install" "tik" "--no-verify"])
    (define! {:revoked {"2.2.0" "leaked key"}})
    (is (= 0 (:code (run world ["update"]))))
    (is (= "2.1.0" (active)))))

(deftest the-checksum-file-has-to-be-the-listed-one
  (let [world (tik-world)
        {:keys [code out]} (run (tampered world (str (str/join (repeat 64 "a")) "  tik\n")) ["install" "tik"])]
    (is (= 1 code))
    (is (str/includes? out "is not the one its release manifest lists") out)
    (is (nil? (active)))))

(deftest the-asset-has-to-have-the-hash-of-the-listed-checksum-file
  (let [world (assoc-in (tik-world) [:files "https://github.com/metio/tik/releases/download/2.1.0/tik"]
                        (s/file! "changed" "#!/bin/sh\necho changed\n"))]
    ;; without a check of its own, so that only the manifest's stands
    (define! {:verify false})
    (testing "install"
      (let [{:keys [code out]} (run world ["install" "tik@2.1.0"])]
        (is (= 1 code))
        (is (str/includes? out "checksum mismatch") out)
        (is (nil? (active)))))
    (testing "lock, for a platform breto only hashes the download of"
      (let [{:keys [code out]} (lock world "2.1.0" [(foreign)])]
        (is (= 1 code))
        (is (str/includes? out "checksum mismatch") out)
        (is (not (fs/exists? (path "shared" "breto.lock"))))))))

(deftest a-listed-checksum-file-has-to-name-the-asset
  (define!)
  (let [a (pinned/release "2.1.0" (at 2) "tik")
        md5 (str (str/join (repeat 32 "a")) "  tik\n")
        a (assoc-in (assoc a :sums (s/sha256 (s/file! "md5" md5))) [:assets "SHA256SUMS"] md5)
        world (pinned/world {tik [a]} [(pinned/channel-release 1 (at 3) (entry tik a))])
        {:keys [code out]} (run world ["install" "tik"])]
    (is (= 1 code))
    (is (str/includes? out "no SHA-256 entry for tik") out)))

(deftest fetch-refuses-a-release-nobody-looked-up
  (let [world (tik-world)
        pkg (s/normalize {:name "tik" :source {:github tik} :tag-prefix "" :asset "tik"})
        artifact {:asset "tik" :url "https://github.com/metio/tik/releases/download/2.1.0/tik"}
        requests (atom [])
        fetch! #(#'install/fetch! {} pkg (pinned/io world table requests) {:tag % :version %} artifact (path "files") {:manifest? %2} {})]
    (is (= :manifest-unchecked (try (fetch! "2.1.0" true) (catch clojure.lang.ExceptionInfo e (:breto/problem (ex-data e))))))
    (is (= [] @requests) "before anything is downloaded")
    (is (:file (fetch! "2.1.0" false)))
    (is (:file (fetch! "1.9.0" true)))))

(deftest a-channel-out-of-reach-fails-only-the-packages-that-need-it
  (let [world (tik-world)
        other (pinned/world {"acme/other" [(pinned/release "1.0.0" (at 1) "other")]} [])
        world {:files (merge (:files other) (:files world))
               :texts (dissoc (merge (:texts other) (:texts world)) "https://api.github.com/repos/metio/channel/releases?per_page=100&page=1")}]
    (s/define! "other" {:source {:github "acme/other"} :tag-prefix "" :asset "other" :checksum "SHA256SUMS"})
    (let [{:keys [code out]} (run world ["update"] {:config {:packages ["tik" "other"]}})]
      (is (= 1 code))
      (is (str/includes? out "[OK] other 1.0.0 installed") out)
      (is (str/includes? out "[FAIL] tik"))
      (is (str/includes? out "The release manifests of metio/channel could not be read")))))

(deftest outdated-compares-with-the-newest-listed-release
  (let [world (tik-world)]
    (run world ["install" "tik@1.9.0"])
    (let [{:keys [code out]} (run world ["outdated"])]
      (is (= 0 code))
      (is (str/includes? out "tik\t1.9.0 -> 2.1.0") out)
      (is (str/includes? out wait-line)))
    (testing "--no-verify leaves the manifests out"
      (let [{:keys [out]} (run world ["outdated" "--no-verify"])]
        (is (str/includes? out "tik\t1.9.0 -> 2.2.0") out)
        (is (not (str/includes? out "[WAIT]")))))
    (run world ["update"])
    (let [{:keys [out]} (run world ["outdated"])]
      (is (str/includes? out "1 up to date") out)
      (is (str/includes? out wait-line)))))

(deftest check-judges-the-newest-listed-release
  (let [world (tik-world)]
    (doseq [definition [{} {:verify false}]]
      (define! definition)
      (let [{:keys [code out]} (run world ["check"])]
        (is (= 0 code) out)
        (is (str/includes? out "[OK] tik 2.1.0 verified by a release manifest"))
        (is (str/includes? out wait-line))))
    (testing "a checksum file that changed fails"
      (is (= 1 (:code (run (tampered world "x") ["check"])))))
    (testing "without a listed release it waits"
      (let [{:keys [code out]} (run (tik-world []) ["check"])]
        (is (= 0 code))
        (is (str/includes? out "[WAIT] tik 2.2.0 waits for a release manifest; none is published yet") out)
        (is (str/includes? out "1 waiting"))))))

(deftest sync-installs-the-locked-version-only-when-listed
  (let [world (tik-world)
        lock! #(spit (path "breto.lock") (pr-str {"tik" {:version % :sha256 (s/sha256 (path "files" (str "tik-" %)))}}))
        sync #(run world ["sync"] {:config {:lockfile (path "breto.lock")}})]
    (lock! "2.2.0")
    (let [{:keys [code out]} (sync)]
      (is (= 1 code))
      (is (str/includes? out "tik 2.2.0 is newer than the newest release manifest") out)
      (is (nil? (active)) "nothing takes its place"))
    (lock! "2.1.0")
    (is (= 0 (:code (sync))))
    (is (= "2.1.0" (active)))))

(deftest sync-after-a-change-of-keys-names-the-way-out
  (let [{:keys [a]} (tik-world)
        world (tik-world [(pinned/channel-release 1 (at 3) (entry tik a) {:signer 2})])]
    (spit (path "breto.lock") (pr-str {"tik" {:version "2.1.0" :sha256 (s/sha256 (path "files" "tik-2.1.0"))}}))
    (let [{:keys [code out]} (run world ["sync"] {:config {:lockfile (path "breto.lock")}})]
      (is (= 1 code))
      (is (str/includes? out "breto update breto") out)
      (is (str/includes? out "manifest-1: no pinned key pair made both signatures")))))

(deftest lock-takes-every-hash-from-a-listed-release
  (let [world (tik-world)
        platforms [(platform/detect) (foreign)]]
    (let [{:keys [code out]} (lock world "2.2.0" platforms)]
      (is (= 1 code))
      (is (= 2 (count (re-seq #"\[FAIL\]" out))) out))
    (let [{:keys [code out]} (lock world "2.1.0" platforms)]
      (is (= 0 code) out)
      (is (= (set platforms)
             (set (keys (get-in (lockfile/read-lock (path "shared" "breto.lock")) [:entries "tik@2.1.0" :platforms]))))))
    (testing "--no-verify leaves the manifests out"
      (let [{:keys [code]} (lock world "2.2.0" platforms "--no-verify")]
        (is (= 0 code))
        (is (= [["--no-verify skipped the release manifest that has to list this release"]
                ["--no-verify skipped the release manifest that has to list this release"]]
               (map :warnings (:results (first (filter #(= "lock" (:command %)) (report/load-runs)))))))))))

(deftest the-requests-of-a-run-stay-few
  (let [names (map #(str "p" %) (range 11))
        repository #(str "metio/" %)
        table (pinned/table (zipmap (map repository names) (repeat "2.0.0")))
        releases (into {} (for [n names] [n [(pinned/release "2.1.0" (at 2) n) (pinned/release "2.2.0" (at 4) n)]]))
        entries (fn [i] (into {} (for [n names] (entry (repository n) (get-in releases [n i])))))
        world (fn [days] (pinned/world (into {} (for [[n rs] releases] [(repository n) (take days rs)]))
                                       (take days [(pinned/channel-release 1 (at 3) (entries 0)) (pinned/channel-release 2 (at 5) (entries 1))])))
        asked (fn [world args & [config]]
                (let [requests (atom [])
                      {:keys [code out]} (s/breto! (merge {:packages (vec names)} config) args {:io (pinned/io world table requests)})]
                  (is (= 0 code) out)
                  (count (pinned/api-requests @requests))))
        one (world 1)
        two (world 2)]
    (doseq [n names]
      (s/define! n {:source {:github (repository n)} :tag-prefix "" :asset n}))
    (spit (path "breto.lock") (pr-str (into {} (for [n names] [n {:version "2.1.0" :sha256 (s/sha256 (path "files" (str n "-2.1.0")))}]))))
    (is (= 12 (asked one ["sync"] {:lockfile (path "breto.lock")})) "a fresh sync")
    (is (= 0 (asked one ["update"])) "nothing moved")
    (is (= 0 (asked one ["outdated"])))
    (is (= 12 (asked two ["outdated"])) "everything moved")
    (is (= 12 (asked two ["update"])))))

(deftest releases-below-since-do-not-make-a-run-read-every-page
  (define!)
  (let [old (for [n (range 1 239)] (pinned/release (str "1." n ".0") (at n) "tik"))
        new (pinned/release "2.0.0" (at 239 6) "tik")
        daily (pinned/channel-release 1 (at 239) {})
        asked (fn [releases manifests expected]
                (let [requests (atom [])
                      {:keys [code out]} (run (pinned/world {tik releases} manifests) ["outdated"]
                                           {:requests requests :config {:pins {"tik" "1.238.0"}}})]
                  (is (= 0 code) out)
                  (is (str/includes? out expected) out)
                  (count (pinned/api-requests @requests))))]
    (is (= 2 (asked old [daily] "1 up to date")) "no release from :since on")
    (is (= 2 (asked (concat old [new]) [daily] "[WAIT] tik 2.0.0")) "one that waits")
    (is (= 2 (asked (concat old [new]) [daily (pinned/channel-release 2 (at 240) (entry tik new))] "1.238.0 -> 2.0.0")) "one that is listed")))

(deftest an-empty-table-asks-for-nothing-more
  (let [world (tik-world)
        asked (fn [io-of] (let [requests (atom [])]
                            (s/breto! {:packages ["tik"]} ["install" "tik"] {:io (io-of requests)})
                            (fs/delete-tree (path "store") {:force true})
                            @requests))
        plain (asked #(s/fake-io (:files world) (:texts world) %))]
    (is (= plain (asked #(pinned/io world breto.pins/table %))))
    (is (not-any? #(str/includes? % "channel") plain))))
