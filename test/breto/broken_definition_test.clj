;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.broken-definition-test
  "A definition this breto cannot read, as a registry release written for a
  newer breto ships, leaves only its own package out."
  (:require [babashka.fs :as fs]
            [breto.doctor :as doctor]
            [breto.lockfile :as lockfile]
            [breto.registry :as registry]
            [breto.support :as s :refer [path]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(def ^:private newer-form
  "A checksum form this breto does not know, in a definition that is
  otherwise valid."
  {:source {:github "acme/future"} :asset "future" :checksum {:yaml "https://example.org/sums" :pick [:a]}})

(defn- world
  "alpha and breto as installable packages, and future, whose definition
  does not load."
  []
  (doseq [name ["alpha" "breto"]]
    (s/define! name {:description (str name " does things") :source {:github (str "acme/" name)} :asset name :verify false}))
  (s/define! "future" newer-form)
  (s/fake-io (into {} (for [name ["alpha" "breto"]]
                        [(str "https://github.com/acme/" name "/releases/download/v1.0.0/" name)
                         (s/file! name (str "#!/bin/sh\necho " name "\n"))]))
             (into {} (for [name ["alpha" "breto"]]
                        [(str "https://github.com/acme/" name "/releases/latest") "{\"tag_name\":\"v1.0.0\"}"]))
             (atom [])))

(defn- run
  "breto with `args`, with stderr captured as :err."
  [io config args]
  (let [err (java.io.StringWriter.)
        result (binding [*err* err] (s/breto! config args {:io io}))]
    (assoc result :err (str err))))

(defn- warnings [err]
  (filter #(str/includes? % "the definition of future does not load") (str/split-lines err)))

(deftest the-registry-loads-without-the-broken-definition
  (world)
  (let [loaded (s/load-registry [(path "packages")])]
    (is (= #{"alpha" "breto"} (set (keys loaded))))
    (is (= ["future"] (keys (registry/broken loaded))))
    (is (= "alpha" (:name (registry/lookup loaded "alpha"))))
    (let [data (try (registry/lookup loaded "future") nil
                    (catch clojure.lang.ExceptionInfo e (ex-data e)))]
      (is (= :invalid-package (:breto/problem data)))
      (is (= "future" (:package data)))
      (is (= [(path "packages" "future.edn")] (:files data))))))

(deftest a-later-file-cannot-merge-over-a-broken-definition
  (world)
  (let [overlay (path "overlay")]
    (fs/create-dirs overlay)
    (testing "an overlay of single keys has nothing to merge over"
      (spit (path "overlay" "future.edn") (pr-str {:description "patched"}))
      (let [loaded (s/load-registry [(path "packages") overlay])]
        (is (nil? (get loaded "future")))
        (is (contains? (registry/broken loaded) "future"))))
    (testing "a replacement stands alone"
      (spit (path "overlay" "future.edn")
            (pr-str (s/everywhere {:replace true :source {:github "acme/future"} :asset "future"})))
      (let [loaded (s/load-registry [(path "packages") overlay])]
        (is (= "future" (:asset (get loaded "future"))))
        (is (empty? (registry/broken loaded)))))))

(deftest search-warns-once-and-lists-the-rest
  (let [{:keys [code out err]} (run (world) {} ["search" "does"])]
    (is (= 0 code) err)
    (is (str/includes? out "alpha\talpha does things"))
    (is (str/includes? out "breto\tbreto does things"))
    (is (not (str/includes? out "future")))
    (is (= 1 (count (warnings err))) err)
    (is (str/includes? (first (warnings err)) (path "packages" "future.edn")))
    (is (str/includes? (first (warnings err)) "breto update breto"))))

(deftest install-of-another-package-and-of-breto-succeeds
  (let [io (world)]
    (testing "another package"
      (let [{:keys [code out err]} (run io {} ["install" "alpha"])]
        (is (= 0 code) (str out err))
        (is (fs/exists? (path "bin" "alpha")))
        (is (= 1 (count (warnings err))) err)))
    (testing "breto itself, which repairs the registry's reader"
      (let [{:keys [code out err]} (run io {} ["install" "breto"])]
        (is (= 0 code) (str out err))
        (is (fs/exists? (path "bin" "breto")))
        (is (= 1 (count (warnings err))) err)))))

(deftest a-configured-broken-package-leaves-the-update-of-the-rest
  (let [io (world)
        {:keys [code out err]} (run io {:packages ["alpha" "future"]} ["update"])]
    (is (not= 0 code) "the broken package still fails")
    (is (fs/exists? (path "bin" "alpha")) (str out err))))

(deftest a-command-naming-the-broken-package-fails-as-before
  (let [io (world)]
    (testing "info"
      (let [data (try (run io {} ["info" "future"]) nil
                      (catch clojure.lang.ExceptionInfo e (ex-data e)))]
        (is (= :invalid-package (:breto/problem data)))
        (is (= "future" (:package data)))
        (is (= [(path "packages" "future.edn")] (:files data)))
        (is (some #(str/includes? % ":checksum") (:problems data)))))
    (testing "install"
      (let [{:keys [code out]} (run io {} ["install" "future"])]
        (is (= 1 code))
        (is (str/includes? out "The definition of future is invalid."))
        (is (str/includes? out (str "Defined in: " (path "packages" "future.edn"))))))))

(deftest the-lock-file-keeps-the-entry-of-a-package-whose-definition-does-not-load
  (doseq [[what break!] {"broken" #(s/define! "alpha" newer-form)
                         "deleted" #(fs/delete (path "packages" "alpha.edn"))}]
    (testing what
      (let [io (world)
            config {:packages ["alpha" "breto"] :lockfile (path "machine.lock")}
            entry #(get (:entries (lockfile/read-lock (path "machine.lock"))) "alpha")]
        (is (= 0 (:code (run io config ["install" "alpha"]))))
        (let [before (entry)]
          (is (seq (:platforms before)) "alpha differs by platform")
          (break!)
          (let [{:keys [code out err]} (run io config ["install" "breto"])]
            (is (= 0 code) (str out err)))
          (is (= before (entry))))))))

(deftest doctor-names-the-broken-definitions
  (world)
  (let [loaded (s/load-registry [(path "packages")])
        check (doctor/broken-check loaded)]
    (is (= :fail (:level check)))
    (is (= "future" (:detail check)))
    (is (= :ok (:level (doctor/broken-check (s/load-registry [(path "overlay")])))))))
