;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.subset-test
  "A command that knows its packages reads only their definitions, and those
  of every package whose state it has to keep. An unrelated definition that
  does not load shows which of the two a command did: it is warned about
  exactly when it is read, and an error in choosing the definitions reads
  them all."
  (:require [babashka.fs :as fs]
            [breto.diagnose :as diagnose]
            [breto.lockfile :as lockfile]
            [breto.platform :as platform]
            [breto.store :as store]
            [breto.support :as s :refer [path]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(defn- define! [name & [more]]
  (s/define! name (merge {:description (str name " does things") :source {:github (str "acme/" name)} :asset name :verify false}
                         more)))

(defn- world
  "alpha and beta 0.9.0 and 1.0.0 as installable packages, the group @ok of
  alpha, and the package odd, whose definition does not load."
  []
  (let [names ["alpha" "beta"]]
    (run! define! names)
    (spit (path "packages" "@ok.edn") "{:members [\"alpha\"]}")
    (s/define! "odd" {:source {:go {:a 1}}})
    (s/fake-io (into {} (for [name names, version ["0.9.0" "1.0.0"]]
                          [(str "https://github.com/acme/" name "/releases/download/v" version "/" name)
                           (s/file! (str name "-" version) (str "#!/bin/sh\necho " name " " version "\n"))]))
               (into {} (for [name names]
                          [(str "https://github.com/acme/" name "/releases/latest") "{\"tag_name\":\"v1.0.0\"}"]))
               (atom []))))

(defn- run
  "breto with `args`, with stderr as :err, printed to the writer `err`."
  ([io config args] (run io config args (java.io.StringWriter.)))
  ([io config args err]
   (let [result (binding [*err* err] (s/breto! config args {:io io ::s/no-allow true}))]
     (assoc result :err (str err)))))

(defn- reads-odd? [{:keys [err]}]
  (str/includes? err "the definition of odd does not load"))

(defn- active [name]
  (store/current-version {:store (path "store")} name))

(defn- versions [name]
  (set (map :version (store/versions {:store (path "store")} name))))

(deftest commands-that-know-their-packages-read-only-those
  (let [io (world)
        config {:registries [(path "packages") (path "shared")]}]
    (fs/create-dirs (path "shared"))
    (spit (path "shared" "@pins.edn") "{:members [\"beta@0.9.0\"]}")
    (doseq [args [["install" "alpha@0.9.0"] ["install" "@ok"] ["test" "alpha"] ["update" "alpha"] ["outdated" "alpha"]
                  ["outdated"] ["check"] ["use" "alpha" "0.9.0"] ["use" "alpha" "--previous"] ["list"] ["info" "alpha"]
                  ["info" "@ok"] ["lock" (path "shared")] ["uninstall" "alpha"]]
            :let [result (try (run io config args) (catch clojure.lang.ExceptionInfo e {:problem (ex-data e) :err ""}))]]
      (when-not (= ["use" "alpha" "--previous"] args)
        (is (= 0 (:code result)) (pr-str args result)))
      (is (not (reads-odd? result)) (pr-str args result)))
    (is (= #{"beta@0.9.0"} (set (keys (:entries (lockfile/read-lock (path "shared" "breto.lock")))))))))

(deftest commands-over-every-package-read-all
  (let [io (world)
        config {:packages ["alpha"] :lockfile (path "machine.lock")}]
    (doseq [args [["update"] ["search" "does"] ["doctor"] ["sync"] ["gc"] ["gc" "alpha"] ["check" "--all"]]]
      (is (reads-odd? (run io config args)) (pr-str args)))))

(deftest an-error-in-choosing-the-definitions-reads-all
  (let [io (world)]
    (with-redefs [store/installed-packages (fn [_] (throw (ex-info "the store does not list" {})))]
      (let [{:keys [code] :as result} (run io {} ["info" "alpha"])]
        (is (= 0 code))
        (is (reads-odd? result))))))

(deftest an-install-keeps-the-lock-entries-of-the-other-packages
  (let [io (world)
        lock (path "machine.lock")
        config {:packages ["alpha" "beta"] :lockfile lock}
        entry #(get (:entries (lockfile/read-lock lock)) "alpha")
        other (first (sort (disj (set platform/known) (platform/detect))))]
    (run io config ["install" "alpha"])
    (spit lock (lockfile/render (assoc-in (lockfile/read-lock lock) [:entries "alpha" :platforms other]
                                          {:sha256 (apply str (repeat 64 "a")) :asset "alpha"})))
    (let [before (entry)]
      (is (= #{other (platform/detect)} (set (keys (:platforms before)))))
      (is (= 0 (:code (run io config ["install" "beta"]))))
      (is (= before (entry)))
      (is (contains? (:entries (lockfile/read-lock lock)) "beta")))))

(deftest a-named-update-deactivates-another-revoked-package
  (let [io (world)]
    (run io {} ["install" "alpha@0.9.0"])
    (define! "alpha" {:revoked {"0.9.0" "stolen"}})
    (let [{:keys [out] :as result} (run io {} ["update" "beta"])]
      (is (not= "0.9.0" (active "alpha")) out)
      (is (not (reads-odd? result))))))

(deftest a-command-that-waited-reads-what-was-installed-meanwhile
  (let [io (world)
        installed (path "store" "alpha")
        aside (path "aside")
        held (promise)
        release (promise)
        err (java.io.StringWriter.)]
    (run io {} ["install" "alpha@0.9.0"])
    (define! "alpha" {:revoked {"0.9.0" "stolen"}})
    (fs/move installed aside)
    (let [holder (future (store/with-store-lock {:store (path "store")} (fn [_])
                           #(do (deliver held true) @release (fs/move aside installed))))
          _ @held
          update (future (run io {} ["update" "beta"] err))]
      ;; the waiting run has chosen its definitions once it says it waits
      (loop [tries 0]
        (when (and (< tries 600) (not (str/includes? (str err) "waiting for another breto run")))
          (Thread/sleep 50)
          (recur (inc tries))))
      (is (str/includes? (str err) "waiting for another breto run"))
      (deliver release true)
      (is (not= ::waited (deref holder 30000 ::waited)))
      (let [{:keys [out]} (deref update 30000 {:out ::waited})]
        (is (= "1.0.0" (active "beta")) (str out))
        (is (not= "0.9.0" (active "alpha")) (str out))))))

(deftest uninstall-is-refused-while-a-configured-package-owns-a-link
  (let [io (world)]
    (define! "alpha" {:bins {"tool" "alpha"}})
    (define! "beta" {:bins {"tool" "beta"}})
    (is (= 0 (:code (run io {} ["install" "alpha"]))))
    (let [{:keys [code out]} (run io {:packages ["beta"]} ["uninstall" "alpha"])]
      (is (= 1 code))
      (is (str/includes? out "beta") out)
      (is (= "1.0.0" (active "alpha"))))))

(deftest gc-of-a-package-keeps-the-version-a-project-pins
  (let [io (world)]
    (run io {} ["install" "alpha@0.9.0"])
    (run io {} ["install" "alpha@1.0.0"])
    (fs/create-dirs (path "app"))
    (spit (path "app" ".breto.edn") (pr-str {:packages ["alpha@0.9.0"]}))
    (is (= 0 (:code (run io {:projects {:dirs [(path "app")]}} ["gc" "alpha" "--keep" "1"]))))
    (is (= #{"0.9.0" "1.0.0"} (versions "alpha")))
    (testing "and removes it without the project"
      (is (= 0 (:code (run io {} ["gc" "alpha" "--keep" "1"]))))
      (is (= #{"1.0.0"} (versions "alpha"))))))

(deftest an-unknown-name-is-answered-from-every-file-name
  (let [io (world)
        e (try (run io {} ["info" "beta-cli"]) nil (catch clojure.lang.ExceptionInfo e e))]
    (is (= :unknown-package (:breto/problem (ex-data e))))
    (is (= ["alpha" "beta" "odd"] (filter #{"alpha" "beta" "odd" "@ok"} (:known (ex-data e)))))
    (is (str/includes? (pr-str (diagnose/diagnose e {})) "Similar names: beta"))))

(deftest deciding-about-a-project-reads-no-definition
  (let [io (world)]
    (s/define! "alpha" {:source {:go {:a 1}}})
    (fs/create-dirs (path "app"))
    (spit (path "app" ".breto.edn") (pr-str {:packages ["@ok"] :profiles {"cloud" {"dev" {:env {"CLOUD" "dev"}}}}}))
    (doseq [args [["allow"] ["profile" "cloud" "dev"] ["deny"]]
            :let [{:keys [code err] :as result} (run io {} (into [(first args) "--dir" (path "app")] (rest args)))]]
      (is (= 0 code) (pr-str args result))
      (is (not (str/includes? err "does not load")) err))))
