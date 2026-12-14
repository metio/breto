;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.startup-test
  "What a start of breto loads and reads. babashka interprets every
  namespace from source at each start, and the shell hook starts breto env
  on entering every project, so a namespace or a registry definition read
  where it is not needed costs every shell that time. The namespaces are
  read from a fresh babashka, since this one has loaded all of them."
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [breto.support :as s :refer [path]]
            [clojure.edn :as edn]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(def ^:private heavy
  "Namespaces that only a command running in full needs: the commands, the
  registry's definitions and their sources, and the network."
  '#{breto.runner breto.commands breto.registry breto.package breto.install
     breto.diagnose briko.http briko.process})

(defn- started
  "{:code :loaded :err} of a fresh babashka that runs `args` through
  breto.main/run: the exit code run returned, and the breto and briko
  namespaces it loaded beyond those of babashka itself. HOME and the XDG
  directories point into the test root."
  [args]
  (let [home (path "home")
        script (str "(def before (set (map ns-name (all-ns))))"
                    "(require 'breto.main)"
                    "(def code (binding [*out* (java.io.StringWriter.)] (breto.main/run " (pr-str (vec args)) ")))"
                    "(prn {:code code :loaded (sort (remove before (map ns-name (all-ns))))})")
        {:keys [out err exit]} (process/shell {:dir (path) :out :string :err :string :continue true
                                               :extra-env {"HOME" home
                                                           "XDG_CONFIG_HOME" (str (fs/path home ".config"))
                                                           "XDG_DATA_HOME" (str (fs/path home ".local" "share"))
                                                           "XDG_STATE_HOME" (str (fs/path home ".local" "state"))}}
                                              "bb" "--classpath" (s/absolute-classpath) "-e" script)]
    (is (zero? exit) err)
    (-> (edn/read-string (last (str/split-lines out)))
        (update :loaded #(set (filter (fn [n] (re-find #"^(breto|briko)\." (str n))) %)))
        (assoc :err err))))

(defn- config!
  "A configuration whose registry holds `broken.edn`, which is not EDN: a
  command that reads every definition fails on it."
  []
  (s/define! "alpha" {:source {:github "acme/alpha"} :asset "alpha" :verify false})
  (spit (path "packages" "broken.edn") "{:source")
  (fs/create-dirs (path "home"))
  (spit (path "config.edn") (pr-str {:store (path "store") :bin-dir (path "bin") :env-dir (path "envs")
                                     :registries [(path "packages")]}))
  (path "config.edn"))

(deftest help-loads-no-command
  (let [{:keys [code loaded]} (started ["help"])]
    (is (= 0 code))
    (is (empty? (set/intersection heavy loaded)) (pr-str loaded))))

(deftest a-mistyped-command-loads-no-command
  (let [{:keys [code loaded]} (started ["frobnicate"])]
    (is (= 2 code))
    (is (empty? (set/intersection heavy loaded)) (pr-str loaded))))

(deftest env-outside-a-project-reads-no-definition
  (let [config (config!)
        {:keys [code loaded]} (started ["env" "--no-install" "--config" config "--dir" (path "home")])]
    (is (= 0 code) "the broken definition is never read")
    (is (empty? (set/intersection heavy loaded)) (pr-str loaded))))

(deftest env-for-a-project-nobody-allowed-reads-no-definition
  (let [config (config!)]
    (fs/create-dirs (path "app"))
    (spit (path "app" ".breto.edn") (pr-str {:packages ["alpha"]}))
    (let [{:keys [code loaded]} (started ["env" "--no-install" "--config" config "--dir" (path "app")])]
      (is (= :breto/not-allowed code) "refused before the broken definition is read")
      (is (empty? (set/intersection heavy loaded)) (pr-str loaded)))))

(deftest a-project-command-reads-only-the-definitions-it-reaches
  (let [io (s/fake-io {"https://github.com/acme/alpha/releases/download/v1.0.0/alpha"
                       (s/file! "alpha" "#!/bin/sh\necho alpha\n")}
                      {"https://github.com/acme/alpha/releases/latest" "{\"tag_name\":\"v1.0.0\"}"}
                      (atom []))]
    (s/define! "alpha" {:source {:github "acme/alpha"} :asset "alpha" :verify false})
    (fs/create-dirs (path "app"))
    (spit (path "app" ".breto.edn") (pr-str {:packages ["alpha"]}))
    (s/breto! {:env-dir (path "envs")} ["env" "--dir" (path "app")] {:io io})
    (spit (path "packages" "broken.edn") "{:source")
    (testing "env never reads the broken definition"
      (let [{:keys [code out]} (binding [*err* (java.io.StringWriter.)]
                                 (s/breto! {:env-dir (path "envs")} ["env" "--no-install" "--dir" (path "app")] {:io io}))]
        (is (= 0 code))
        (is (str/includes? out (str "export BRETO_PROJECT='" (path "app") "'")))))
    (testing "a command over the whole registry still reads it, and leaves it out with a warning"
      (let [err (java.io.StringWriter.)
            {:keys [code out]} (binding [*err* err] (s/breto! {} ["search" "alpha"] {:io io}))]
        (is (= 0 code))
        (is (str/includes? out "alpha"))
        (is (str/includes? (str err) "the definition of broken does not load"))))))
