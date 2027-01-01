;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.broken-group-test
  "A group that does not load leaves out only itself, and whatever uses it
  stops with its error: a command, a project, :packages or breto lock."
  (:require [babashka.fs :as fs]
            [breto.diagnose :as diagnose]
            [breto.doctor :as doctor]
            [breto.groups :as groups]
            [breto.lockfile :as lockfile]
            [breto.registry :as registry]
            [breto.store :as store]
            [breto.support :as s :refer [path]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(defn- group!
  "Writes `text` as the file of the group @NAME in the directory `dir`."
  [dir name text]
  (fs/create-dirs (path dir))
  (spit (path dir (str "@" name ".edn")) text))

(defn- world
  "alpha and beta 0.9.0 and 1.0.0 as installable packages, and the group @ok
  of alpha."
  []
  (let [names ["alpha" "beta"]]
    (doseq [name names]
      (s/define! name {:description (str name " does things") :source {:github (str "acme/" name)} :asset name :verify false}))
    (group! "packages" "ok" "{:members [\"alpha\"]}")
    (s/fake-io (into {} (for [name names, version ["0.9.0" "1.0.0"]]
                          [(str "https://github.com/acme/" name "/releases/download/v" version "/" name)
                           (s/file! (str name "-" version) (str "#!/bin/sh\necho " name " " version "\n"))]))
               (into {} (for [name names]
                          [(str "https://github.com/acme/" name "/releases/latest") "{\"tag_name\":\"v1.0.0\"}"]))
               (atom []))))

(def ^:private bad-file "@bad.edn")

(defn- break! [] (group! "packages" "bad" "{:members []}"))

(defn- run
  "breto with `args`: its :code, :out and :err, or the ex-data of the
  exception it stopped with under :stopped."
  [io config & args]
  (let [err (java.io.StringWriter.)
        result (binding [*err* err]
                 (try (s/breto! config args {:io (assoc io :exec (constantly 0)) ::s/no-allow true})
                      (catch clojure.lang.ExceptionInfo e {:stopped (ex-data e) :out ""})))]
    (assoc result :err (str err))))

(defn- blames-bad?
  "Whether `result` is a run that stopped with the error of @bad."
  [{:keys [stopped]}]
  (and (= :invalid-package (:breto/problem stopped))
       (= "@bad" (:package stopped))
       (= [(path "packages" bad-file)] (:files stopped))))

(defn- project! [dir packages]
  (fs/create-dirs (path dir))
  (spit (path dir ".breto.edn") (pr-str {:packages packages :commands {"hi" {:run ["true"]}}})))

(defn- mentions [err]
  (filter #(str/includes? % "@bad") (str/split-lines err)))

(deftest a-broken-group-leaves-out-only-itself
  (doseq [[what break!] {"no members" break!
                         "no EDN" #(group! "packages" "bad" "{:members [")
                         "a directory" #(fs/create-dirs (path "packages" bad-file))}]
    (testing what
      (when (fs/exists? (path "packages")) (fs/delete-tree (path "packages")))
      (let [io (world)]
        (break!)
        (doseq [args [["install" "@ok"] ["info" "alpha"]]
                :let [{:keys [code out err]} (apply run io {} args)]]
          (is (= 0 code) (str args out err))
          (is (= 1 (count (mentions err))) err)
          (is (str/includes? err (str "[WARN] the group @bad does not load, so it is left out: ")) err)
          (is (str/includes? err (path "packages" bad-file))))
        (is (blames-bad? (run io {} "install" "@bad")))
        (let [loaded (groups/load-groups [(path "packages")])]
          (is (= "@bad" (:detail (doctor/broken-check (s/load-registry [(path "packages")]) loaded)))))
        (let [{:keys [out]} (run io {} "doctor")]
          (is (str/includes? out "[FAIL] Definitions do not load") out)
          (is (str/includes? out "@bad")))
        (let [{:keys [code out]} (run io {} "validate" (path "packages"))]
          (is (= 1 code))
          (is (= 1 (count (filter #(str/includes? % "invalid group @bad") (str/split-lines out)))) out))))))

(deftest validate-lists-every-broken-group
  (world)
  (break!)
  (group! "packages" "worse" "{:members [")
  (group! "packages" "user" "{:members [\"@bad\"]}")
  (group! "packages" "loop" "{:members [\"@loop\"]}")
  (let [problems (registry/validate (path "packages"))]
    (is (= 3 (count problems)) (pr-str problems))
    (doseq [part ["invalid group @bad" "invalid group @worse" "@loop contains itself"]]
      (is (some #(str/includes? % part) problems) part))))

(deftest a-broken-file-drops-the-whole-group
  (doseq [[what intact broken] [["the overlay is broken" "packages" "overlay"]
                                ["the overlay is intact" "overlay" "packages"]]]
    (testing what
      (group! intact "x" "{:members [\"alpha\"]}")
      (group! broken "x" "{:members [")
      (let [loaded (groups/load-groups [(path "packages") (path "overlay")])
            data (ex-data (get (groups/broken loaded) "@x"))]
        (is (nil? (get loaded "@x")))
        (is (= [(path "packages" "@x.edn") (path "overlay" "@x.edn")] (:files data)))
        (is (str/includes? (get-in (diagnose/diagnose (get (groups/broken loaded) "@x") {}) [:summary]) "The group @x is invalid."))
        (is (str/includes? (ex-message (get (groups/broken loaded) "@x")) (path broken "@x.edn")))))))

(deftest a-project-using-a-broken-group-is-refused
  (let [io (world)]
    (break!)
    (project! "app" ["alpha" "@bad"])
    (doseq [args [["allow"] ["deny"] ["env"] ["env" "--only" "project"] ["run" "hi"] ["exec" "alpha"]]
            :let [result (apply run io {} (concat (take 1 args) ["--dir" (path "app")] (rest args)))]]
      (is (blames-bad? result) (pr-str args result)))
    (is (empty? (when (fs/exists? (path "state" "breto" "trust")) (fs/list-dir (path "state" "breto" "trust"))))
        "no decision is recorded")
    (is (not (fs/exists? (path "envs"))))))

(deftest a-project-not-using-the-broken-group-works
  (let [io (world)]
    (break!)
    (project! "app" ["@ok"])
    (doseq [args [["allow"] ["env"] ["env" "--only" "project"] ["deny"]]
            :let [{:keys [code out err] :as result} (apply run io {} (concat (take 1 args) ["--dir" (path "app")] (rest args)))]]
      (is (= 0 code) (pr-str args result))
      (is (empty? (mentions (str out err))) (str args err)))))

(deftest an-allowed-project-whose-group-breaks-is-refused
  (let [io (world)]
    (group! "packages" "bad" "{:members [\"alpha\"]}")
    (project! "app" ["@bad"])
    (is (= 0 (:code (run io {} "allow" "--dir" (path "app")))))
    (is (= 0 (:code (run io {} "env" "--dir" (path "app")))))
    (break!)
    (is (blames-bad? (run io {} "env" "--dir" (path "app"))))))

(deftest another-group-error-does-not-hide-the-broken-group
  (doseq [[what packages] {"two groups that conflict" ["@a" "@b" "@bad"]
                           "an unknown group named first" ["@typo" "@bad"]
                           "an unknown group named last" ["@bad" "@typo"]
                           "reached through a group beside an unknown one" ["@typo" "@user"]}]
    (testing what
      (doseq [dir ["packages" "store" "state" "app"]]
        (fs/delete-tree (path dir) {:force true}))
      (let [io (world)
            config {:packages ["alpha"] :lockfile (path "machine.lock") :keep 1 :projects {:dirs [(path "app")]}}
            versions #(set (map :version (store/versions {:store (path "store")} "alpha")))]
        (is (= 0 (:code (run io config "install" "alpha@0.9.0"))))
        (is (= 0 (:code (run io config "install" "alpha@1.0.0"))))
        (group! "packages" "a" "{:members [\"alpha@0.9.0\"] :env {\"X\" \"1\"}}")
        (group! "packages" "b" "{:members [\"alpha\"] :env {\"X\" \"2\"}}")
        (group! "packages" "user" "{:members [\"@bad\"]}")
        (break!)
        (project! "app" packages)
        (doseq [args [["allow" "--dir" (path "app")] ["deny" "--dir" (path "app")] ["env" "--dir" (path "app")]
                      ["gc"] ["gc" "alpha"] ["sync"]]]
          (is (blames-bad? (apply run io config args)) (pr-str args))
          (is (= #{"0.9.0" "1.0.0"} (versions)) (pr-str args)))
        (is (not (fs/exists? (path "state" "breto" "trust"))) "no decision is recorded")))))

(deftest lock-refuses-a-directory-with-a-broken-group
  (doseq [[what registries break!] [["its own file" ["packages" "shared"] #(group! "shared" "b" "{:members [")]
                                    ["an overlay elsewhere" ["packages" "shared" "overlay"] #(group! "overlay" "b" "{:members [")]]]
    (testing what
      (let [io (world)
            config {:registries (mapv path registries)}
            lock-file (path "shared" "breto.lock")]
        (fs/create-dirs (path "overlay"))
        (group! "shared" "a" "{:members [\"alpha@0.9.0\"]}")
        (group! "shared" "b" "{:members [\"beta@0.9.0\"]}")
        (is (= 0 (:code (run io config "lock" (path "shared")))))
        (is (= #{"alpha@0.9.0" "beta@0.9.0"} (set (keys (:entries (lockfile/read-lock lock-file))))))
        (let [before (slurp lock-file)]
          (break!)
          (doseq [args [["lock" (path "shared")] ["lock" (path "shared") "--check"]]]
            (is (= "@b" (:package (:stopped (apply run io config args)))) (pr-str args)))
          (is (= before (slurp lock-file))))))))

(deftest gc-and-sync-stop-before-removing-what-a-project-may-pin
  (let [io (world)
        config {:packages ["alpha"] :lockfile (path "machine.lock") :prune true :keep 1
                :projects {:dirs [(path "app")]}}
        versions #(set (map :version (store/versions {:store (path "store")} "alpha")))]
    (is (= 0 (:code (run io config "install" "alpha@0.9.0"))))
    (is (= 0 (:code (run io config "install" "alpha@1.0.0"))))
    (is (= 0 (:code (run io {} "install" "beta"))))
    (break!)
    (project! "app" ["@bad"])
    (doseq [args [["gc"] ["gc" "alpha"] ["sync"]]]
      (is (blames-bad? (apply run io config args)) (pr-str args))
      (is (= #{"0.9.0" "1.0.0"} (versions)) (pr-str args))
      (is (= "1.0.0" (store/current-version {:store (path "store")} "beta")) (pr-str args)))))

(deftest packages-naming-a-broken-group
  (let [io (world)
        config {:packages ["alpha" "@bad"]}]
    (break!)
    (testing "commands that do not read the configured packages work"
      (doseq [args [["info" "alpha"] ["list"] ["search" "does"]]
              :let [{:keys [code] :as result} (apply run io config args)]]
        (is (= 0 code) (pr-str args result)))
      (is (= 1 (:code (run io config "validate" (path "packages")))))
      (is (= :already-defined (:breto/problem (:stopped (run io config "draft" "acme/alpha"))))
          "draft gets as far as looking for the package"))
    (testing "the others stop with the group's error"
      (project! "app" ["alpha"])
      (is (= 0 (:code (run io config "allow" "--dir" (path "app")))))
      (doseq [args [["install" "alpha"] ["update"] ["uninstall" "alpha"] ["gc"] ["env" "--dir" (path "app")]]]
        (is (blames-bad? (apply run io config args)) (pr-str args))))
    (testing "a registry that is not installed yet does not hide it"
      (is (blames-bad? (run io (assoc config :registries [{:github "acme/toolchains"} (path "packages")]) "update"))))))

(deftest a-broken-registry-lock-still-stops-install
  (let [io (world)]
    (spit (path "packages" "breto.lock") "{\"alpha@1.0.0\"")
    (is (= :lockfile-format (:breto/problem (:stopped (run io {} "install" "alpha")))))))
