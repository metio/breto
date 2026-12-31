;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.groups-test
  (:require [babashka.fs :as fs]
            [breto.diagnose :as diagnose]
            [breto.groups :as groups]
            [breto.support :as s :refer [path]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(defn- group! [dir name group]
  (fs/create-dirs (path dir))
  (spit (path dir (str "@" name ".edn")) (pr-str group)))

(defn- problem [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(deftest groups-load-from-at-files-and-are-not-packages
  (s/define! "a" {:source {:github "acme/a"} :asset "a"})
  (group! "packages" "suite" {:members ["a" "b"]})
  (is (= ["a"] (keys (s/load-registry [(path "packages")]))))
  (is (= {"@suite" {:members ["a" "b"] :files [(path "packages" "@suite.edn")]}}
         (groups/load-groups [(path "packages")]))))

(deftest later-registries-replace-members
  (group! "packages" "suite" {:members ["a" "b"]})
  (group! "overlay" "suite" {:members ["a"]})
  (let [groups (groups/load-groups [(path "packages") (path "overlay")])]
    (is (= ["a"] (get-in groups ["@suite" :members])))
    (is (= 2 (count (get-in groups ["@suite" :files]))))))

(deftest invalid-groups-name-their-file
  (group! "packages" "empty" {:members []})
  (let [data (ex-data (get (groups/broken (groups/load-groups [(path "packages")])) "@empty"))]
    (is (= :invalid-package (:breto/problem data)))
    (is (= "@empty" (:package data)))
    (is (= [(path "packages" "@empty.edn")] (:files data))))
  (fs/delete (path "packages" "@empty.edn"))
  (spit (path "packages" "@broken.edn") "{:members [")
  (is (str/includes? (first (:problems (ex-data (get (groups/broken (groups/load-groups [(path "packages")])) "@broken")))) "not valid EDN")))

(deftest expansion-is-recursive-ordered-and-distinct
  (let [groups {"@mail" {:members ["himalaya" "@contacts"]}
                "@contacts" {:members ["cardamum" "tcard"]}}]
    (is (= ["helm" "himalaya" "cardamum" "tcard" "kind"]
           (groups/expand groups ["helm" "@mail" "kind" "tcard"])))
    (is (= ["a"] (groups/expand {} ["a"])))))

(deftest a-package-named-directly-replaces-the-version-a-group-pins
  (let [groups {"@lint" {:members ["uv@1.0" "node@26.1.0" "@docs"]}
                "@docs" {:members ["node@26.1.0" "hugo@0.1"]}}]
    (is (= ["uv@1.0" "node@24.2.0" "hugo@0.1"]
           (groups/expand groups ["@lint" "node@24.2.0"])))
    (is (= ["node" "uv@1.0" "hugo@0.1"]
           (groups/expand groups ["node" "@lint"])))))

(deftest unknown-groups-and-cycles-are-explained
  (let [unknown (problem #(groups/expand {"@mail" {:members ["x"]}} ["@male"]))]
    (is (= :unknown-group (:breto/problem unknown)))
    (is (some #(str/includes? % "@mail") (:facts (diagnose/diagnose (ex-info "x" unknown) {})))))
  (let [cycle (problem #(groups/expand {"@a" {:members ["@b"]} "@b" {:members ["@a"]}} ["@a"]))]
    (is (= :invalid-package (:breto/problem cycle)))
    (is (str/includes? (first (:problems cycle)) "@a -> @b -> @a"))))

(defn- world [& [extra]]
  (let [files (into (or extra {}) (for [name ["a" "b" "c"]]
                         [(str "https://github.com/acme/" name "/releases/download/v1.0.0/" name)
                          (s/file! name (str "#!/bin/sh\necho " name "\n"))]))
        texts (into {} (for [name ["a" "b" "c"]]
                         [(str "https://github.com/acme/" name "/releases/latest") "{\"tag_name\":\"v1.0.0\"}"]))]
    (doseq [name ["a" "b" "c"]]
      (s/define! name {:source {:github (str "acme/" name)} :asset name :verify false}))
    (group! "packages" "suite" {:members ["a" "b"]})
    (s/fake-io files texts (atom []))))

(deftest configured-groups-install-their-members
  (let [io (world)
        {:keys [code out]} (s/breto! {:packages ["@suite" "c"]} ["update"] {:io io})]
    (is (= 0 code) out)
    (is (str/includes? out "3 installed"))
    (is (every? #(fs/exists? (path "bin" %)) ["a" "b" "c"]))))

(deftest commands-take-groups-as-arguments
  (let [io (world)]
    (is (str/includes? (:out (s/breto! {:packages []} ["install" "@suite"] {:io io})) "2 installed"))
    (is (str/includes? (:out (s/breto! {:packages []} ["info" "@suite"])) ":packages [\"a\" \"b\"]"))
    (is (str/includes? (:out (s/breto! {:packages []} ["uninstall" "@suite"] {:io io})) "2 removed"))))

(deftest pruning-keeps-the-members-of-configured-groups
  (let [io (world)]
    (s/breto! {:packages ["@suite" "c"]} ["update"] {:io io})
    (testing "a member that stays in the group"
      (is (not (str/includes? (:out (s/breto! {:packages ["@suite"] :prune true} ["gc"] {:io io})) "a removed"))))
    (testing "a member the group drops"
      (group! "packages" "suite" {:members ["a"]})
      (let [{:keys [out]} (s/breto! {:packages ["@suite"] :prune true} ["gc"] {:io io})]
        (is (str/includes? out "[OK] b removed"))
        (is (fs/exists? (path "bin" "a")))))))

(deftest lock-files-list-the-members
  (let [io (world)]
    (s/breto! {:packages ["@suite"] :lockfile (path "breto.lock")} ["update"] {:io io})
    (let [lock (slurp (path "breto.lock"))]
      (is (str/includes? lock "\"a\" {:version \"1.0.0\""))
      (is (str/includes? lock "\"b\" {:version \"1.0.0\""))
      (is (not (str/includes? lock "@suite"))))))

(deftest unknown-groups-stop-the-run-with-a-diagnosis
  (world)
  (let [{:keys [code out]} (try (s/breto! {:packages ["@suiet"]} ["update"])
                                (catch clojure.lang.ExceptionInfo e
                                  {:code 1 :out (:summary (diagnose/diagnose e {}))}))]
    (is (= 1 code))
    (is (str/includes? out "No registry defines a group called @suiet"))))

(deftest doctor-names-what-stops-the-definitions-from-loading
  (world)
  (let [{:keys [code out]} (s/breto! {:packages ["@suiet"]} ["doctor"])]
    (is (= 1 code))
    (is (str/includes? out "[FAIL] The definitions do not load"))
    (is (str/includes? out "No registry defines a group called @suiet"))))

(deftest pinned-members-are-compared-with-their-pin
  (let [io (world)]
    (group! "packages" "pinned" {:members ["a@0.9.0" "b@1.0.0"]})
    (let [{:keys [out]} (s/breto! {:packages []} ["outdated" "@pinned"] {:io io})]
      (is (str/includes? out "a\t0.9.0 -> 1.0.0"))
      (is (str/includes? out "1 up to date")))
    (testing "check looks the members up by name"
      (is (not (str/includes? (:out (s/breto! {:packages []} ["check" "@pinned"] {:io io})) "unknown package"))))))

(defn- pinned-world []
  (let [old (s/file! "a-0.9.0" "#!/bin/sh\necho a 0.9.0\n")
        io (world {"https://github.com/acme/a/releases/download/v0.9.0/a" old})]
    (group! "packages" "pinned" {:members ["a@0.9.0"]})
    io))

(deftest configured-pinned-members-install-their-pin
  (let [io (pinned-world)
        {:keys [code out]} (s/breto! {:packages ["@pinned"] :lockfile (path "breto.lock")} ["update"] {:io io})]
    (is (= 0 code) out)
    (is (str/includes? (slurp (path "bin" "a")) "a 0.9.0"))
    (testing "the lock file records the member by name"
      (let [lock (slurp (path "breto.lock"))]
        (is (str/includes? lock "\"a\" {:version \"0.9.0\""))
        (is (not (str/includes? lock "a@0.9.0")))))
    (testing "pruning keeps the pinned member"
      (s/breto! {:packages ["@pinned"] :prune true} ["gc"] {:io io})
      (is (fs/exists? (path "bin" "a"))))
    (testing "a pin in the configuration wins over the group's"
      (s/breto! {:packages ["@pinned"] :pins {"a" "1.0.0"}} ["update"] {:io io})
      (is (str/includes? (slurp (path "bin" "a")) "echo a\n")))))

(deftest uninstalling-a-pinned-group-removes-its-members
  (let [io (pinned-world)]
    (s/breto! {:packages []} ["install" "@pinned"] {:io io})
    (is (str/includes? (slurp (path "bin" "a")) "a 0.9.0"))
    (is (str/includes? (:out (s/breto! {:packages []} ["uninstall" "@pinned"] {:io io})) "1 removed"))
    (is (not (fs/exists? (path "bin" "a"))))))

(deftest activation-leaves-commands-breto-did-not-link-alone
  (let [io (world)]
    (fs/create-dirs (path "bin"))
    (spit (path "bin" "a") "mine")
    (let [{:keys [code out]} (s/breto! {:packages ["a"]} ["update"] {:io io})]
      (is (= 0 code) out)
      (is (= "mine" (slurp (path "bin" "a"))))
      (is (str/includes? out "was not linked by breto")))))

(deftest two-groups-pinning-one-package-keep-the-first-pin
  (let [groups {"@old" {:members ["go@1.22" "gopls"]} "@new" {:members ["go@1.23" "delve"]}}]
    (is (= ["go@1.22" "gopls" "delve"] (groups/expand groups ["@old" "@new"])))
    (is (= ["go@1.24" "gopls" "delve"] (groups/expand groups ["@old" "@new" "go@1.24"]))
        "a package the project lists itself still wins")))
