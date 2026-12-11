;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.secrets-test
  (:require [babashka.fs :as fs]
            [breto.command :as command]
            [breto.profile :as profile]
            [breto.project :as project]
            [breto.secrets :as secrets]
            [breto.support :as s :refer [path]]
            [briko.secret :as secret]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(defn- project! [data]
  (fs/create-dirs (path "app"))
  (spit (path "app" ".breto.edn") (pr-str (merge {:packages []} data))))

(defn- breto!
  "Runs breto in the test home with `io` over the fake network and returns
  its exit code, stdout and stderr."
  [io & args]
  (let [err (java.io.StringWriter.)
        result (binding [*err* err]
                 (s/breto! {} args {:io (merge (s/fake-io {} {} (atom [])) io)}))]
    (assoc result :err (str err))))

(defn- counting-fetch
  "A fetch answering `values`, spec -> value, and the specs it was asked for."
  [values]
  (let [asked (atom [])]
    [(fn [k spec] (swap! asked conj [k spec]) (get values spec))
     asked]))

(def ^:private token {:command ["pasejo" "secret" "show" "--line" "1" "token"]})

(deftest specs-are-told-apart-from-plain-values-as-briko-does
  (doseq [v ["plain" "" {:command ["x"]} {:env "X"} {:file "/f"} {:credential "c"}
             {:command ["x"] :env "Y"} {:other "x"} {} [:command "x"] nil]]
    (is (= (boolean (secret/spec? v)) (secrets/spec? v)) (pr-str v))))

(deftest env-values-are-strings-or-well-formed-secrets
  (is (nil? (command/env-problems {"A" "plain" "B" token "C" {:env "X"} "D" {:file "{project}/t"}
                                   "E" {:credential "tofu"}})))
  (testing "a message names the variable and the shape, never the value"
    (let [problems (command/env-problems {"A" {:command "pasejo show hunter2"}
                                          "B" {:command [] }
                                          "C" {:credential "../hunter2"}
                                          "D" {:env "X" :file "/hunter2"}
                                          "E" 42})]
      (is (= [":env A :command is a vector of a program and its arguments, run without a shell"
              ":env B :command is a vector of a program and its arguments, run without a shell"
              ":env C :credential is the bare name of a systemd credential"
              (str ":env D is a string or a secret {:command [PROGRAM ARG...]}, {:env NAME},"
                   " {:file PATH} or {:credential NAME}")
              (str ":env E is a string or a secret {:command [PROGRAM ARG...]}, {:env NAME},"
                   " {:file PATH} or {:credential NAME}")]
             problems))
      (is (not-any? #(str/includes? % "hunter2") problems))))
  (testing "a secret may not go into a refused variable either"
    (is (str/starts-with? (first (command/env-problems {"BRETO_TOKEN" token})) ":env may not set BRETO_TOKEN"))))

(deftest an-invalid-secret-fails-validation-of-every-layer
  (is (= [":env T :command is a vector of a program and its arguments, run without a shell"]
         (project/problems {:env {"T" {:command "pass show x"}}})))
  (is (= ["command deploy: :env T :file is a path"]
         (project/problems {:commands {"deploy" {:run ["deploy"] :env {"T" {:file ""}}}}})))
  (is (= ["option prod of profile kube: :env T :env names a variable"]
         (profile/problems {"kube" {"prod" {:env {"T" {:env "A=B"}}}}})))
  (project! {:env {"T" {:command "pass show x"}}})
  (let [e (try (breto! {} "env" "--dir" (path "app")) nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= :invalid-project (:breto/problem (ex-data e))))
    (is (str/includes? (ex-message e) ":env T :command is a vector of a program and its arguments"))))

(deftest run-fetches-each-secret-once-for-the-commands-it-runs
  (project! {:env {"TOKEN" token}
             :profiles {"cloud" {"prod" {:env {"CLOUD_KEY" {:env "CLOUD_KEY_SOURCE"}}}}}
             :commands {"plan" {:run ["tofu" "plan"] :env {"STATE_KEY" {:file "{project}/state.key"}}}
                        "apply" {:run ["tofu" "apply"] :depends ["plan"]}
                        "nuke" {:run ["nuke"] :env {"NUKE_KEY" {:credential "nuke"}}}}})
  (is (= 0 (:code (breto! {} "profile" "cloud" "prod" "--dir" (path "app")))))
  (let [[fetch asked] (counting-fetch {token "t0ken"
                                       {:env "CLOUD_KEY_SOURCE"} "cl0ud"
                                       {:file (str (path "app") "/state.key")} "st4te"})
        runs (atom [])
        {:keys [code err]} (breto! {:fetch-secret fetch :exec (fn [invocation] (swap! runs conj invocation) 0)}
                                   "run" "--dir" (path "app") "apply")
        [plan apply] @runs]
    (is (= 0 code) err)
    (is (= [["tofu" "plan"] ["tofu" "apply"]] (map :command @runs)))
    (is (= {"TOKEN" "t0ken" "CLOUD_KEY" "cl0ud" "STATE_KEY" "st4te"}
           (select-keys (:env plan) ["TOKEN" "CLOUD_KEY" "STATE_KEY" "NUKE_KEY"])))
    (is (= {"TOKEN" "t0ken" "CLOUD_KEY" "cl0ud"}
           (select-keys (:env apply) ["TOKEN" "CLOUD_KEY" "STATE_KEY" "NUKE_KEY"])))
    (is (= #{"TOKEN" "CLOUD_KEY" "STATE_KEY"} (set (map first @asked))))
    (is (= 3 (count @asked)) "each secret once, though two commands use the project's and the profile's")
    (is (not-any? #(= "NUKE_KEY" (first %)) @asked) "a command outside the run fetches nothing")
    (is (not (str/includes? err "t0ken")))))

(deftest a-run-stopped-early-fetches-none-of-the-later-secrets
  (project! {:commands {"plan" {:run ["tofu" "plan"]}
                        "apply" {:run ["tofu" "apply"] :depends ["plan"] :env {"TOKEN" token}}}})
  (let [[fetch asked] (counting-fetch {token "t0ken"})
        {:keys [code]} (breto! {:fetch-secret fetch :exec (constantly 4)} "run" "--dir" (path "app") "apply")]
    (is (= 4 code))
    (is (empty? @asked))))

(deftest env-and-the-hook-leave-secrets-unset-without-fetching-them
  (project! {:env {"TOKEN" token "REGION" "eu"}
             :profiles {"cloud" {"prod" {:env {"CLOUD_KEY" {:env "CLOUD_KEY_SOURCE"}}}}}})
  (is (= 0 (:code (breto! {} "profile" "cloud" "prod" "--dir" (path "app")))))
  (let [fetch (fn [k _] (throw (AssertionError. (str "breto env fetched " k))))]
    (doseq [args [["env" "--dir" (path "app")]
                  ["env" "--enter" "--no-install" "--dir" (path "app")]
                  ["env" "--shell" "fish" "--dir" (path "app")]
                  ["env" "--shell" "github" "--dir" (path "app")]]]
      (testing (str/join " " args)
        (let [{:keys [code out err]} (apply breto! {:fetch-secret fetch} args)]
          (is (= 0 code) err)
          (is (str/includes? out "REGION"))
          (is (not (str/includes? out "TOKEN")))
          (is (not (str/includes? out "CLOUD_KEY")))
          (is (not (str/includes? out "pasejo")))
          (is (= 1 (count (filter #(str/includes? % "breto run supplies") (str/split-lines err)))))
          (is (str/includes? err "[INFO] CLOUD_KEY, TOKEN hold secrets, which breto run supplies")))))))

(deftest a-secret-renders-its-templates-and-is-read-through-briko
  (spit (path "token") "s3cret\nlogin: me\n")
  (project! {:env {"TOKEN" {:file "{project}/../token"}} :commands {"show" {:run ["show"]}}})
  (let [runs (atom [])
        {:keys [code err]} (breto! {:exec (fn [invocation] (swap! runs conj invocation) 0)}
                                   "run" "--dir" (path "app") "show")]
    (is (= 0 code) err)
    (is (= "s3cret" (get-in (first @runs) [:env "TOKEN"])))))

(deftest a-failing-secret-names-the-variable-and-never-the-value
  (project! {:env {"TOKEN" {:command ["sh" "-c" "echo hunter2-value; exit 3"]}}
             :commands {"show" {:run ["show"]}}})
  (let [runs (atom [])
        e (try (breto! {:exec (fn [invocation] (swap! runs conj invocation) 0)} "run" "--dir" (path "app") "show")
               nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= :secret-unavailable (:breto/problem (ex-data e))))
    (is (= "TOKEN" (:variable (ex-data e))))
    (is (str/includes? (ex-message e) "exited with 3"))
    (is (not (str/includes? (ex-message e) "hunter2")))
    (is (not (str/includes? (pr-str (ex-data e)) "hunter2")))
    (is (nil? (ex-cause e)) "the refusal is not chained, so no trace prints it")
    (is (empty? @runs) "no command starts without its secret")))

(defn- refusing-fetch
  "A fetch that fails the test when breto asks it for any secret."
  [k _]
  (throw (AssertionError. (str "fetched the secret of " k))))

(deftest a-variable-the-caller-exported-keeps-its-value-without-a-fetch
  (project! {:env {"TOKEN" token "REGION" "eu"}
             :commands {"apply" {:run ["tofu" "apply"]}}})
  (let [runs (atom [])
        {:keys [code err]} (breto! {:fetch-secret refusing-fetch
                                    :getenv {"TOKEN" "from-caller" "REGION" "us"}
                                    :exec (fn [invocation] (swap! runs conj invocation) 0)}
                                   "run" "--dir" (path "app") "apply")]
    (is (= 0 code) err)
    (is (= "from-caller" (get-in (first @runs) [:env "TOKEN"])))
    (is (= "eu" (get-in (first @runs) [:env "REGION"])) "a plain value still replaces the inherited one")))

(deftest an-empty-inherited-variable-is-fetched
  (project! {:env {"TOKEN" token} :commands {"apply" {:run ["tofu" "apply"]}}})
  (doseq [inherited [{"TOKEN" ""} {}]]
    (testing (pr-str inherited)
      (let [[fetch asked] (counting-fetch {token "t0ken"})
            runs (atom [])
            {:keys [code err]} (breto! {:fetch-secret fetch :getenv inherited
                                        :exec (fn [invocation] (swap! runs conj invocation) 0)}
                                       "run" "--dir" (path "app") "apply")]
        (is (= 0 code) err)
        (is (= [["TOKEN" token]] @asked))
        (is (= "t0ken" (get-in (first @runs) [:env "TOKEN"])))))))

(deftest a-spec-is-still-fetched-for-a-variable-the-caller-left-unset
  (let [[fetch asked] (counting-fetch {token "t0ken"})
        resolve-secret (secrets/resolver fetch {"A" "given"})]
    (is (= {"A" "given" "B" "t0ken" "C" "plain"}
           (secrets/resolve-env resolve-secret {"A" token "B" token "C" "plain"})))
    (is (= [["B" token]] @asked))))

(deftest env-ignores-inherited-secret-variables-as-before
  (project! {:env {"TOKEN" token "REGION" "eu"}})
  (let [{:keys [code out err]} (breto! {:fetch-secret refusing-fetch :getenv {"TOKEN" "from-caller"}}
                                       "env" "--dir" (path "app"))]
    (is (= 0 code) err)
    (is (str/includes? out "REGION"))
    (is (not (str/includes? out "TOKEN")))
    (is (not (str/includes? out "from-caller")))
    (is (str/includes? err "[INFO] TOKEN holds a secret, which breto run supplies"))))
