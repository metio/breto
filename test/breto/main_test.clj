;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.main-test
  (:require [babashka.fs :as fs]
            [breto.main :as main]
            [breto.report :as report]
            [breto.runner :as runner]
            [breto.support :as s]
            [clojure.test :refer [deftest is use-fixtures]]))

(use-fixtures :each s/with-root)

(deftest run-and-exec-pass-on-the-exit-code-of-the-program
  (is (= 7 (main/exit-code "run" 7)))
  (is (= 7 (main/exit-code "exec" 7)))
  (is (= 1 (main/exit-code "install" 7)) "other commands fail with 1")
  (is (= 0 (main/exit-code "run" 0)))
  (is (= 1 (main/exit-code "run" 300)) "a code beyond what a process can exit with stays a failure")
  (is (= 3 (main/exit-code "env" :breto.main/missing))))

(deftest a-misspelled-option-is-refused
  (let [problem (try (main/parse ["update" "--dry-rnu"]) nil
                     (catch clojure.lang.ExceptionInfo e (ex-data e)))]
    (is (= :usage (:breto/problem problem))))
  (is (= {:dry-run true :verify false :debug true :dir "x"}
         (:opts (main/parse ["update" "--dry-run" "--no-verify" "-d" "--dir" "x"]))))
  (is (= ["run" "lint" "--fix"] (:args (main/parse ["run" "lint" "--fix"])))
      "breto run leaves the options of the command it runs alone"))

(deftest options-follow-one-spec
  (is (= {:args ["env" "false"] :opts {:install true}} (main/parse ["env" "--install" "false"]))
      "a switch takes no value; --no-install turns it off")
  (is (= {:install false} (:opts (main/parse ["env" "--no-install"]))))
  (is (= ["gc" "--keep"] (:args (main/parse ["gc" "--" "--keep"]))) "-- ends the options")
  (is (= {:args ["run" "lint" "--fix"] :opts {:dir "a"}} (main/parse ["run" "--dir" "a" "lint" "--fix"]))
      "run reads its own options up to the command it runs")
  (is (= {:args ["frobnicate"] :opts {}} (main/parse ["frobnicate" "--anything"]))
      "an unknown command comes back alone, for the usage text")
  (doseq [argv [["update" "--keep" "1" "--keep" "2"] ["gc" "--keep" "-1"] ["update" "--debug=yes"]]]
    (is (= :usage (try (main/parse argv) nil (catch clojure.lang.ExceptionInfo e (:breto/problem (ex-data e)))))
        (pr-str argv))))

(deftest an-unknown-command-prints-the-usage
  (is (= 2 (main/run ["frobnicate"])))
  (is (= 0 (main/run ["help"]))))

(deftest an-unknown-platform-is-refused
  (let [config (str (fs/create-temp-file {:suffix ".edn"}))
        problem #(try (runner/context %) nil (catch clojure.lang.ExceptionInfo e (:breto/problem (ex-data e))))]
    (spit config "{}")
    (is (= :usage (problem {:config config :platform "linux-amd64"})))
    (spit config "{:platform \"windows-x86_64\"}")
    (is (= :usage (problem {:config config})))
    (is (= "darwin-aarch64" (get-in (runner/context {:config config :platform "darwin-aarch64"}) [:config :platform]))
        "--platform replaces the configured one")))

(deftest a-dry-run-is-refused-where-it-would-change-the-store
  (doseq [command ["update" "install" "lock" "use"]]
    (is (= :usage (try (main/refuse-unsupported! command {:dry-run true}) nil
                       (catch clojure.lang.ExceptionInfo e (:breto/problem (ex-data e)))))
        command))
  (doseq [command ["gc" "uninstall" "sync"]]
    (is (nil? (main/refuse-unsupported! command {:dry-run true})) command))
  (is (nil? (main/refuse-unsupported! "update" {}))))

(deftest breto-update-dry-run-exits-before-touching-anything
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"has no --dry-run"
        (main/run ["update" "--dry-run"] {:io (fn [& _] (throw (ex-info "network used" {})))}))))

(deftest a-command-that-returned-is-no-longer-running
  (report/save! {:command "env" :results [{:package "registry-x" :status :installed}] :running true :total 1})
  (report/save! {:command "update" :results [] :running true :total 3})
  (runner/settle! "env")
  (let [runs (into {} (map (juxt :command identity)) (report/load-runs))]
    (is (nil? (:running (runs "env"))))
    (is (= [{:package "registry-x" :status :installed}] (:results (runs "env"))))
    (is (:running (runs "update")) "another command's run is left alone")))

(deftest settling-leaves-another-process-s-run-of-the-same-command-alone
  (report/save! {:command "update" :results [{:package "x" :status :installed}]})
  (report/save! {:command "update" :results [] :running true :total 3 :pid (inc (.pid (java.lang.ProcessHandle/current)))})
  (runner/settle! "update")
  (let [[run] (report/load-runs)]
    (is (:running run) "the run of another process is still running")
    (is (= [] (:results run)))))

(deftest the-readme-puts-options-of-run-and-exec-before-the-command
  (let [readme (slurp "README.md")]
    (doseq [command ["run" "exec"]
            :let [synopsis (re-find (re-pattern (str "`breto " command " [^`]*`")) readme)]]
      (is (some? synopsis))
      (is (re-find #"\[--dir DIR\] \[?COMMAND" synopsis)
          (str synopsis " places --dir where run and exec hand it to the program"))
      (is (= {:args [command "tool" "--dir" "x"] :opts {}}
             (main/parse [command "tool" "--dir" "x"]))
          "everything after the command name belongs to the program"))))
