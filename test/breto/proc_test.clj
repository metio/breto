;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.proc-test
  (:require [babashka.fs :as fs]
            [breto.proc :as proc]
            [breto.signature :as signature]
            [breto.support :as s]
            [briko.process.fake :as fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is use-fixtures]]))

(use-fixtures :each s/with-root)

(deftest commands-run-as-separate-arguments
  (is (= {:exit 3 :out "a b|c\n" :err "oops\n"}
         (proc/run-command ["sh" "-c" "printf '%s|%s\\n' \"$1\" \"$2\"; echo oops >&2; exit 3" "sh" "a b" "c"]))))

(deftest bounded-commands-run-as-separate-arguments
  (is (= {:exit 0 :out "a b\n" :err ""}
         (proc/run-bounded {:command ["sh" "-c" "echo \"$1\"" "sh" "a b"] :env {} :timeout 10}))))

(deftest bounded-commands-stop-every-process-they-started
  (let [pid-file (s/path "child.pid")
        started (System/nanoTime)
        result (proc/run-bounded {:command ["sh" "-c" (str "sleep 30 & echo $! > " pid-file "; wait")]
                                  :env {} :timeout 1})
        child (parse-long (str/trim (slurp pid-file)))]
    (is (:timed-out result))
    (is (< (/ (- (System/nanoTime) started) 1e9) 10))
    (is (not (some-> (java.lang.ProcessHandle/of child) (.orElse nil) .isAlive)) "the child is killed too")))

(deftest bounded-commands-close-stdin
  (is (= {:exit 0 :out "eof\n" :err ""}
         (proc/run-bounded {:command ["sh" "-c" "cat >/dev/null; echo eof"] :env {} :timeout 10}))))

(deftest a-program-that-cannot-start-throws-cannot-start
  (is (= :cannot-start (:breto/problem (ex-data (try (proc/run-bounded {:command ["/nonexistent/breto-hook"] :env {} :timeout 10}) nil (catch clojure.lang.ExceptionInfo e e))))))
  (is (= :cannot-start (:breto/problem (ex-data (try (proc/run-command ["/nonexistent/breto-tool"]) nil (catch clojure.lang.ExceptionInfo e e)))))))

(deftest output-past-the-bound-is-refused
  (let [e (try (proc/run-bounded {:command ["sh" "-c" (str "head -c " (inc proc/max-out-bytes) " /dev/zero")]
                                  :env {} :timeout 30})
               nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= :output-too-large (:breto/problem (ex-data e))))))

(deftest commands-in-a-directory-run-without-the-unset-variables
  (let [{:keys [exit out]} (proc/run-in {:command ["sh" "-c" "echo \"${HOME-none} $EXTRA\""] :env {"EXTRA" "x"}
                                         :unset ["HOME"] :dir (s/path)})]
    (is (= 0 exit))
    (is (= "none x\n" out))))

;; Builds (run-in)

(deftest builds-keep-the-end-of-a-long-error-output
  (let [{:keys [exit err]} (proc/run-in {:command ["sh" "-c" "head -c 300000 /dev/zero | tr '\\0' x >&2; echo >&2; echo the build failed >&2; exit 1"]
                                          :env {} :dir (s/path)})]
    (is (= 1 exit))
    (is (str/ends-with? err "the build failed\n"))))

(deftest builds-keep-all-of-a-large-output
  (let [{:keys [exit out]} (proc/run-in {:command ["sh" "-c" "head -c 2097152 /dev/zero | tr '\\0' x"]
                                          :env {} :dir (s/path)})]
    (is (= 0 exit))
    (is (= 2097152 (count out)))))

(deftest a-build-that-cannot-start-throws-cannot-start
  (is (= :cannot-start (:breto/problem (ex-data (try (proc/run-in {:command ["/nonexistent/breto-build"] :env {} :dir (s/path)}) nil (catch clojure.lang.ExceptionInfo e e)))))))

(deftest a-variable-both-added-and-unset-is-unset
  (let [{:keys [out]} (proc/run-in {:command ["sh" "-c" "echo \"${BRETO_BOTH-none}\""] :env {"BRETO_BOTH" "x"}
                                    :unset ["BRETO_BOTH"] :dir (s/path)})]
    (is (= "none\n" out))))

(deftest builds-read-a-closed-stdin
  (is (= "eof\n" (:out (proc/run-in {:command ["sh" "-c" "cat >/dev/null; echo eof"] :env {} :dir (s/path)})))))

(deftest builds-run-without-a-deadline-and-keep-the-end-of-stderr
  (let [runner (fake/runner [[["true"] {:exit 0}]])]
    (proc/run-in {:command ["true"] :env {} :dir (s/path) :runner runner})
    (let [[{:keys [opts]}] (fake/calls runner)]
      (is (= :none (:timeout-ms opts)))
      (is (= :tail (:err-keep opts)))
      (is (= proc/max-build-err-bytes (:max-err-bytes opts))))))

(deftest commands-run-through-the-runner-they-are-given
  (let [runner (fake/runner [[["cosign" "version"] {:exit 0 :out "v3\n"}]
                             [["slow"] (fake/timed-out)]
                             [["gone"] (fake/not-launched "no such file")]
                             [["chatty"] {:exit 0 :out-truncated? true}]])]
    (is (= {:exit 0 :out "v3\n" :err ""} (proc/run-command ["cosign" "version"] runner)))
    (is (= :timed-out (:breto/problem (ex-data (try (proc/run-command ["slow"] runner) nil
                                                    (catch clojure.lang.ExceptionInfo e e))))))
    (is (= {:exit nil :out "" :err "" :timed-out true}
           (proc/run-bounded {:command ["slow"] :env {} :timeout 1 :runner runner})))
    (is (= :cannot-start (:breto/problem (ex-data (try (proc/run-bounded {:command ["gone"] :env {} :timeout 1 :runner runner}) nil (catch clojure.lang.ExceptionInfo e e))))))
    (is (= :output-too-large (:breto/problem (ex-data (try (proc/run-in {:command ["chatty"] :env {} :runner runner}) nil
                                                           (catch clojure.lang.ExceptionInfo e e))))))
    (is (= [[:run ["cosign" "version"] (* 1000 proc/command-timeout)]
            [:run ["slow"] (* 1000 proc/command-timeout)]
            [:run ["slow"] 1000]
            [:run ["gone"] 1000]
            [:run ["chatty"] :none]]
           (map (fn [{:keys [op argv opts]}] [op argv (:timeout-ms opts)]) (fake/calls runner))))))

(deftest build-output-past-the-bound-is-refused
  (let [e (try (proc/run-in {:command ["sh" "-c" (str "head -c " (inc proc/max-out-bytes) " /dev/zero")]
                             :env {} :dir (s/path)})
               nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= :output-too-large (:breto/problem (ex-data e))))))

(defn- fake-cosign
  "A script standing in for cosign that records its arguments and exits with
  `exit`."
  [exit]
  (let [script (s/path "cosign")
        log (s/path "cosign.args")]
    (spit script (str "#!/bin/sh\nprintf '%s\\n' \"$@\" > " log "\nexit " exit "\n"))
    (fs/set-posix-file-permissions script "rwxr-xr-x")
    [(str script) log]))

(deftest signatures-are-checked-by-a-real-process
  (let [[cosign log] (fake-cosign 0)
        sig {:identity "https://example.test/release.yml@refs/heads/main" :issuer "https://issuer.test"}]
    (signature/verify! proc/run-command cosign sig "/tmp/file" "/tmp/bundle" {:signed "file"})
    (is (= ["verify-blob" "--bundle" "/tmp/bundle"
            "--certificate-identity" "https://example.test/release.yml@refs/heads/main"
            "--certificate-oidc-issuer" "https://issuer.test" "/tmp/file"]
           (str/split-lines (slurp (str log)))))
    (let [[cosign] (fake-cosign 1)
          e (try (signature/verify! proc/run-command cosign sig "/tmp/file" "/tmp/bundle" {:signed "file"}) nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (= :signature-invalid (:breto/problem (ex-data e)))))))

(deftest a-finder-reads-its-rows-on-stdin-and-answers-on-stdout
  (is (= {:exit 0 :out "b\tsecond\n"}
         (proc/pick ["sh" "-c" "tail -n 1"] "a\tfirst\nb\tsecond\n")))
  (is (= 130 (:exit (proc/pick ["sh" "-c" "exit 130"] "a\n")))))

(deftest a-finder-runs-without-a-deadline-and-with-stderr-on-the-terminal
  (let [runner (fake/runner [[(constantly true) {:exit 0 :out "a\n"}]])]
    (is (= {:exit 0 :out "a\n"} (proc/pick ["fzf" "--multi"] "a\n" runner)))
    (let [[{:keys [opts]}] (fake/calls runner)]
      (is (= :none (:timeout-ms opts)))
      (is (true? (:inherit-err? opts)))
      (is (= "a\n" (:in opts))))))

(deftest a-finder-that-cannot-start-throws-cannot-start
  (is (= :cannot-start (:breto/problem (ex-data (try (proc/pick ["/nonexistent/breto-finder"] "a\n") nil (catch clojure.lang.ExceptionInfo e e)))))))
