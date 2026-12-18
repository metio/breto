;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.run-test
  (:require [babashka.fs :as fs]
            [breto.diagnose :as diagnose]
            [breto.run :as run]
            [briko.process.fake :as fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defn- program-with-head? [& head]
  (let [file (fs/create-temp-file)]
    (try
      (fs/write-bytes file (byte-array (map unchecked-byte head)))
      (run/program? file)
      (finally (fs/delete file)))))

(deftest scripts-and-native-binaries-are-programs
  (is (program-with-head? 0x23 0x21 0x2f 0x62))
  (is (program-with-head? 0x23 0x21))
  (is (program-with-head? 0x7f 0x45 0x4c 0x46 0x02))
  (is (program-with-head? 0xcf 0xfa 0xed 0xfe))
  (is (program-with-head? 0xca 0xfe 0xba 0xbe)))

(deftest data-is-no-program
  (is (not (program-with-head? 0x50 0x4b 0x03 0x04)))
  (is (not (program-with-head? 0x23)))
  (is (not (program-with-head?))))

(deftest limits-become-the-properties-of-a-scope
  (is (= ["systemd-run" "--user" "--scope" "--quiet" "--expand-environment=no" "--unit=breto-x-1"
          "--property" "CPUQuota=150%" "--property" "MemoryMax=14G" "--property" "MemorySwapMax=0"
          "--property" "IOWeight=50" "--" "/bin/test" "a"]
         (run/limited ["/bin/test" "a"] "breto-x-1" {:cpus 1.5 :memory "14G" :io-weight 50})))
  (is (= ["CPUQuota=600%"] (run/scope-properties {:cpus 6})))
  (is (re-matches #"breto-ci-stories_x-[0-9a-f]{8}" (run/scope-name "ci-stories x"))))

(deftest limits-need-a-user-manager-and-stay-off-on-ci
  (let [runtime (fs/create-temp-dir)
        all #(when (#{"systemd-run" "systemctl"} %) %)]
    (try
      (is (= :unavailable (run/limits-mode {"XDG_RUNTIME_DIR" (str runtime)} all (constantly 259))))
      (fs/create-file (fs/path runtime "bus"))
      (is (= :on (run/limits-mode {"XDG_RUNTIME_DIR" (str runtime)} all (constantly 259))))
      (is (= :unavailable (run/limits-mode {"XDG_RUNTIME_DIR" (str runtime)} all (constantly 253))))
      (is (= :unavailable (run/limits-mode {"XDG_RUNTIME_DIR" (str runtime)} all (constantly nil))))
      (is (= :ci (run/limits-mode {"XDG_RUNTIME_DIR" (str runtime) "CI" "true"} all (constantly 259))))
      (is (= :unavailable (run/limits-mode {"XDG_RUNTIME_DIR" (str runtime)} (constantly nil) (constantly 259))))
      (is (= :unavailable (run/limits-mode {} all (constantly 259))))
      (finally (fs/delete-tree runtime)))))

(defn- scopes? []
  (= :on (run/limits-mode #(System/getenv %) #(some-> (fs/which %) str))))

(deftest a-limited-command-runs-in-a-capped-scope
  (if-not (scopes?)
    (println "skipping a-limited-command-runs-in-a-capped-scope: no user systemd manager, or CI")
    (let [dir (fs/create-temp-dir)
          out (fs/path dir "out")]
      (try
        (is (= 0 (run/exec! {:command ["sh" "-c" (str "cat /sys/fs/cgroup$(cut -d: -f3 /proc/self/cgroup)/memory.max > " out
                                                      "; echo \"${CAPPED} ${#CAPPED}\" >> " out)]
                             :env {"CAPPED" "yes"} :dir dir :name "probe" :limits {:memory "64M"}})))
        (is (= ["67108864" "yes 3"] (str/split-lines (slurp (str out)))))
        (testing "the kernel stopping it for its memory is reported"
          (let [err (java.io.StringWriter.)
                code (binding [*err* err]
                       (run/exec! {:command ["sh" "-c" "x=$(head -c 200000000 /dev/zero | tr '\\0' a); echo ${#x}"]
                                   :env {} :dir dir :name "hungry" :limits {:memory "32M"}}))]
            (is (not= 0 code))
            (is (str/includes? (str err) "the command hungry ran out of memory under its :limits of 32M"))))
        (finally (fs/delete-tree dir))))))

(deftest exec-hands-the-program-the-terminal-without-a-deadline
  (let [script (fake/runner [[(constantly true) {:exit 3}]])
        code (run/exec! {:command ["/bin/true" "a b"] :env {"K" "v"} :dir "/tmp" :runner script})
        [{:keys [argv opts]}] (fake/calls script)]
    (is (= 3 code))
    (is (= ["/bin/true" "a b"] argv))
    (is (= {:in :inherit :out :inherit :err :inherit :timeout-ms :none :stop-on-exit? false :dir "/tmp"}
           (select-keys opts [:in :out :err :timeout-ms :stop-on-exit? :dir])))
    (is (= "v" (get-in opts [:extra-env "K"])))))

(deftest exec-of-a-program-that-cannot-start-throws
  (let [script (fake/runner [[(constantly true) (fake/not-launched)]])]
    (is (= :command-cannot-start (:breto/problem (ex-data (try (run/exec! {:command ["/bin/true"] :env {} :dir "/tmp" :runner script}) nil (catch clojure.lang.ExceptionInfo e e))))))))

(deftest exec-runs-a-real-program-with-the-terminal
  (is (= 4 (run/exec! {:command ["sh" "-c" "exit 4"] :env {} :dir (str (fs/temp-dir))}))))

(deftest arguments-for-a-command-that-runs-nothing-are-refused
  (let [ran (atom [])
        exec (fn [{:keys [name command]}] (swap! ran conj [name command]) 0)
        order [["lint" {:run "lint"}] ["check" {:depends ["lint"]}]]
        opts {:dir "/p" :env {} :path "/bin" :vars {}}]
    (is (= :usage (try (run/run-order! order (assoc opts :args ["--fix"]) exec) nil
                       (catch clojure.lang.ExceptionInfo e (:breto/problem (ex-data e))))))
    (is (empty? @ran) "nothing runs")
    (is (= 0 (run/run-order! order (assoc opts :args []) exec)) "without arguments it runs its :depends")
    (is (= ["lint"] (map first @ran)))))

(defn- sh-output [script dir]
  (let [vars (run/template-vars dir (str dir "/bin") (str dir "/homes") "linux-x86_64")
        p (.start (ProcessBuilder. ^java.util.List (run/invocation "show" {:run script} [] vars)))]
    (.waitFor p)
    (slurp (.getInputStream p))))

(deftest a-string-run-reads-template-values-as-text
  (let [dir "/tmp/a b $(echo X) `echo Y` it's \\ \"q\""]
    (testing "inside double quotes"
      (is (= (str dir "\n") (sh-output "echo \"{project}\"" dir))))
    (testing "inside single quotes"
      (is (= (str dir "\n") (sh-output "echo '{project}'" dir))))
    (testing "unquoted, as one word"
      (is (= (str dir "\n") (sh-output "printf '%s\\n' {project}" dir))))
    (testing "next to other text and with the other values"
      (is (= (str "x" dir "/bin y linux\n") (sh-output "echo \"x{bin}\" y {os}" dir))))
    (testing "braces of the shell and unknown names stay as written"
      (is (= "{nope} z\n" (sh-output "v=z; echo {nope} ${v}" dir))))))

(deftest exec-of-a-command-that-cannot-start-names-the-command-and-its-directory
  (let [e (try (run/exec! {:command ["true"] :env {"PATH" "/usr/bin:/bin"} :dir "/nonexistent/x" :name "t"})
               nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= :command-cannot-start (:breto/problem (ex-data e))))
    (is (= {:command "t" :dir "/nonexistent/x"} (select-keys (ex-data e) [:command :dir])))
    (is (not= "breto failed in a way it has no explanation for."
              (:summary (diagnose/diagnose e {}))))))
