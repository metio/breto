;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.hooks-test
  (:require [breto.commands]
            [breto.config :as config]
            [breto.doctor :as doctor]
            [breto.hooks :as hooks]
            [breto.proc :as proc]
            [breto.support :as s]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(defn- with-defaults [m]
  (merge (select-keys (config/defaults) [:hooks :notifier :messages :hook-timeout]) m))

(def ^:private everything (constantly "/usr/bin/x"))

(deftest default-settings-are-valid
  (is (empty? (hooks/problems (with-defaults {})))))

(deftest invalid-settings-are-named
  (let [problems (hooks/problems (with-defaults {:hooks {:done ["x"] :installed "notify-send"}
                                                 :notifier "notify-send"
                                                 :messages {:installed 1}
                                                 :hook-timeout 0}))
        text (str/join "\n" problems)]
    (is (= 5 (count problems)))
    (is (str/includes? text ":hooks :done is not an event"))
    (is (str/includes? text ":hooks :installed must be :notify or a vector of strings"))
    (is (str/includes? text ":notifier must be"))
    (is (str/includes? text ":messages must map events to strings"))
    (is (str/includes? text ":hook-timeout"))))

(deftest auto-picks-the-notifier-of-the-operating-system
  (is (= "notify-send" (first (hooks/auto-notifier "Linux" everything))))
  (is (= "notify-send" (first (hooks/auto-notifier "FreeBSD" everything))))
  (is (= "osascript" (first (hooks/auto-notifier "Mac OS X" everything))))
  (is (nil? (hooks/auto-notifier "Windows 11" everything)))
  (is (nil? (hooks/auto-notifier "Linux" (constantly nil))))
  (is (= ["x"] (hooks/notifier {:notifier ["x"]} "Linux" (constantly nil)))))

(deftest hooks-get-values-as-separate-arguments-and-environment
  (let [version "1.0; rm -rf ~ $(id)"
        {:keys [command env]} (hooks/invocation {:hooks {:installed ["log" "{package}" "{version}"]}} nil :installed
                                                {:event "installed" :package "tool" :version version})]
    (is (= ["log" "tool" version] command))
    (is (= {"BRETO_EVENT" "installed" "BRETO_PACKAGE" "tool" "BRETO_VERSION" version} env))))

(deftest notify-renders-the-message-into-the-notifier
  (let [notifier ["notify" "{urgency}" "{title}" "{message}"]
        vars {:event "installed" :package "tool" :version "1.2"}]
    (is (= ["notify" "low" "breto" "tool 1.2 installed"]
           (:command (hooks/invocation {:hooks {:installed :notify}} notifier :installed vars))))
    (is (= ["notify" "low" "breto" "tool is now 1.2"]
           (:command (hooks/invocation {:hooks {:installed :notify} :messages {:installed "{package} is now {version}"}}
                                       notifier :installed vars))))
    (is (= "tool 1.2 installed"
           (get (:env (hooks/invocation {:hooks {:installed :notify}} notifier :installed vars)) "BRETO_MESSAGE")))))

(deftest events-without-a-hook-run-nothing
  (is (nil? (hooks/invocation {:hooks {:finished ["x"]}} nil :installed {}))))

(defn- problem [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(deftest unknown-placeholders-and-missing-notifiers-are-problems
  (is (= :hook (:breto/problem (problem #(hooks/invocation {:hooks {:installed ["x" "{nope}"]}} nil :installed {})))))
  (is (:no-notifier (problem #(hooks/invocation {:hooks {:installed :notify}} nil :installed
                                                {:package "a" :version "1"})))))

(defn- kind-world []
  (let [binary (s/file! "kind" "#!/bin/sh\necho kind\n")
        url "https://github.com/kubernetes-sigs/kind/releases/download/v0.33.0/kind-linux-amd64"
        other (s/file! "other" "#!/bin/sh\necho other\n")
        other-url "https://github.com/acme/other/releases/download/v1.0.0/other"]
    (s/define! "kind" {:source {:github "kubernetes-sigs/kind"} :asset "kind-linux-amd64"
                       :checksum "{asset}.sha256sum"})
    (s/define! "other" {:source {:github "acme/other"} :asset "other" :checksum "{asset}.sha256sum"})
    (s/define! "gone" {:source {:github "acme/gone"} :asset "gone"})
    (s/fake-io {url binary other-url other}
               {"https://github.com/kubernetes-sigs/kind/releases/latest" "{\"tag_name\":\"v0.33.0\"}"
                (str url ".sha256sum") (str (s/sha256 binary) "  kind-linux-amd64\n")
                "https://github.com/acme/other/releases/latest" "{\"tag_name\":\"v1.0.0\"}"
                (str other-url ".sha256sum") (str (s/sha256 other) "  other\n")}
               (atom []))))

(defn- update! [config run-hook]
  (let [err (java.io.StringWriter.)
        result (binding [*err* err]
                 (s/breto! (merge {:packages ["kind" "gone"]} config) ["update"]
                           {:io (assoc (kind-world) :run-hook run-hook)}))]
    (assoc result :err (str err))))

(deftest update-runs-hooks-per-package-and-once-at-the-end
  (let [calls (atom [])
        {:keys [code err]} (update! {:hooks {:installed ["on" "{package}" "{version}"]
                                             :failed ["fail" "{package}" "{stage}"]
                                             :finished ["end" "{installed}" "{failed}" "{summary}"]}}
                                    (fn [inv] (swap! calls conj inv) {:exit 0 :err ""}))]
    (is (= 1 code))
    (is (= [["on" "kind" "0.33.0"]
            ["fail" "gone" "resolve"]
            ["end" "1" "1" "breto update: 1 installed, 1 failed"]]
           (map :command @calls)))
    (is (every? #(= 30 (:timeout %)) @calls))
    (is (str/blank? err))))

(deftest finished-fires-only-when-something-was-installed-or-failed
  (is (false? (hooks/finished? [])))
  (is (false? (hooks/finished? [{:status :current} {:status :current :warnings ["superseded"]}])))
  (is (true? (hooks/finished? [{:status :current} {:status :installed}])))
  (is (true? (hooks/finished? [{:status :current} {:status :failed}])))
  (is (true? (hooks/finished? [{:status :installed} {:status :failed}])))
  (is (true? (hooks/finished? [{:status :current} {:status :something-new}])))
  (is (true? (hooks/finished? [{:package "x"}]))))

(defn- finished-calls [config]
  (let [calls (atom [])]
    (update! (merge {:hooks {:finished ["end" "{installed}" "{failed}" "{current}"]}} config)
             (fn [inv] (swap! calls conj (:command inv)) {:exit 0 :err ""}))
    @calls))

(deftest finished-stays-quiet-when-every-package-is-up-to-date
  (is (= [["end" "1" "0" "0"]] (finished-calls {:packages ["kind"]})))
  (is (= [] (finished-calls {:packages ["kind"]}))))

(deftest finished-fires-for-an-install-among-current-packages
  (is (= [["end" "1" "0" "0"]] (finished-calls {:packages ["kind"]})))
  (is (= [["end" "1" "0" "1"]] (finished-calls {:packages ["kind" "other"]}))))

(deftest finished-fires-for-a-failure-alone-and-among-current-packages
  (is (= [["end" "0" "1" "0"]] (finished-calls {:packages ["gone"]})))
  (is (= [["end" "1" "1" "0"]] (finished-calls {:packages ["kind" "gone"]})))
  (is (= [["end" "0" "1" "1"]] (finished-calls {:packages ["kind" "gone"]}))))

(deftest finished-fires-when-the-command-stops-after-a-batch
  (let [calls (atom [])
        thrown (with-redefs [breto.commands/retire-revoked (fn [_] (throw (ex-info "the store broke" {})))]
                 (try (update! {:hooks {:failed ["fail" "{package}"] :finished ["end" "{installed}" "{failed}"]}}
                               (fn [inv] (swap! calls conj (:command inv)) {:exit 0 :err ""}))
                      nil
                      (catch clojure.lang.ExceptionInfo e (ex-message e))))]
    (is (= "the store broke" thrown))
    (is (= [["fail" "gone"] ["end" "1" "1"]] @calls))))

(deftest a-command-without-batches-reports-invalid-settings-nowhere
  (let [{:keys [code err]} (update! {:hooks {:installed "on"}} (constantly {:exit 0 :err ""}))]
    (is (= 1 code))
    (is (= 1 (count (re-seq #"no hooks run" err)))))
  (let [err (java.io.StringWriter.)]
    (binding [*err* err]
      (s/breto! {:hooks {:installed "on"}} ["list"] {:io (assoc (kind-world) :run-hook (constantly {:exit 0}))}))
    (is (not (str/includes? (str err) "no hooks run")))))

(deftest failing-hooks-warn-without-failing-the-update
  (testing "a non-zero exit"
    (let [{:keys [code err out]} (update! {:packages ["kind"] :hooks {:installed ["on"]}}
                                          (constantly {:exit 3 :err "no session bus\n"}))]
      (is (= 0 code))
      (is (str/includes? out "[OK] kind 0.33.0 installed"))
      (is (str/includes? err "[WARN] the hook on exited with 3: no session bus"))))
  (testing "a timeout"
    (let [{:keys [err]} (update! {:packages ["gone"] :hooks {:finished ["on"]} :hook-timeout 5}
                                 (constantly {:exit nil :err "" :timed-out true}))]
      (is (str/includes? err "ran longer than 5 seconds"))))
  (testing "a program that cannot start"
    (let [{:keys [code err]} (update! {:packages ["other"] :hooks {:installed ["on"] :finished ["on"]}}
                                      (fn [_] (throw (java.io.IOException. "Cannot run program \"on\""))))]
      (is (= 0 code))
      (is (str/includes? err "the installed hook did not run: Cannot run program"))
      (is (str/includes? err "the finished hook did not run: Cannot run program")))))

(deftest invalid-settings-disable-hooks-with-one-warning
  (let [calls (atom 0)
        {:keys [code err]} (update! {:packages ["kind"] :hooks {:installed "on"}}
                                    (fn [_] (swap! calls inc) {:exit 0 :err ""}))]
    (is (= 0 code))
    (is (zero? @calls))
    (is (= 1 (count (re-seq #"\[WARN\]" err))))
    (is (str/includes? err "no hooks run: :hooks :installed must be"))))

(deftest hooks-are-real-processes-with-the-values-in-their-environment
  (is (= 0 (:exit (proc/run-bounded {:command ["sh" "-c" "test \"$BRETO_PACKAGE\" = kind"]
                                  :env {"BRETO_PACKAGE" "kind"} :timeout 10}))))
  (is (= 1 (:exit (proc/run-bounded {:command ["sh" "-c" "test \"$BRETO_PACKAGE\" = kind"]
                                  :env {"BRETO_PACKAGE" "other"} :timeout 10}))))
  (let [started (System/nanoTime)
        result (proc/run-bounded {:command ["sleep" "30"] :env {} :timeout 1})]
    (is (:timed-out result))
    (is (< (/ (- (System/nanoTime) started) 1e9) 10))))

(deftest doctor-checks-that-hooks-can-run
  (let [level #(:level (doctor/hooks-check (with-defaults %1) %2 %3))]
    (is (= :ok (level {} "Linux" (constantly nil))))
    (is (= :ok (level {:hooks {:finished :notify}} "Linux" everything)))
    (is (= :fail (level {:hooks {:finished :notify}} "Linux" (constantly nil))))
    (is (= :fail (level {:hooks {:finished :notify}} "Windows 11" everything)))
    (is (= :ok (level {:hooks {:finished :notify} :notifier ["toast" "{message}"]} "Windows 11" everything)))
    (is (= :fail (level {:hooks {:finished :notify} :notifier ["toast" "{message}"]} "Windows 11" (constantly nil))))
    (is (= :fail (level {:hooks {:done ["x"]}} "Linux" everything)))
    (is (= :ok (level {:hooks {:finished ["logger" "{summary}"]}} "Windows 11" (constantly nil))))))

(deftest the-locked-hook-runs-after-the-lock-file-changed
  (let [calls (atom [])
        lock (s/path "breto.lock")
        run-hook (fn [inv] (swap! calls conj inv) {:exit 0 :err ""})
        config {:packages ["kind"] :lockfile lock
                :hooks {:locked ["commit" "{lockfile}" "{command}"]}}]
    (update! config run-hook)
    (is (= [["commit" lock "update"]] (map :command @calls)))
    (is (= lock (get-in (first @calls) [:env "BRETO_LOCKFILE"])))
    (testing "a run that leaves the lock file as it was"
      (reset! calls [])
      (update! config run-hook)
      (is (empty? @calls)))
    (testing "a dry run"
      (reset! calls [])
      (s/breto! config ["gc" "--dry-run"] {:io (assoc (kind-world) :run-hook run-hook)})
      (is (empty? @calls)))))
