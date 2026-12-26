;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.filelock-test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [breto.filelock :as filelock]
            [breto.support :as s :refer [path]]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(defn- await-file [f]
  (loop [n 0]
    (when (and (< n 400) (not (fs/exists? f)))
      (Thread/sleep 25)
      (recur (inc n))))
  (fs/exists? f))

(def ^:private await-code
  "A function `await` in the code of another babashka, waiting for a file."
  "(defn await [f] (loop [n 0] (when (and (< n 400) (not (babashka.fs/exists? f))) (Thread/sleep 25) (recur (inc n)))))")

(defn- bb [code]
  (process/process {:err :inherit} "bb" "-cp" (s/absolute-classpath) "-e"
                   (str "(require '[babashka.fs] '[breto.filelock :as filelock])" await-code code)))

(deftest a-run-waiting-on-a-removed-lock-file-takes-the-new-one
  (let [dir (path "locked")
        [a-holds go a-done c-in c-out] (map #(path %) ["a-holds" "go" "a-done" "c-in" "c-out"])
        a (bb (str "(filelock/with-lock " (pr-str dir) " (fn [_])"
                   "  #(do (spit " (pr-str a-holds) " \"\")"
                   "       (await " (pr-str go) ")"
                   "       (babashka.fs/delete-tree " (pr-str dir) ")"
                   "       (await " (pr-str c-in) ")))"
                   "(spit " (pr-str a-done) " \"\")"))
        _ (is (await-file a-holds) "the first process holds the lock")
        waiter (future (filelock/with-lock dir (fn [_]) #(System/currentTimeMillis)))]
    (Thread/sleep 300)
    (spit go "")
    (loop [n 0] (when (and (< n 400) (fs/exists? dir)) (Thread/sleep 25) (recur (inc n))))
    (let [c (bb (str "(filelock/with-lock " (pr-str dir) " (fn [_])"
                     "  #(do (spit " (pr-str c-in) " (str (System/currentTimeMillis)))"
                     "       (Thread/sleep 1500)"
                     "       (spit " (pr-str c-out) " (str (System/currentTimeMillis)))))"))]
      (is (await-file c-in) "a third process takes the lock of the directory made anew")
      @a
      (let [entered (deref waiter 10000 nil)]
        @c
        (is (some? entered) "the waiting run takes the lock")
        (is (fs/exists? c-out))
        (when (and entered (fs/exists? c-out))
          (is (>= entered (parse-long (slurp c-out)))
              "the waiting run enters only after the third one left"))))))

(deftest a-lock-directory-removed-before-its-lock-file-opens-is-made-again
  (let [dir (path "locked")
        create-dirs fs/create-dirs
        calls (atom 0)]
    (with-redefs [fs/create-dirs (fn [d & more]
                                   (let [result (apply create-dirs d more)]
                                     (when (and (= dir (str d)) (= 1 (swap! calls inc)))
                                       (fs/delete-tree d))
                                     result))]
      (is (= :ran (filelock/with-lock dir (fn [_]) (constantly :ran)))))
    (testing "the lock file exists once the directory was made again"
      (is (fs/exists? (fs/path dir filelock/lock-file))))))

(defn- channels-left-open
  "Runs `f`, which may throw, and returns how many of the lock file channels
  it opened are still open. `open-nth`, a function of how many were opened
  before, may throw in place of opening one."
  [open-nth f]
  (let [v #'filelock/channel
        channel @v
        opened (atom [])]
    (with-redefs-fn {v (fn [dir]
                         (open-nth (count @opened))
                         (let [ch (channel dir)] (swap! opened conj ch) ch))}
      #(try (f) (catch java.io.IOException _ nil)))
    (is (seq @opened))
    (count (filter (fn [ch] (.isOpen ch)) @opened))))

(deftest a-lock-that-is-not-taken-leaves-no-channel-open
  (let [dir (path "locked")
        failing-probe #(when (= 1 %) (throw (java.io.IOException. "too many open files")))]
    (fs/create-dirs dir)
    (testing "the probe cannot open the lock file"
      (is (= 0 (channels-left-open failing-probe #(filelock/with-lock dir (fn [_]) (constantly :ran)))))
      (is (= 0 (channels-left-open failing-probe #(filelock/when-free dir (constantly :ran))))))
    (testing "on-wait gives up"
      (with-open [_ (filelock/hold! dir)]
        (is (= 0 (channels-left-open (fn [_]) #(filelock/with-lock dir (fn [_] (throw (java.io.IOException. "busy")))
                                                 (constantly :ran)))))))
    (testing "the lock is free again afterwards"
      (is (= :ran (filelock/when-free dir (constantly :ran)))))))
