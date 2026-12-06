;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.filelock
  "Advisory locks on a `.lock` file in a directory. The operating system
  releases a lock when its process dies, however it dies, so a lock that can
  be taken proves its holder is gone. The operating system's lock belongs to
  the whole process, so threads of one process take a lock of their own
  first and wait for each other there."
  (:require [babashka.fs :as fs]
            [clojure.string :as str])
  (:import (java.nio.channels FileChannel)
           (java.nio.file OpenOption StandardOpenOption)))

(def lock-file ".lock")

(def ^:private holder-file ".lock-holder")

(defn- channel [dir]
  (FileChannel/open (fs/path dir lock-file)
                    (into-array OpenOption [StandardOpenOption/CREATE StandardOpenOption/WRITE])))

(defn- try-lock
  "The lock on `ch`, or nil when another process, or another channel of this
  one, holds it."
  [ch]
  (try (.tryLock ch) (catch IllegalStateException _ nil)))

(defn hold!
  "Locks `dir` until the returned channel is closed."
  [dir]
  (let [ch (channel dir)]
    (.lock ch)
    ch))

(defn held?
  "Whether a running process holds the lock of `dir`."
  [dir]
  (with-open [ch (channel dir)]
    (nil? (try-lock ch))))

(def ^:private in-process
  "Canonical lock file -> the lock the threads of this process share for it."
  (java.util.concurrent.ConcurrentHashMap.))

(defn- process-lock ^java.util.concurrent.locks.ReentrantLock [dir]
  (.computeIfAbsent ^java.util.concurrent.ConcurrentHashMap in-process
                    (str (fs/canonicalize (fs/path dir lock-file)))
                    (reify java.util.function.Function
                      (apply [_ _] (java.util.concurrent.locks.ReentrantLock.)))))

(defn- own-pid []
  (try (str (fs/read-link "/proc/self")) (catch Exception _ "unknown")))

(defn with-lock
  "Runs `f` holding the lock of `dir`, creating the directory. When another
  process holds it, `on-wait` is called with that process's id first and `f`
  runs once the lock is free. Another thread of this process holding it is
  waited for the same way, with this process's id. `f` must not take the
  same lock again."
  [dir on-wait f]
  (fs/create-dirs dir)
  (let [local (process-lock dir)]
    (when-not (.tryLock local)
      (on-wait (own-pid))
      (.lock local))
    (try
      (with-open [ch (channel dir)]
        (when-not (try-lock ch)
          (on-wait (try (str/trim (slurp (str (fs/path dir holder-file)))) (catch Exception _ "unknown")))
          (.lock ch))
        (spit (str (fs/path dir holder-file)) (own-pid))
        (f))
      (finally (.unlock local)))))
