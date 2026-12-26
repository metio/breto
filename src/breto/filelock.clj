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
  (str (.pid (java.lang.ProcessHandle/current))))

(defn- open
  "A channel of the lock file of `dir`, or nil when `dir` does not exist."
  [dir]
  (try (channel dir) (catch java.nio.file.NoSuchFileException _ nil)))

(defn- probe
  "Whether the lock file of `dir` is still the file this process locked: an
  open channel of it that must stay open while the lock is held, or nil when
  the path names another file or nothing. The JVM tracks file locks by file,
  so locking a second channel of the locked file fails with an
  OverlappingFileLockException, an IllegalStateException.
  Closing any channel of a file releases this process's lock on it, which is
  why the probe stays open until the lock is released."
  [dir]
  (when-let [p (open dir)]
    (let [same? (volatile! false)]
      (try
        (try (.tryLock p) (catch IllegalStateException _ (vreset! same? true)))
        (when @same? p)
        (finally (when-not @same? (.close p)))))))

(defn- acquire
  "The channels [locked probe] holding the lock of `dir`, taken by `lock!`, a
  function of the channel returning whether it locked it. Otherwise no channel
  stays open, also when `lock!` throws, and the value is ::held when `lock!`
  did not lock, ::replaced when the path names another file than the locked
  one, and ::gone when `dir` does not exist."
  [dir lock!]
  (if-let [ch (open dir)]
    (let [acquired? (volatile! false)]
      (try
        (if (lock! ch)
          (if-let [p (probe dir)]
            (do (vreset! acquired? true) [ch p])
            ::replaced)
          ::held)
        (finally (when-not @acquired? (.close ch)))))
    ::gone))

(defn- run-holding
  "Runs `f` with the lock of `dir` held by the channels `ch` and `p`, and
  releases it."
  [dir [ch p] f]
  (try
    (spit (str (fs/path dir holder-file)) (own-pid))
    (f)
    (finally (try (.close p) (finally (.close ch))))))

(defn with-lock
  "Runs `f` holding the lock of `dir`, creating the directory. When another
  process holds it, `on-wait` is called with that process's id first and `f`
  runs once the lock is free. Another thread of this process holding it is
  waited for the same way, with this process's id. `f` must not take the
  same lock again. A holder that removes `dir` renames it first, which takes
  the lock file off the path at once: a run waiting on that file then takes
  the lock of the directory made anew. Deleting `dir` in place would let
  another run lock a new file in it while the deletion goes on."
  [dir on-wait f]
  (fs/create-dirs dir)
  (let [local (process-lock dir)
        said? (volatile! false)
        lock! (fn [ch]
                (or (try-lock ch)
                    (do (when-not @said?
                          (vreset! said? true)
                          (on-wait (try (str/trim (slurp (str (fs/path dir holder-file)))) (catch Exception _ "unknown"))))
                        (.lock ch))))]
    (when-not (.tryLock local)
      (on-wait (own-pid))
      (.lock local))
    (try
      (loop []
        (fs/create-dirs dir)
        (let [channels (acquire dir lock!)]
          (if (vector? channels)
            (run-holding dir channels f)
            (recur))))
      (finally (.unlock local)))))

(defn when-free
  "Runs `f` holding the lock of `dir` when neither another process nor
  another thread of this one holds it, without waiting, and returns its
  value; ::held when one does and ::gone when `dir` does not exist. It never
  creates `dir`, and makes the lock file of a directory that has none. `f`
  removes `dir` as `with-lock` describes."
  [dir f]
  (let [local (process-lock dir)]
    (if-not (.tryLock local)
      ::held
      (try
        (loop []
          (let [channels (acquire dir try-lock)]
            (cond (vector? channels) (run-holding dir channels f)
                  (= ::replaced channels) (recur)
                  :else channels)))
        (finally (.unlock local))))))
