;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.sealed-test
  (:require [babashka.fs :as fs]
            [breto.sealed :as sealed]
            [breto.support :as s :refer [path]]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(defn- tree! []
  (fs/create-dirs (path "tree" "lib"))
  (spit (path "tree" "lib" "a") "a")
  (spit (path "outside") "o")
  (fs/create-sym-link (path "tree" "link") (path "outside"))
  (path "tree"))

(defn- perms [p] (fs/posix->str (fs/posix-file-permissions p {:nofollow-links true})))

(deftest sealing-takes-every-write-bit-off-files-and-directories
  (let [dir (tree!)]
    (fs/set-posix-file-permissions (path "tree" "lib") "rwxr-xr-x")
    (fs/set-posix-file-permissions (path "tree" "lib" "a") "rwxrwxr-x")
    (sealed/seal! dir)
    (is (sealed/sealed? dir))
    (is (= "r-xr-xr-x" (perms (path "tree" "lib"))))
    (is (= "r-xr-xr-x" (perms (path "tree" "lib" "a"))))
    (testing "the target of a link out of the tree keeps its permissions"
      (is (fs/writable? (path "outside"))))
    (is (thrown? java.io.IOException (spit (path "tree" "lib" "b") "b")))))

(deftest sealed-trees-can-be-deleted
  (let [dir (tree!)]
    (sealed/seal! dir)
    (sealed/delete-tree! dir)
    (is (not (fs/exists? dir)))
    (is (fs/exists? (path "outside")))))

(deftest writing-into-a-sealed-tree-seals-what-was-written
  (let [dir (tree!)
        target (fs/path dir ".breto" "completions" "bash")]
    (sealed/seal! dir)
    (sealed/writing! dir target #(do (fs/create-dirs (fs/parent target)) (spit (str target) "complete")))
    (is (= "complete" (slurp (str target))))
    (doseq [p [dir (fs/path dir ".breto") (fs/parent target) target]]
      (is (not (fs/writable? p)) (str p)))))

(deftest writing-into-an-open-tree-leaves-it-open
  (let [dir (tree!)
        target (fs/path dir "x")]
    (sealed/writing! dir target #(spit (str target) "x"))
    (is (fs/writable? dir))
    (is (fs/writable? target))))

(defn- planted!
  "A tree whose .breto links to the directory `elsewhere` outside of it."
  []
  (let [dir (tree!)]
    (fs/create-dirs (path "elsewhere"))
    (fs/set-posix-file-permissions (path "elsewhere") "rwx------")
    (fs/create-sym-link (fs/path dir ".breto") (path "elsewhere"))
    dir))

(defn- refusal
  "The data of the problem writing `target` in `dir` throws, or nil."
  [dir target]
  (try (sealed/writing! dir target #(do (fs/create-dirs (fs/parent target)) (spit (str target) "entry")))
       nil
       (catch clojure.lang.ExceptionInfo e (ex-data e))))

(defn- refuses-the-planted-link [dir]
  (let [data (refusal dir (fs/path dir ".breto" "desktop" "entry.desktop"))]
    (is (= :link-in-tree (:breto/problem data)))
    (is (= (str (fs/path dir ".breto")) (:path data)))
    (is (= "rwx------" (perms (path "elsewhere"))))
    (is (empty? (fs/list-dir (path "elsewhere"))))))

(deftest writing-never-follows-a-link-out-of-a-sealed-tree
  (let [dir (planted!)]
    (sealed/seal! dir)
    (refuses-the-planted-link dir)
    (is (sealed/sealed? dir))))

(deftest writing-never-follows-a-link-out-of-an-open-tree
  (refuses-the-planted-link (planted!)))

(deftest writing-refuses-a-target-that-is-a-link
  (let [dir (tree!)
        target (fs/path dir ".breto" "desktop" "entry.desktop")]
    (fs/create-dirs (fs/parent target))
    (fs/create-sym-link target (path "outside"))
    (sealed/seal! dir)
    (let [before (perms (path "outside"))]
      (is (= :link-in-tree (:breto/problem (refusal dir target))))
      (is (= "o" (slurp (path "outside"))))
      (is (= before (perms (path "outside")))))))
