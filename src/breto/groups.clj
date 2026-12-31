;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.groups
  "Groups of packages, one @NAME.edn file per group in the registries, and
  the names they expand to. A group names packages without reading their
  definitions, so the shell hook can decide about a project, whose files
  include the groups it draws on, without loading a single definition."
  (:require [babashka.fs :as fs]
            [breto.catalog :as catalog]
            [breto.edn-text :as edn-text]
            [clojure.string :as str]))

(defn group-name?
  "Whether `s` names a group, as @NAME."
  [s]
  (str/starts-with? s "@"))

(defn- group-problems [{:keys [members]}]
  (cond-> []
    (not (and (vector? members) (seq members)))
    (conj ":members must be a non-empty vector of package or group names")

    (and (vector? members) (not (every? #(and (string? %) (not (str/blank? %))) members)))
    (conj ":members must hold names as strings")))

(defn load-groups
  "Groups from `builtin`, the files built into breto, and `dirs`, keyed by
  @NAME. A group in a later directory is merged over the one before it, so an
  overlay can replace its :members. :sealed-files lists the files of a
  group that lie in one of the directories `sealed`, the releases of
  installed registries, whose content breto verified when it installed
  them."
  ([dirs] (load-groups nil dirs))
  ([builtin dirs] (load-groups builtin dirs nil))
  ([builtin dirs sealed]
   (->> (catalog/entries builtin dirs group-name?)
         (reduce (fn [acc [label file-name read]]
                   (let [name (str (fs/strip-ext file-name))
                         group (try (edn-text/read-text (read))
                                    (catch RuntimeException e
                                      (throw (ex-info (str "invalid group " name ": " label " is not valid EDN: " (ex-message e))
                                                      {:breto/problem :invalid-package :package name :files [label]
                                                       :problems [(str "not valid EDN: " (ex-message e))]}))))]
                     (update acc name #(cond-> (-> (merge % (if (map? group) group {:members group}))
                                                   (update :files (fnil conj []) label))
                                         (some (fn [d] (= (str (fs/parent label)) (str d))) sealed)
                                         (update :sealed-files (fnil conj []) label)))))
                 {})
         (into {} (map (fn [[name group]]
                         (when-let [problems (seq (group-problems group))]
                           (throw (ex-info (str "invalid group " name ": " (str/join "; " problems))
                                           {:breto/problem :invalid-package :package name
                                            :files (:files group) :problems (vec problems)})))
                         [name group]))))))

(defn package-of
  "The package a spec names: PKG of PKG@VERSION."
  [spec]
  (first (str/split spec #"@(?=[^@]*$)" 2)))

(defn expand
  "`names` with every @group replaced by its members, recursively, keeping the
  first occurrence of each package. A package `names` lists itself takes the
  place of every group member of the same package, so its version wins over
  the one a group pins."
  [groups names]
  (letfn [(walk [path name]
            (if (group-name? name)
              (let [group (or (get groups name)
                              (throw (ex-info (str "unknown group " name)
                                              {:breto/problem :unknown-group :group name
                                               :known (sort (keys groups))})))]
                (when (some #{name} path)
                  (throw (ex-info (str "the group " name " contains itself: " (str/join " -> " (conj path name)))
                                  {:breto/problem :invalid-package :package name :files (:files group)
                                   :problems [(str "it contains itself through " (str/join " -> " (conj path name)))]})))
                (mapcat #(walk (conj path name) %) (:members group)))
              [name]))]
    (let [direct (into {} (for [n names :when (not (group-name? n))] [(package-of n) n]))]
      (->> (mapcat #(walk [] %) names)
           (map #(get direct (package-of %) %))
           (reduce (fn [[seen specs] spec]
                     (if (contains? seen (package-of spec))
                       [seen specs]
                       [(conj seen (package-of spec)) (conj specs spec)]))
                   [#{} []])
           second))))

(defn reached-groups
  "The groups `names` uses, directly or through other groups, in the order
  they are reached, each once."
  [groups names]
  (letfn [(walk [seen name]
            (if (and (group-name? name) (not (some #{name} seen)))
              (reduce walk (conj seen name) (get-in groups [name :members]))
              seen))]
    (reduce walk [] names)))

(defn group-files
  "The files defining the groups `names` uses, directly or through other
  groups, in the order they are reached."
  [groups names]
  (letfn [(walk [seen name]
            (if (and (group-name? name) (not (seen name)))
              (let [group (get groups name)]
                (reduce walk (conj seen name) (:members group)))
              seen))]
    (let [used (reduce walk #{} names)]
      (vec (distinct (mapcat #(get-in groups [% :files]) (filter used (sort (keys groups)))))))))
