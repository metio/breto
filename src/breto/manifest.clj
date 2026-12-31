;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.manifest
  "The format of a release manifest, as metio/ci release-manifest renders it:
  four header lines and one line per release in sha256sum form.

      metio-release-manifest 1
      sequence 2
      instant 2026-12-02T00:00:00Z
      previous 147f33d4…
      ca978112…  metio/tik/2026.12.1060000/SHA256SUMS

  One manifest means one thing to every reader, so anything but the exact
  bytes it renders to is refused. Its link to the predecessor and its age
  are the channel's to check; nothing here judges them or a signature."
  (:require [clojure.string :as str])
  (:import (java.nio.charset StandardCharsets)
           (java.time Instant)
           (java.util Arrays)))

(def ^:private first-line "metio-release-manifest 1")

(def instant-pattern
  "A UTC instant in whole seconds. Instants of this form sort as text."
  #"\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}Z")

(def ^:private entry-pattern
  #"([0-9a-f]{64})  (metio/[A-Za-z0-9._+-]+)/([A-Za-z0-9._+-]+)/([A-Za-z0-9._+-]+)")

(defn- refuse! [line reason]
  (throw (ex-info (str "no release manifest: " (when line (str "line " line " ")) reason)
                  {:breto/problem :manifest-format :line line :reason reason})))

(defn- field
  "The value of the header line `number`, which `pattern` captures."
  [lines number pattern what]
  (or (second (re-matches pattern (nth lines (dec number))))
      (refuse! number (str "is not " what))))

(defn- real-date? [instant]
  (try (= instant (str (Instant/parse instant)))
       (catch java.time.DateTimeException _ false)))

(defn- entry
  "The path [repository tag asset] and digest of the entry line `number`."
  [number line]
  (let [[_ digest repository tag asset] (or (re-matches entry-pattern line)
                                            (refuse! number "is not an entry"))]
    (when (some #{"." ".."} [(subs repository (count "metio/")) tag asset])
      (refuse! number "names . or .."))
    [[repository tag asset] digest]))

(defn- in-order!
  "Refuses `entries` unless their paths ascend, each part compared on its own,
  so that metio/tik comes before metio/tik-store."
  [entries]
  (let [paths (map first entries)
        repeated (first (keep-indexed (fn [i [path seen]] (when (seen path) (+ 5 i)))
                                      (map vector paths (reductions conj #{} paths))))]
    (when repeated (refuse! repeated "repeats a path"))
    (when-let [misplaced (first (keep-indexed (fn [i [path sorted]] (when (not= path sorted) (+ 5 i)))
                                              (map vector paths (sort paths))))]
      (refuse! misplaced "is out of order"))))

(defn render
  "The text of the manifest `parse` returns."
  [{:keys [sequence instant previous entries]}]
  (str first-line "\nsequence " sequence "\ninstant " instant "\nprevious " (or previous "none") "\n"
       (str/join (for [[path digest] (sort-by key entries)]
                   (str digest "  " (str/join "/" path) "\n")))))

(defn parse
  "The manifest the bytes `content` hold, as :sequence, :instant, :previous,
  nil in the first one, and :entries, [repository tag asset] to the digest of
  that asset. Throws :manifest-format with the :line and the :reason for
  anything else."
  [^bytes content]
  (let [lines (str/split (String. content StandardCharsets/ISO_8859_1) #"\n" -1)
        ;; the text after the last LF is no line when it is empty
        lines (if (= "" (peek lines)) (pop lines) lines)
        _ (when (and (seq lines) (not= first-line (first lines)))
            (refuse! 1 (str "is not " first-line)))
        _ (when (< (count lines) 4) (refuse! nil "the header has fewer than 4 lines"))
        sequence (parse-long (field lines 2 #"sequence ([1-9][0-9]{0,8})" "a sequence"))
        instant (field lines 3 (re-pattern (str "instant (" instant-pattern ")")) "an instant")
        _ (when-not (real-date? instant) (refuse! 3 "is not a real date"))
        previous (field lines 4 #"previous (none|[0-9a-f]{64})" "a previous digest")
        _ (when (not= (= 1 sequence) (= "none" previous))
            (refuse! nil (if (= 1 sequence)
                           "sequence 1 names a previous manifest"
                           "only sequence 1 has no previous manifest")))
        entries (vec (map-indexed (fn [i line] (entry (+ 5 i) line)) (drop 4 lines)))
        _ (in-order! entries)
        manifest {:sequence sequence :instant instant :previous (when-not (= "none" previous) previous)
                  :entries (into {} entries)}]
    (when-not (Arrays/equals content (.getBytes ^String (render manifest) StandardCharsets/ISO_8859_1))
      (refuse! nil "the bytes differ from the rendered manifest"))
    manifest))
