;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.manifest-test
  "The parser against the cases metio/ci checks its own reader with, so both
  read one format."
  (:require [babashka.classpath :as classpath]
            [babashka.deps :as deps]
            [babashka.fs :as fs]
            [breto.manifest :as manifest]
            [clojure.edn :as edn]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private directory
  "ci's test/release-manifest at the version test/deps.edn pins."
  (delay
    (let [{:keys [deps] :as wanted} (edn/read-string (slurp "test/deps.edn"))
          sha (get-in deps ['io.github.metio/ci :git/sha])]
      (deps/add-deps wanted)
      (or (some #(let [dir (fs/path (subs % 0 (+ (str/index-of % sha) (count sha))) "test" "release-manifest")]
                   (when (fs/directory? dir) dir))
                (filter #(str/includes? % sha) (str/split (classpath/get-classpath) #":")))
          (throw (ex-info "metio/ci is not on the classpath" {:sha sha}))))))

(def ^:private judged-elsewhere
  "The cases about the chain, the clock or the age, which the channel's own
  check judges and breto does not, as [example predecessor clock]."
  #{["sequence-gap" "first" "2026-12-02T01:00:00Z"]
    ["wrong-previous" "first" "2026-12-02T01:00:00Z"]
    ["equal-instant" "first" "2026-12-02T01:00:00Z"]
    ["second" "first" "2026-12-01T23:54:59Z"]
    ["second" "first" "2026-12-03T00:00:01Z"]
    ["second" "-" "2026-12-02T01:00:00Z"]
    ["second" "crlf" "2026-12-02T01:00:00Z"]})

(defn- cases []
  (for [line (str/split-lines (slurp (str (fs/path @directory "cases.tsv"))))
        :when (not (or (str/blank? line) (str/starts-with? line "#")))
        :let [[example previous clock _ verdict reason] (str/split line #"\t")]]
    {:id [example previous clock] :example example :verdict verdict :reason reason}))

(defn- verdict [content]
  (try (manifest/parse content) "accept"
       (catch clojure.lang.ExceptionInfo e
         (is (= :manifest-format (:breto/problem (ex-data e))))
         "refuse")))

(deftest breto-reads-manifests-as-ci-does
  (let [cases (cases)]
    (is (set/subset? judged-elsewhere (set (map :id cases))) "a skipped case is gone")
    (is (< 20 (count (remove (comp judged-elsewhere :id) cases))))
    (doseq [{:keys [id example] :as case} (remove (comp judged-elsewhere :id) cases)]
      (is (= (:verdict case) (verdict (fs/read-all-bytes (fs/path @directory "examples" example))))
          (str id " " (:reason case))))))

(def ^:private text
  (str "metio-release-manifest 1\nsequence 2\ninstant 2026-12-02T00:00:00Z\nprevious " (str/join (repeat 64 "a")) "\n"
       (str/join (repeat 64 "b")) "  metio/tik/1.0.0/SHA256SUMS\n"
       (str/join (repeat 64 "c")) "  metio/tik-store/1.0.0/SHA256SUMS\n"))

(deftest a-manifest-is-read-and-rendered
  (let [parsed (manifest/parse (.getBytes text))]
    (is (= {:sequence 2 :instant "2026-12-02T00:00:00Z" :previous (str/join (repeat 64 "a"))
            :entries {["metio/tik" "1.0.0" "SHA256SUMS"] (str/join (repeat 64 "b"))
                      ["metio/tik-store" "1.0.0" "SHA256SUMS"] (str/join (repeat 64 "c"))}}
           parsed))
    (is (= text (manifest/render parsed)))))

(deftest a-sequence-has-at-most-nine-digits
  (let [with #(.getBytes (str/replace text "sequence 2" (str "sequence " %)))]
    (is (= 999999999 (:sequence (manifest/parse (with "999999999")))))
    (is (= "refuse" (verdict (with "1000000000"))))))

(deftest a-refusal-names-the-line
  (testing "a line that is no entry"
    (let [e (try (manifest/parse (.getBytes (str text "x\n"))) (catch clojure.lang.ExceptionInfo e e))]
      (is (= {:breto/problem :manifest-format :line 7 :reason "is not an entry"} (ex-data e))))))
