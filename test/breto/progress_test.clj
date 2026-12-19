;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.progress-test
  (:require [breto.batch :as batch]
            [breto.config :as config]
            [breto.hooks :as hooks]
            [breto.progress :as progress]
            [briko.terminal.fake :as fake]
            [briko.text :as text]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]))

(defn- replay
  "The progress state after `events`."
  [& events]
  (reduce progress/step {} events))

(deftest bars-fill-in-eighths-and-keep-their-width
  (is (= "    " (progress/bar 0 4)))
  (is (= "██  " (progress/bar 1/2 4)))
  (is (= "█▌  " (progress/bar 3/8 4)))
  (is (= "████" (progress/bar 1 4)))
  (is (= "████" (progress/bar 2 4))))

(deftest sizes-and-clocks-are-human-readable
  (is (= "512 B" (progress/size 512)))
  (is (= "1.5 KB" (progress/size 1536)))
  (is (= "51.0 MB" (progress/size (* 51 1024 1024))))
  (is (= "4:05" (progress/clock 245)))
  (is (= "0:09" (progress/clock 9))))

(deftest the-status-line-shows-position-tally-and-activity
  (let [state (replay {:type :start :index 1 :total 3 :package "kind"}
                      {:type :finish :status :current}
                      {:type :start :index 2 :total 3 :package "helm"}
                      {:type :stage :stage :download}
                      {:type :bytes :done (* 2 1024 1024) :size (* 4 1024 1024)})
        line (progress/status-line state false)]
    (is (str/includes? line "2/3 =1  helm  downloading 2.0 MB / 4.0 MB"))
    (is (str/includes? line (progress/bar 1/3 24)))))

(deftest waits-replace-the-activity-until-the-next-stage
  (let [waiting (replay {:type :start :index 2 :total 3 :package "helm"}
                        {:type :wait :seconds 300 :left 245 :why ":delay"})]
    (is (str/ends-with? (progress/status-line waiting false) "waiting 4:05 for :delay"))
    (is (str/ends-with? (progress/status-line (progress/step waiting {:type :stage :stage :resolve}) false)
                        "resolving"))))

(deftest finishing-counts-statuses-and-clears-the-activity
  (let [state (replay {:type :start :index 1 :total 2 :package "a"}
                      {:type :stage :stage :download}
                      {:type :finish :status :failed}
                      {:type :start :index 2 :total 2 :package "b"}
                      {:type :finish :status :installed})]
    (is (= {:failed 1 :installed 1} (:counts state)))
    (is (nil? (:stage state)))))

(deftest plain-progress-logs-packages-and-the-start-of-each-wait
  (let [out (java.io.StringWriter.)
        report (progress/plain-reporter out)]
    (run! report [{:type :start :index 1 :total 2 :package "kind"}
                  {:type :stage :stage :download}
                  {:type :bytes :done 10 :size 20}
                  {:type :finish :status :installed :package "kind"}
                  {:type :start :index 2 :total 2 :package "helm"}
                  {:type :finish :status :failed :package "helm" :stage :download
                   :summary "The release has no asset named helm.tgz."}
                  {:type :wait :seconds 300 :left 300 :why ":delay"}
                  {:type :wait :seconds 300 :left 299 :why ":delay"}
                  {:type :end}])
    (is (= (str "[1/2] kind\n[2/2] helm\n"
                "[FAIL] helm (download): The release has no asset named helm.tgz. The report at the end says what to do.\n"
                "waiting 300s for :delay\n")
           (str out)))))

(deftest checked-packages-count-as-successes
  (is (str/includes? (progress/status-line {:index 2 :total 3 :package "p" :counts {:checked 1 :failed 1}} false)
                     "✓1 ✗1")))

(defn- drawn
  "What a terminal reporter on `terminal` writes for a package that starts
  and one that fails."
  [terminal]
  (let [out (java.io.StringWriter.)
        report (progress/terminal-reporter out {:terminal terminal})]
    (run! report [{:type :start :index 1 :total 1 :package (apply str (repeat 100 "p"))}
                  {:type :finish :status :failed :package "p" :summary "broken"}])
    (str out)))

(defn- lines
  "The lines a reporter drew, each without the escape that clears it."
  [written]
  (map #(str/replace % "\u001b[K" "") (remove str/blank? (str/split written #"[\r\n]"))))

(deftest the-status-line-stays-a-column-short-of-the-terminal
  (doseq [[what terminal width] [["the terminal's size" (fake/terminal {:tty {:stderr true} :size [24 60]}) 60]
                                 ["COLUMNS" (fake/terminal {:tty {:stderr true} :size [24 60] :env {"COLUMNS" "40"}}) 40]]]
    (let [status-lines (filter #(str/starts-with? % "▕") (lines (drawn terminal)))]
      (is (= 2 (count status-lines)) what)
      (is (every? #(= (dec width) (text/columns %)) status-lines) what))))

(deftest colour-follows-the-terminal-and-its-variables
  (let [colored? #(str/includes? (drawn %) "\u001b[31m")]
    (is (colored? (fake/terminal {:tty {:stderr true}})))
    (is (not (colored? (fake/terminal {:tty {:stderr true} :env {"NO_COLOR" "1"}}))))
    (is (not (colored? (fake/terminal {:tty {:stderr true} :env {"TERM" "dumb"}}))))
    (is (colored? (fake/terminal {:tty {:stderr false} :env {"FORCE_COLOR" "1"}})))))

(deftest only-a-terminal-gets-the-redrawn-line
  (let [written (fn [terminal]
                  (let [out (java.io.StringWriter.)]
                    (binding [*err* out]
                      ((progress/reporter {:terminal terminal}) {:type :start :index 1 :total 1 :package "p"}))
                    (str out)))]
    (is (str/starts-with? (written (fake/terminal {:tty {:stderr true}})) "\r"))
    (is (= "[1/1] p\n" (written (fake/terminal {:tty {:stderr false}}))))))

(deftest a-hook-warning-starts-its-own-line-under-the-status-line
  (let [out (java.io.StringWriter.)
        opts {:terminal (fake/terminal {:tty {:stderr true} :size [24 80]})}
        report (progress/terminal-reporter out opts)
        session (hooks/session (merge (config/defaults) {:hooks {:installed ["false"]}}) "update"
                               {:run-hook (constantly {:exit 1})
                                :warn #(progress/warning out opts %)
                                :os "Linux" :which (constantly nil)})
        events (batch/broadcast report (hooks/listener session "update"))]
    (run! events [{:type :start :index 1 :total 2 :package "foo"}
                  {:type :finish :status :installed :package "foo" :result {:name "foo" :status :installed}}
                  {:type :start :index 2 :total 2 :package "bar"}
                  {:type :finish :status :installed :package "bar" :result {:name "bar" :status :installed}}
                  {:type :end}])
    (let [written (str out)]
      (is (= 2 (count (re-seq #"\[WARN\]" written))))
      (is (= 2 (count (re-seq #"\r\u001b\[K\[WARN\] the hook false exited with 1\n" written))) written))))

(deftest a-warning-off-a-terminal-is-a-plain-line
  (let [out (java.io.StringWriter.)]
    (progress/warning out {:terminal (fake/terminal {:tty {:stderr false}})} "careful")
    (is (= "[WARN] careful\n" (str out)))))
