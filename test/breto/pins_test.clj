;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.pins-test
  (:require [breto.pinned :as pinned]
            [breto.pins :as pins]
            [clojure.string :as str]
            [clojure.test :refer [are deftest is]]))

(def ^:private good (pinned/table {"metio/tik" "2.0.0"} 1 2))

(deftest the-table-of-this-breto-has-no-problems
  (is (= [] (pins/problems pins/table))))

(deftest a-complete-table-has-no-problems
  (is (= [] (pins/problems good))))

(deftest every-fault-of-a-table-is-reported
  (are [table problem] (= [problem] (pins/problems table))
    (assoc good :channel nil) "the channel nil is no OWNER/NAME"
    (assoc good :keys []) "no key pair is pinned"
    (assoc-in good [:keys 1 :composite] "%") "the composite key of pair 2 is not the base64 of 2689 bytes"
    (assoc-in good [:keys 0 :slh-dsa] (:composite (pinned/pair 1))) "the slh-dsa key of pair 1 is not the base64 of 64 bytes"
    (update-in good [:keys 0] dissoc :slh-dsa) "the slh-dsa key of pair 1 is not the base64 of 64 bytes"
    (assoc-in good [:repositories "metio/tik" :since] nil) "the repository \"metio/tik\" has no :since"
    (assoc-in good [:repositories "metio/tik" :checksums] "a/SHA256SUMS")
    "the repository \"metio/tik\" has no file name as :checksums"
    (assoc-in good [:repositories "Metio/tik"] {:since "1" :checksums "S"})
    "the repository \"Metio/tik\" is no lower-case OWNER/NAME"))

(deftest keys-are-checked-before-a-row-uses-them
  (is (str/includes? (first (pins/problems {:keys [{:composite "AA==" :slh-dsa "AA=="}] :repositories {}})) "pair 1")))
