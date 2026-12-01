;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.github-test
  (:require [breto.github :as github]
            [clojure.test :refer [deftest is testing]]))

(def ^:private allow-list-body
  "The start of the excerpt of GitHub's refusal of the checkov release listing
  in the packages CI on 2026-12-01."
  (str "{ \"message\": \"Although you appear to have the correct authorization credentials, the `bridgecrewio`"
       " organization has an IP allow list enabled, and your IP address is not permitted to access this resource.\","
       " \"documentation_url\": \"https://docs.github.com/rest/releases/releases#list-releases\", \"status\": \"403\" }"))

(defn- refusal [url body]
  (ex-info (str "GET " url " returned 403")
           {:breto/problem :http-status :url url :status 403
            :headers {"x-ratelimit-remaining" "4989"} :body body}))

(defn- io
  "An io whose token is `token` and whose GET answers with `answer`, a
  function of the headers; every header map sent is collected in `sent`."
  [token sent answer]
  {:github-token (constantly (when token {:token token}))
   :get-text (fn [url headers]
               (swap! sent conj headers)
               (answer url headers))})

(deftest an-allow-list-refusal-of-the-token-is-retried-without-it
  (let [sent (atom [])
        url "https://api.github.com/repos/bridgecrewio/checkov/releases?per_page=100"
        text (github/api-text (io "t0ken" sent (fn [u headers]
                                                 (if (contains? headers "Authorization")
                                                   (throw (refusal u allow-list-body))
                                                   "[]")))
                              url)]
    (is (= "[]" text))
    (is (= [{"Accept" "application/vnd.github+json" "Authorization" "Bearer t0ken"}
            {"Accept" "application/vnd.github+json"}]
           @sent))))

(deftest other-refusals-are-not-retried
  (testing "a 403 for another reason"
    (let [sent (atom [])
          e (try (github/api-text (io "t0ken" sent (fn [u _] (throw (refusal u "{\"message\":\"Forbidden\"}"))))
                                  "https://api.github.com/repos/a/b")
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (= 403 (:status (ex-data e))))
      (is (= 1 (count @sent)))))
  (testing "an allow-list refusal of a request that sent no token"
    (let [sent (atom [])]
      (is (thrown? clojure.lang.ExceptionInfo
                   (github/api-text (io nil sent (fn [u _] (throw (refusal u allow-list-body))))
                                    "https://api.github.com/repos/a/b")))
      (is (= 1 (count @sent)))))
  (testing "a refusal of the retry is the failure"
    (let [sent (atom [])
          e (try (github/api-text (io "t0ken" sent (fn [u _] (throw (refusal u allow-list-body))))
                                  "https://api.github.com/repos/a/b")
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (github/allow-list-refusal? (ex-data e)))
      (is (= 2 (count @sent))))))

(deftest allow-list-refusals-are-recognised-by-their-message
  (is (github/allow-list-refusal? {:breto/problem :http-status :status 403 :body allow-list-body}))
  (is (not (github/allow-list-refusal? {:breto/problem :http-status :status 404 :body allow-list-body})))
  (is (not (github/allow-list-refusal? {:breto/problem :http-status :status 403 :body "Forbidden"})))
  (is (not (github/allow-list-refusal? {:breto/problem :http-status :status 403}))))
