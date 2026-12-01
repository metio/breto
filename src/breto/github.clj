;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.github
  (:require [breto.document :as document]
            [breto.log :as log]
            [clojure.string :as str]))

(defn api-headers
  "Unauthenticated requests share a limit of 60 an hour per address, so the
  token from the `:github-token` provider of `io` is sent when there is one."
  [io]
  (let [token (some-> (:github-token io) (apply []) :token)]
    (cond-> {"Accept" "application/vnd.github+json"}
      token (assoc "Authorization" (str "Bearer " token)))))

(defn allow-list-refusal?
  "Whether the failure data of a request is GitHub refusing it because an
  organisation's IP allow list does not admit the address the token was
  sent from."
  [{:keys [status body] :as data}]
  (and (= :http-status (:breto/problem data))
       (= 403 status)
       (boolean (re-find #"IP allow list" (str body)))))

(defn api-text
  "The body of the GitHub API `url`, fetched with the token of `io` when
  there is one. An organisation with an IP allow list refuses a token sent
  from an address outside the list, even for its public repositories, while
  it answers the same request without a token. Such a refusal is retried
  once without the token, under the anonymous limit of the address."
  [{:keys [get-text] :as io} url]
  (let [headers (api-headers io)]
    (try
      (get-text url headers)
      (catch clojure.lang.ExceptionInfo e
        (if (and (contains? headers "Authorization") (allow-list-refusal? (ex-data e)))
          (do (log/debug "GET" url "refused the token by an IP allow list; retrying without it")
              (get-text url (dissoc headers "Authorization")))
          (throw e))))))

(defn api-json
  "The JSON document at the GitHub API `url`, as `api-text` fetches it,
  with keyword keys."
  [io url]
  (document/read-json url (api-text io url) {:keys :keyword}))

(defn release
  "The API representation of the release tagged `tag` in `repo`."
  [io repo tag]
  (api-json io (str "https://api.github.com/repos/" repo "/releases/tags/" (str/replace tag "/" "%2F"))))

(defn asset-digest
  "The sha256 GitHub recorded for an asset, or nil. Assets uploaded before
  GitHub began recording digests carry none."
  [release asset-name]
  (some (fn [{:keys [name digest]}]
          (when (and (= name asset-name) (string? digest) (str/starts-with? digest "sha256:"))
            (subs digest (count "sha256:"))))
        (:assets release)))

(defn repo-info
  "The API representation of `repo`. GitHub answers for a renamed repository
  under its new name, so `:full_name` reveals a move."
  [io repo]
  (api-json io (str "https://api.github.com/repos/" repo)))
