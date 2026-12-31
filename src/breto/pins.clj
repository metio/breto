;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.pins
  "The repositories whose releases breto installs only once a signed release
  manifest lists them, and the keys that sign the manifests. They live in
  breto's own code: a registry is signed by cosign alone, so whoever forges
  one could drop a requirement its definitions state."
  (:require [clojure.string :as str])
  (:import (java.util Base64)))

(def table
  "What breto pins.

  - :channel, the GitHub repository that publishes the manifests
  - :keys, the accepted key pairs, each the base64 of the raw :composite
    (ML-DSA-87 and P-384, RFC 10073) and :slh-dsa (SLH-DSA-SHA2-256s) public
    keys; both signatures of a manifest come from the same pair
  - :repositories, by lower-case OWNER/NAME, the first tag that needs a
    manifest, :since, and the name of the checksum file its releases carry,
    :checksums, in which {version} stands for the tag

  A :since names a release published after the channel began to cover its
  repository; an older one is in no manifest and never will be."
  {:channel nil
   :keys []
   :repositories {}})

(def ^:private key-bytes
  {:composite 2689 :slh-dsa 64})

(defn decode
  "The bytes `text` holds in base64, or nil when it is no base64."
  ^bytes [text]
  (when (string? text)
    (try (.decode (Base64/getDecoder) ^String text)
         (catch IllegalArgumentException _ nil))))

(defn problems
  "What is wrong with `table`, one line per fault. A table with faults refuses
  every package it has a row for."
  [{:keys [channel keys repositories]}]
  (vec
   (concat
    (when (seq repositories)
      (concat (when-not (and (string? channel) (re-matches #"[A-Za-z0-9._-]+/[A-Za-z0-9._-]+" channel))
                [(str "the channel " (pr-str channel) " is no OWNER/NAME")])
              (when (empty? keys) ["no key pair is pinned"])))
    (for [[i pair] (map-indexed vector keys)
          [kind size] key-bytes
          :let [decoded (decode (get pair kind))]
          :when (not= size (some-> decoded alength))]
      (str "the " (name kind) " key of pair " (inc i) " is not the base64 of " size " bytes"))
    (for [[repository {:keys [since checksums]}] repositories
          problem [(when-not (and (string? repository) (re-matches #"[a-z0-9._-]+/[a-z0-9._-]+" repository))
                     "is no lower-case OWNER/NAME")
                   (when-not (and (string? since) (not (str/blank? since)))
                     "has no :since")
                   (when-not (and (string? checksums) (not (str/blank? checksums)) (not (str/includes? checksums "/")))
                     "has no file name as :checksums")]
          :when problem]
      (str "the repository " (pr-str repository) " " problem)))))
