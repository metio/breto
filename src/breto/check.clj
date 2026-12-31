;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.check
  "Checks a definition against its upstream without downloading the release:
  the asset must exist and something must be able to verify it. A GitHub
  asset uploaded before GitHub recorded digests, which nothing else verifies,
  waits for a newer release instead of failing: install still refuses it,
  and the next release is verified by its digest. A release that needs a
  release manifest is looked up in the manifests, for which the manifest, its
  signatures and the checksum file it lists are downloaded."
  (:require [babashka.fs :as fs]
            [breto.github :as github]
            [breto.install :as install]
            [breto.package :as package]
            [breto.released :as released]
            [clojure.string :as str]))

(def digest-era
  "The instant from which GitHub records a digest for every uploaded release
  asset. An asset uploaded earlier carries none, and only a newer release can
  change that."
  "2025-06-01T00:00:00Z")

(defn pre-digest?
  "Whether the GitHub `asset` was uploaded before GitHub recorded digests. An
  asset whose upload time is unknown does not count."
  [asset]
  (let [created (:created_at asset)]
    (boolean (and (string? created) (neg? (compare created digest-era))))))

(defn- release-assets [io pkg release]
  (let [data (github/release io (get-in pkg [:source :github]) (:tag release))]
    {:names (set (map :name (:assets data))) :data data}))

(defn- missing! [pkg release artifact names]
  (throw (ex-info (str (:name pkg) ": release " (:tag release) " has no asset " (:asset artifact))
                  {:breto/problem :asset-missing :package (:name pkg) :asset (:asset artifact)
                   :tag (:tag release) :version (:version release) :assets (vec (sort names))
                   :repo (package/repo pkg) :source (:source pkg)})))

(defn- manifest!
  "Whether a release manifest vouches for `artifact`; nil when the release
  needs none. Throws when the release needs one and it does not."
  [io pkg release artifact]
  (when-let [required (released/required io pkg release)]
    (let [listed (released/listed! io pkg (:version release) required)]
      (fs/with-temp-dir [dir {:prefix "breto-check-"}]
        (released/asset-hash! io listed (:asset artifact) (fs/path dir "checksums")))
      true)))

(defn- check-release
  [io pkg]
  (let [context {:package (:name pkg) :repo (package/repo pkg) :source (:source pkg)}
        _ (when (:unsupported pkg)
            (throw (ex-info (str (:name pkg) " has no release for " (:platform pkg))
                            (assoc context :stage :resolve :breto/problem :unsupported-platform
                                   :platform (:platform pkg) :supported (:supported pkg)))))
        release (install/with-stage :resolve context #(install/resolve-release pkg io nil))
        version (:version release)
        pkg (package/at pkg version)
        artifact (package/artifact pkg release)
        context (assoc context :version version :tag (:tag release) :asset (:asset artifact)
                       :url (:url artifact) :checksum-url (:checksum-url artifact))
        checksum-url (:checksum-url artifact)
        manifest? (install/with-stage :verify context #(manifest! io pkg release artifact))
        ;; a signed checksum file is read beside the one the manifest lists
        vouched? (and manifest? (not= :checksum (get-in artifact [:signature :of])))]
    (install/with-stage :check context
      (fn []
        (let [listed (atom nil)
              waiting (atom nil)
              verified-by
              (if (install/github-asset? pkg artifact)
                (let [{:keys [names data]} (release-assets io pkg release)
                      _ (reset! listed names)
                      sibling? #(str/starts-with? % (subs (:url artifact) 0 (inc (str/last-index-of (:url artifact) "/"))))]
                  (when-not (names (:asset artifact))
                    (missing! pkg release artifact names))
                  (cond
                    vouched? :manifest
                    (and (github/asset-digest data (:asset artifact))
                         (not= :checksum (get-in artifact [:signature :of]))) :digest
                    (and checksum-url (sibling? checksum-url)
                         (names (subs checksum-url (inc (str/last-index-of checksum-url "/"))))) :checksum
                    (and checksum-url (not (sibling? checksum-url)) ((:exists? io) checksum-url)) :checksum
                    checksum-url (throw (ex-info (str "no checksum file at " checksum-url)
                                                 (assoc context :breto/problem :http-status :status 404
                                                        :stage :verify :url checksum-url :headers {})))
                    :else (let [asset (some #(when (= (:asset artifact) (:name %)) %) (:assets data))]
                            (when (and (pre-digest? asset) (not (:signature artifact)))
                              (reset! waiting (subs (:created_at asset) 0 10)))
                            nil)))
                (do (when-not ((:exists? io) (:url artifact))
                      (throw (ex-info (str "no asset at " (:url artifact))
                                      (assoc context :breto/problem :http-status :status 404
                                             :stage :download :headers {}))))
                    (cond
                      vouched? :manifest
                      (= :go (package/source-kind pkg)) :sumdb
                      (= :pypi (package/source-kind pkg)) :pypi
                      (= :npm (package/source-kind pkg)) :npm
                      (= :coursier (package/source-kind pkg)) :coursier
                      (= :ghcup (package/source-kind pkg)) (when (install/expected-hash pkg io release artifact) :ghcup)
                      (= :texlive (package/source-kind pkg)) :openpgp
                      (and checksum-url ((:exists? io) checksum-url)) :checksum
                      checksum-url (throw (ex-info (str "no checksum file at " checksum-url)
                                                   (assoc context :breto/problem :http-status :status 404
                                                          :stage :verify :url checksum-url :headers {})))
                      :else nil)))]
          (when-let [bundle (get-in artifact [:signature :bundle-url])]
            (let [file (subs bundle (inc (str/last-index-of bundle "/")))]
              (when-not (if @listed (@listed file) ((:exists? io) bundle))
                (throw (ex-info (str (:name pkg) " " version ": no signature bundle at " bundle)
                                (cond-> (assoc context :breto/problem :bundle-missing :bundle-url bundle :bundle file)
                                  @listed (assoc :assets (vec (sort @listed)))))))))
          (cond-> (cond
            manifest? {:package (:name pkg) :version version :status :checked :verified-by :manifest}
            verified-by {:package (:name pkg) :version version :status :checked :verified-by verified-by}
            (false? (:verify pkg true)) {:package (:name pkg) :version version :status :checked :verified-by :none}
            @waiting {:package (:name pkg) :version version :status :waiting :uploaded @waiting}
            :else (throw (ex-info (str (:name pkg) " " version ": nothing can verify " (:asset artifact))
                                  (cond-> (assoc context :breto/problem :unverifiable)
                                    @listed (assoc :assets (vec (sort @listed)))))))
            (:signature artifact) (assoc :signed true)
            (:pending release) (assoc :pending (:pending release))))))))

(defn check-package
  "The check result for the release `pkg` would install now, or an exception
  describing why `breto update` would fail on it. A package none of whose
  releases a manifest lists yet is :waiting."
  [io pkg]
  (try
    (check-release io pkg)
    (catch clojure.lang.ExceptionInfo e
      (let [{:breto/keys [problem] :keys [version newest]} (ex-data e)]
        (if (= :manifest-waiting problem)
          {:package (:name pkg) :version version :status :waiting :pending {:version version :instant newest}}
          (throw e))))))
