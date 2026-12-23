;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.signature
  "Sigstore signatures, checked with cosign verify-blob against the identity
  and OIDC issuer the definition expects, and the repository whose workflow
  run signed when the definition names one. A checksum only shows the download
  is what the release lists; a signature shows who built the release."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]))

(defn locate
  "The cosign program to run, or nil when there is none: :cosign from the
  config when it is set, else the cosign breto linked into the bin directory,
  else cosign on PATH. `which` resolves a command name to its path."
  [{:keys [cosign bin-dir]} which]
  (if cosign
    (which cosign)
    (or (let [linked (fs/path bin-dir "cosign")]
          (when (and bin-dir (fs/executable? linked)) (str linked)))
        (which "cosign"))))

(defn provides-cosign?
  "Whether `pkg` links a command named cosign, so installing it is what makes
  signatures checkable."
  [pkg]
  (contains? (:bins pkg) "cosign"))

(defn repository-valid?
  "Whether `v` names a GitHub repository as OWNER/NAME. cosign treats an empty
  workflow repository as no check at all, so anything else is refused."
  [v]
  (boolean (and (string? v) (re-matches #"[A-Za-z0-9-]+/[A-Za-z0-9._-]+" v))))

(defn command
  "The cosign command verifying `file` against `bundle` for `signature`. A
  :repository also requires the certificate's workflow-repository extension
  to name it, which binds a shared reusable workflow to its caller."
  [cosign {:keys [identity identity-regexp issuer repository]} file bundle]
  (concat [cosign "verify-blob" "--bundle" (str bundle)]
          (if identity
            ["--certificate-identity" identity]
            ["--certificate-identity-regexp" identity-regexp])
          ["--certificate-oidc-issuer" issuer]
          (when repository ["--certificate-github-workflow-repository" repository])
          [(str file)]))

(defn verify!
  "Throws unless cosign accepts `bundle` as the signature of `file`. `run`
  runs a command and returns its exit code and output."
  [run cosign signature file bundle context]
  (let [cmd (command cosign signature file bundle)
        {:keys [exit err]} (try (run cmd)
                                (catch Exception e
                                  (throw (ex-info (str cosign " could not run: " (ex-message e))
                                                  (assoc context :breto/problem :signature-tool :cosign cosign
                                                         :error (ex-message e))))))]
    (when-not (zero? exit)
      (throw (ex-info (str "the signature of " (:signed context) " does not verify")
                      (assoc context :breto/problem :signature-invalid :exit exit
                             :stderr (str/trim (or err "")) :identity (or (:identity signature) (:identity-regexp signature))
                             :issuer (:issuer signature) :repository (:repository signature)))))))
