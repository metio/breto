;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.manifest-fixture
  "Makes test/fixtures/manifest: a release manifest signed with a throwaway key
  pair, and the public keys of that pair and of a second one. It needs a JVM
  with BouncyCastle, which babashka cannot load:

      java -cp dev:BRIKO/src:CLOJURE_JARS:BABASHKA_FS_JAR:BCPROV_JAR clojure.main -m breto.manifest-fixture

  Each run makes new keys. The private ones are never written, so a fixture
  cannot be signed again, only replaced as a whole."
  (:require [briko.composite :as composite]
            [clojure.java.io :as io])
  (:import (java.nio.file Files)
           (java.security SecureRandom)
           (java.util Base64)
           (org.bouncycastle.crypto.generators SLHDSAKeyPairGenerator)
           (org.bouncycastle.crypto.params ParametersWithContext ParametersWithRandom SLHDSAKeyGenerationParameters
                                           SLHDSAParameters)
           (org.bouncycastle.crypto.signers SLHDSASigner)))

(def ^:private context "metio-release-manifest")

(def ^:private manifest
  (str "metio-release-manifest 1\n"
       "sequence 1\n"
       "instant 2026-12-01T00:00:00Z\n"
       "previous none\n"
       "ca978112ca1bbdcafac231b39a23dc4da786eff8147c4e72b9807785afee48bb  metio/tik/2026.12.1060000/SHA256SUMS\n"))

(defn- slh-dsa-pair [random]
  (.generateKeyPair (doto (SLHDSAKeyPairGenerator.)
                      (.init (SLHDSAKeyGenerationParameters. random SLHDSAParameters/sha2_256s)))))

(defn- slh-dsa-sign [pair random message]
  (.generateSignature (doto (SLHDSASigner.)
                        (.init true (ParametersWithContext. (ParametersWithRandom. (.getPrivate pair) random)
                                                            (.getBytes context "UTF-8"))))
                      message))

(defn- write! [name content]
  (Files/write (.toPath (io/file "test/fixtures/manifest" name)) ^bytes content
               ^"[Ljava.nio.file.OpenOption;" (make-array java.nio.file.OpenOption 0)))

(defn -main []
  (let [random (SecureRandom.)
        scheme composite/mldsa87-ecdsa-p384-sha512
        message (.getBytes ^String manifest "UTF-8")
        pairs (vec (repeatedly 2 #(hash-map :composite (composite/generate-key scheme) :slh-dsa (slh-dsa-pair random))))
        signer (first pairs)
        base64 #(.encodeToString (Base64/getEncoder) %)]
    (.mkdirs (io/file "test/fixtures/manifest"))
    (write! "manifest" message)
    (write! "manifest.mldsa87-p384.sig" (composite/sign scheme (:private-key (:composite signer)) context message))
    (write! "manifest.slh-dsa-sha2-256s.sig" (slh-dsa-sign (:slh-dsa signer) random message))
    (write! "keys.edn"
            (.getBytes (str (pr-str (mapv (fn [{:keys [composite slh-dsa]}]
                                            {:composite (base64 (:public-key composite))
                                             :slh-dsa (base64 (.getEncoded (.getPublic slh-dsa)))})
                                          pairs))
                            "\n")
                       "UTF-8"))))
