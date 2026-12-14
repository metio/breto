;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.openpgp-signature-test
  "Packages whose release is signed with OpenPGP, checked in process
  against the key the definition pins."
  (:require [breto.doctor :as doctor]
            [breto.openpgp-fixture :as f]
            [breto.store :as store]
            [breto.support :as s :refer [path]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(def ^:private base "https://downloads.example.org/tool/1.2.3/")
(def ^:private t0 1700000000)

(def ^:private signer (delay (f/keypair :ed25519 t0)))
(def ^:private stranger (delay (f/keypair :ed25519 t0)))

(defn- openpgp [key]
  {:fingerprint (:fingerprint key) :key (f/armored-key (f/certificate key))})

(defn- world
  "tool 1.2.3 as one binary, its SHA256SUMS, and signatures over both by
  `by`."
  [by]
  (let [binary "#!/bin/sh\necho tool\n"
        file (s/file! "tool" binary)
        sums (str (s/sha256 file) "  tool\n")]
    (s/fake-io {(str base "tool") file
                (str base "tool.asc") (s/file! "tool.asc" (f/armored-sig (f/data-signature by binary (+ t0 10))))
                (str base "SHA256SUMS") (s/file! "SHA256SUMS" sums)
                (str base "SHA256SUMS.asc") (s/file! "SHA256SUMS.asc" (f/armored-sig (f/data-signature by sums (+ t0 10))))}
               {"https://downloads.example.org/tool/latest" "1.2.3"
                (str base "SHA256SUMS") sums}
               (atom []))))

(defn- install [signature by]
  (s/define! "tool" {:source {:text "https://downloads.example.org/tool/latest"} :tag-prefix ""
                     :url "https://downloads.example.org/tool/{version}/{asset}"
                     :asset "tool" :bins {"tool" "tool"} :checksum "SHA256SUMS"
                     :signature signature})
  (s/breto! {:packages ["tool"]} ["install" "tool"] {:io (world by)}))

(deftest an-openpgp-signature-over-the-asset-is-checked-without-cosign
  (let [{:keys [code out]} (install {:openpgp (openpgp @signer) :bundle "{asset}.asc"} @signer)]
    (is (= 0 code) out)
    (is (str/includes? out "[OK] tool 1.2.3 installed with a verified signature"))
    (is (:signed (store/read-meta {:store (path "store")} "tool" "1.2.3")))))

(deftest an-openpgp-signature-over-the-checksum-file-is-checked
  (let [{:keys [code out]} (install {:openpgp (openpgp @signer) :bundle "SHA256SUMS.asc" :of :checksum} @signer)]
    (is (= 0 code) out)
    (is (str/includes? out "installed with a verified signature"))))

(deftest a-signature-by-another-key-installs-nothing
  (let [{:keys [code out]} (install {:openpgp (openpgp @signer) :bundle "{asset}.asc"} @stranger)]
    (is (= 1 code))
    (is (str/includes? out "The OpenPGP signature of tool does not verify against the pinned key"))
    (is (str/includes? out "upstream changed its signing key"))
    (is (not (store/installed? {:store (path "store")} "tool" "1.2.3" ["tool"])))))

(deftest a-definition-whose-key-does-not-match-its-fingerprint-is-invalid
  (let [{:keys [code out]} (install {:openpgp (assoc (openpgp @signer) :fingerprint (:fingerprint @stranger)) :bundle "{asset}.asc"} @signer)]
    (is (= 1 code))
    (is (str/includes? out "The definition of tool is invalid."))
    (is (str/includes? out (str ":signature :openpgp :key cannot serve: the key's fingerprint is "
                                (:fingerprint @signer) ", not the pinned " (:fingerprint @stranger))))
    (is (not (store/installed? {:store (path "store")} "tool" "1.2.3" ["tool"])))))

(deftest openpgp-signatures-need-a-bundle-and-no-cosign-fields
  (doseq [signature [{:openpgp (openpgp @signer)}
                     {:openpgp (openpgp @signer) :bundle "{asset}.asc" :issuer "https://issuer"}
                     {:openpgp (dissoc (openpgp @signer) :key) :bundle "{asset}.asc"}
                     {:openpgp (openpgp @signer) :bundle "{asset}.asc" :of :checksum :checksum nil}]]
    (is (thrown? clojure.lang.ExceptionInfo
                 (s/normalize (cond-> {:name "tool" :source {:github "acme/tool"} :asset "tool" :signature signature}
                                (not= :checksum (:of signature)) (assoc :checksum "SHA256SUMS")))))))

(deftest doctor-asks-for-no-cosign-for-openpgp-signatures
  (let [registry {"tool" {:signature {:openpgp (openpgp @signer) :bundle "{asset}.asc"}}}
        {:keys [level title]} (doctor/signature-check {:packages ["tool"]} registry (constantly nil))]
    (is (= :ok level))
    (is (= "No configured package requires a signature" title))))
