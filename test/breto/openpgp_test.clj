;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.openpgp-test
  (:require [babashka.fs :as fs]
            [breto.openpgp :as openpgp]
            [breto.openpgp-fixture :as f]
            [breto.support :as s :refer [path]]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(def ^:private fixtures "test/fixtures/openpgp")

(defn- fixture [name] (str (fs/path fixtures name)))

(def gpg-ed25519-fingerprint "4274746E49FFB0C61F66D105A1436B72AB4DB895")

(def ^:private now 1796256000) ; 2026-12-02
(def ^:private t0 1700000000)  ; 2023-11-14, when the fixture keys are made

(defn- reasons [f]
  (try (f) nil
       (catch clojure.lang.ExceptionInfo e
         (is (= :signature-invalid (:breto/problem (ex-data e))))
         (ex-data e))))

(defn- verify [key pinned sig file at]
  (openpgp/verify! key pinned sig file at {:signed (str (fs/file-name file))}))

(deftest a-key-shaped-like-tex-lives-verifies-text-signatures-of-its-checksums
  ;; TeX Live's key: RSA 2048, SHA-1 self-signatures on the user ID, a newer
  ;; SHA-512 binding of the signing subkey whose embedded back signature is
  ;; SHA-1, and text signatures over the checksum files
  (let [primary (f/keypair :rsa t0)
        sub (f/keypair :rsa t0)
        cert (f/certificate primary :self-hash 2 :subkeys [{:key sub :flags 0x02 :expires 100000 :back-hash 2}])
        sums "2fb7adc5  texlive.tlpdb\n"
        file (s/file! "texlive.tlpdb.sha512" sums)
        sig (f/armored-sig (f/data-signature sub sums (+ t0 500) :type 1))]
    (is (= (:fingerprint sub) (:fingerprint (verify (f/armored-key cert) (:fingerprint primary) sig file now))))
    (testing "the encryption subkey a certificate also binds cannot sign"
      (let [enc (f/keypair :rsa t0)
            keys (openpgp/certificate (f/certificate primary :subkeys [{:key enc :flags 0x0C}]) (:fingerprint primary))]
        (is (not (:can-sign? (second keys))))))
    (testing "the fingerprint may be written with spaces and in lower case"
      (is (verify cert (str/join " " (map #(apply str %) (partition 4 (str/lower-case (:fingerprint primary))))) sig file now)))
    (testing "a tampered checksum file fails"
      (is (some #(str/includes? % "does not match the data")
                (:reasons (reasons #(verify cert (:fingerprint primary) sig (s/file! "tampered" (str/replace sums "2fb" "3fb")) now))))))))

(deftest a-key-with-another-fingerprint-is-refused
  (let [primary (f/keypair :rsa t0)
        data (reasons #(verify (f/certificate primary) gpg-ed25519-fingerprint
                               (f/data-signature primary "data" (+ t0 1)) (s/file! "data" "data") now))]
    (is (str/includes? (first (:reasons data)) (str "not the pinned " gpg-ed25519-fingerprint)))))

(deftest a-signature-by-a-key-the-certificate-lacks-is-refused
  (testing "gpg's Ed25519 signature against another key"
    (let [primary (f/keypair :rsa t0)
          data (reasons #(verify (f/certificate primary) (:fingerprint primary)
                                 (slurp (fixture "gpg-ed25519.txt.asc")) (fixture "gpg-ed25519.txt") now))]
      (is (:wrong-key data))
      (is (str/includes? (first (:reasons data)) gpg-ed25519-fingerprint)))))
(deftest gpg-ed25519-signatures-verify
  (is (= gpg-ed25519-fingerprint
         (:fingerprint (verify (slurp (fixture "gpg-ed25519.key.asc")) gpg-ed25519-fingerprint
                               (slurp (fixture "gpg-ed25519.txt.asc")) (fixture "gpg-ed25519.txt") now))))
  (testing "one changed byte fails"
    (let [file (s/file! "changed.txt" (str/replace (slurp (fixture "gpg-ed25519.txt")) "a fixture" "A fixture"))]
      (is (reasons #(verify (slurp (fixture "gpg-ed25519.key.asc")) gpg-ed25519-fingerprint
                            (slurp (fixture "gpg-ed25519.txt.asc")) file now))))))

(deftest binary-signatures-are-read-like-armored-ones
  (let [primary (f/keypair :rsa t0)
        cert (f/certificate primary)
        file (s/file! "data" "data")
        sig (f/data-signature primary "data" (+ t0 10))]
    (is (verify cert (:fingerprint primary) sig file now))
    (is (verify (f/armored-key cert) (:fingerprint primary) (f/armored-sig sig) file now))))

(defn- signed-by-subkey
  "A certificate of a fresh primary key with one subkey that `subkey`
  describes, and a signature by the subkey over `data` at `t`."
  [subkey data t]
  (let [primary (f/keypair :rsa t0)
        sub (f/keypair (:type subkey :rsa) t0)
        cert (f/certificate primary :subkeys [(assoc subkey :key sub)])]
    {:primary primary :sub sub :cert cert :sig (f/data-signature sub data t)}))

(deftest subkeys-sign-only-when-bound-with-the-signing-flag-and-a-back-signature
  (let [file (s/file! "data" "data")]
    (testing "a properly bound signing subkey"
      (let [{:keys [primary cert sig sub]} (signed-by-subkey {:flags 0x02} "data" (+ t0 10))]
        (is (= (:fingerprint sub) (:fingerprint (verify cert (:fingerprint primary) sig file now))))))
    (testing "an Ed25519 subkey"
      (let [{:keys [primary cert sig]} (signed-by-subkey {:flags 0x02 :type :ed25519} "data" (+ t0 10))]
        (is (verify cert (:fingerprint primary) sig file now))))
    (testing "without the primary key binding signature"
      (let [{:keys [primary cert sig]} (signed-by-subkey {:flags 0x02 :back? false} "data" (+ t0 10))]
        (is (some #(str/includes? % "no valid primary key binding signature") (:reasons (reasons #(verify cert (:fingerprint primary) sig file now)))))))
    (testing "without a binding signature"
      (let [{:keys [primary cert sig]} (signed-by-subkey {:flags 0x02 :binding? false} "data" (+ t0 10))]
        (is (some #(str/includes? % "no valid binding signature") (:reasons (reasons #(verify cert (:fingerprint primary) sig file now)))))))
    (testing "an encryption subkey"
      (let [{:keys [primary cert sig]} (signed-by-subkey {:flags 0x0C} "data" (+ t0 10))]
        (is (some #(str/includes? % "no signing flag") (:reasons (reasons #(verify cert (:fingerprint primary) sig file now)))))))
    (testing "a revoked subkey"
      (let [{:keys [primary cert sig]} (signed-by-subkey {:flags 0x02 :revoked? true} "data" (+ t0 10))]
        (is (some #(str/includes? % "is revoked") (:reasons (reasons #(verify cert (:fingerprint primary) sig file now)))))))))

(deftest a-subkey-signs-only-before-it-expires
  (let [file (s/file! "data" "data")]
    (testing "a signature made before the expiry verifies, even long after it"
      (let [{:keys [primary cert sig]} (signed-by-subkey {:flags 0x02 :expires 1000} "data" (+ t0 999))]
        (is (verify cert (:fingerprint primary) sig file now))))
    (testing "a signature made after the expiry does not"
      (let [{:keys [primary cert sig]} (signed-by-subkey {:flags 0x02 :expires 1000} "data" (+ t0 1000))]
        (is (some #(str/includes? % "had expired") (:reasons (reasons #(verify cert (:fingerprint primary) sig file now)))))))))

(deftest a-binding-made-by-another-primary-key-binds-nothing
  (let [primary (f/keypair :rsa t0)
        other (f/keypair :rsa t0)
        sub (f/keypair :rsa t0)
        ;; the certificate of `other`, with its primary key packet swapped for
        ;; that of `primary`: every self-signature is then by a foreign key
        foreign (f/certificate other :subkeys [{:key sub :flags 0x02}])
        swapped (byte-array (concat (f/packet 6 (:body primary))
                                    (drop (alength ^bytes (f/packet 6 (:body other))) foreign)))
        keys (openpgp/certificate swapped (:fingerprint primary))]
    (is (not-any? :can-sign? keys))
    (is (= "no valid self-signature" (:reason (first keys))))
    (is (= "the key binds no key that may sign" (openpgp/key-problem swapped (:fingerprint primary))))))

(deftest a-revoked-primary-key-signs-nothing
  (let [primary (f/keypair :rsa t0)
        cert (f/certificate primary :revoked? true)
        file (s/file! "data" "data")]
    (is (some #(str/includes? % "is revoked")
              (:reasons (reasons #(verify cert (:fingerprint primary) (f/data-signature primary "data" (+ t0 10)) file now)))))))

(deftest a-revoked-primary-key-takes-its-subkeys-along
  (let [primary (f/keypair :rsa t0)
        sub (f/keypair :rsa t0)
        cert (f/certificate primary :revoked? true :subkeys [{:key sub :flags 0x02}])
        file (s/file! "data" "data")]
    (is (some #(str/includes? % "is revoked")
              (:reasons (reasons #(verify cert (:fingerprint primary) (f/data-signature sub "data" (+ t0 10)) file now)))))
    (is (every? :revoked? (openpgp/certificate cert (:fingerprint primary))))))

(deftest a-subkey-signs-nothing-after-its-primary-key-expired
  (let [primary (f/keypair :rsa t0)
        sub (f/keypair :rsa t0)
        cert (f/certificate primary :primary-expires 1000 :subkeys [{:key sub :flags 0x02 :expires 100000}])
        file (s/file! "data" "data")]
    (testing "a signature made before the primary key expired verifies"
      (is (verify cert (:fingerprint primary) (f/data-signature sub "data" (+ t0 999)) file now)))
    (testing "a signature made after it does not, though the subkey's own expiry is later"
      (is (some #(str/includes? % "had expired")
                (:reasons (reasons #(verify cert (:fingerprint primary) (f/data-signature sub "data" (+ t0 5000)) file now))))))
    (testing "a subkey without an expiry of its own inherits the primary key's"
      (let [cert (f/certificate primary :primary-expires 1000 :subkeys [{:key sub :flags 0x02}])]
        (is (some #(str/includes? % "had expired")
                  (:reasons (reasons #(verify cert (:fingerprint primary) (f/data-signature sub "data" (+ t0 5000)) file now)))))))))

(deftest data-signatures-need-a-strong-hash-and-a-valid-time
  (let [primary (f/keypair :rsa t0)
        cert (f/certificate primary)
        file (s/file! "data" "data")
        fingerprint (:fingerprint primary)]
    (testing "SHA-256 and SHA-384 verify"
      (is (verify cert fingerprint (f/data-signature primary "data" (+ t0 10) :hash 8) file now))
      (is (verify cert fingerprint (f/data-signature primary "data" (+ t0 10) :hash 9) file now)))
    (testing "SHA-1 does not, though it counts inside a certificate"
      (is (some #(str/includes? % "hash algorithm 2") (:reasons (reasons #(verify cert fingerprint (f/data-signature primary "data" (+ t0 10) :hash 2) file now)))))
      (is (verify (f/certificate primary :self-hash 2) fingerprint (f/data-signature primary "data" (+ t0 10)) file now)))
    (testing "a signature from the future"
      (is (some #(str/includes? % "in the future") (:reasons (reasons #(verify cert fingerprint (f/data-signature primary "data" (+ now 2 openpgp/max-skew-seconds)) file now))))))
    (testing "an expired signature"
      (is (some #(str/includes? % "has expired")
                (:reasons (reasons #(verify cert fingerprint (f/data-signature primary "data" (+ t0 10) :hashed [(f/created-at (+ t0 10)) (f/sig-expires 60) (f/issuer-fingerprint primary)]) file now))))))
    (testing "a signature without a creation time"
      (is (some #(str/includes? % "no hashed creation time")
                (:reasons (reasons #(verify cert fingerprint (f/data-signature primary "data" (+ t0 10) :hashed [(f/issuer-fingerprint primary)]) file now))))))
    (testing "a critical subpacket of unknown meaning"
      (is (some #(str/includes? % "critical subpacket")
                (:reasons (reasons #(verify cert fingerprint (f/data-signature primary "data" (+ t0 10) :hashed [(f/created-at (+ t0 10)) (f/subpacket 20 [0 0 0 0 0 1 0 1 0x61 0x62] true)]) file now))))))
    (testing "a certification instead of a document signature"
      (is (some #(str/includes? % "no signature of a document")
                (:reasons (reasons #(verify cert fingerprint (f/data-signature primary "data" (+ t0 10) :type 0x13) file now))))))
    (testing "a signature older than its key"
      (is (some #(str/includes? % "older than key")
                (:reasons (reasons #(verify cert fingerprint (f/data-signature primary "data" (- t0 10)) file now))))))))

(deftest the-issuer-can-be-named-by-key-id-or-not-at-all
  (let [primary (f/keypair :rsa t0)
        cert (f/certificate primary)
        file (s/file! "data" "data")
        t (+ t0 10)]
    (is (verify cert (:fingerprint primary) (f/data-signature primary "data" t :hashed [(f/created-at t)] :unhashed [(f/issuer-id primary)]) file now))
    (is (verify cert (:fingerprint primary) (f/data-signature primary "data" t :hashed [(f/created-at t)]) file now))))

(deftest one-valid-signature-among-several-suffices
  (let [primary (f/keypair :rsa t0)
        stranger (f/keypair :rsa t0)
        cert (f/certificate primary)
        file (s/file! "data" "data")]
    (is (verify cert (:fingerprint primary)
                (byte-array (concat (f/data-signature stranger "data" (+ t0 10)) (f/data-signature primary "data" (+ t0 10))))
                file now))))

(deftest text-signatures-hash-line-endings-as-crlf
  (let [primary (f/keypair :ed25519 t0)
        cert (f/certificate primary)
        text "first line\nsecond line\r\nthird\n"
        file (s/file! "text" text)]
    (is (verify cert (:fingerprint primary) (f/data-signature primary text (+ t0 10) :type 1) file now))
    (testing "as a binary signature the same bytes fail"
      (is (reasons #(verify cert (:fingerprint primary) (f/data-signature primary (str/replace text #"\r?\n" "\r\n") (+ t0 10)) file now))))))

(deftest small-rsa-keys-are-refused
  (let [primary (f/keypair :rsa t0 1024)
        cert (f/certificate primary)
        file (s/file! "data" "data")]
    (is (reasons #(verify cert (:fingerprint primary) (f/data-signature primary "data" (+ t0 10)) file now)))))

(deftest broken-input-is-refused-with-a-reason
  (let [primary (f/keypair :rsa t0)
        cert (f/certificate primary)
        file (s/file! "data" "data")
        sig (f/armored-sig (f/data-signature primary "data" (+ t0 10)))
        fingerprint (:fingerprint primary)]
    (testing "a broken armor checksum"
      (let [lines (str/split-lines sig)
            broken (str/join "\n" (map #(if (str/starts-with? % "=") "=AAAA" %) lines))]
        (is (some #(str/includes? % "checksum does not match") (:reasons (reasons #(verify cert fingerprint broken file now)))))))
    (testing "a truncated signature"
      (let [b (f/data-signature primary "data" (+ t0 10))]
        (is (reasons #(verify cert fingerprint (java.util.Arrays/copyOf ^bytes b (- (alength ^bytes b) 20)) file now)))))
    (testing "an empty or missing signature"
      (is (some #(str/includes? % "no signature packet") (:reasons (reasons #(verify cert fingerprint (byte-array 0) file now)))))
      (is (reasons #(verify cert fingerprint "not a signature" file now))))
    (testing "an oversized signature file"
      (is (some #{"too large"} (:reasons (reasons #(verify cert fingerprint (byte-array (inc openpgp/max-signature-bytes)) file now))))))
    (testing "a key that does not parse"
      (is (str/includes? (openpgp/key-problem "-----BEGIN PGP PUBLIC KEY BLOCK-----\n\nAAAA\n-----END PGP PUBLIC KEY BLOCK-----\n" fingerprint)
                         "packet header"))
      (is (str/includes? (openpgp/key-problem (f/armor "PGP PUBLIC KEY BLOCK" (f/packet 13 (.getBytes "uid"))) fingerprint)
                         "does not start with a public key packet"))
      (is (str/includes? (openpgp/key-problem "garbage" fingerprint) "packet"))
      (is (str/includes? (openpgp/key-problem (f/armored-key cert) "ABC") "40 hex digits")))
    (testing "a certificate holding two keys"
      (is (str/includes? (openpgp/key-problem (byte-array (concat cert (f/certificate (f/keypair :rsa t0)))) fingerprint) "more than one certificate")))))

(deftest crc24-matches-the-rfc-test-value
  (is (= 0xB704CE (openpgp/crc24 (byte-array 0))))
  (testing "against the checksum gpg wrote"
    (let [armored (slurp (fixture "gpg-ed25519.txt.asc"))]
      (is (pos? (alength (openpgp/dearmor armored "PGP SIGNATURE")))))))
