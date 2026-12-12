;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.openpgp-fixture
  "OpenPGP keys, certificates and signatures made in the test, so every
  case a verifier must refuse can be built on purpose: another key, a
  subkey without its binding or back signature, an expired or revoked key,
  a weak hash, a critical subpacket nobody knows."
  (:require [clojure.string :as str])
  (:import (java.io ByteArrayOutputStream)
           (java.math BigInteger)
           (java.security KeyPairGenerator MessageDigest Signature)
           (java.util Arrays Base64)))

(defn- bytes-of ^bytes [& parts]
  (let [out (ByteArrayOutputStream.)]
    (doseq [p parts]
      (cond (nil? p) nil
            (bytes? p) (.write out ^bytes p 0 (alength ^bytes p))
            (sequential? p) (doseq [x p] (.write out (int (bit-and (long x) 0xff))))
            (string? p) (let [b (.getBytes ^String p "UTF-8")] (.write out b 0 (alength b)))
            :else (.write out (int (bit-and (long p) 0xff)))))
    (.toByteArray out)))

(defn- be [n width] (map #(bit-and (bit-shift-right n (* 8 %)) 0xff) (range (dec width) -1 -1)))

(defn- mpi ^bytes [^bytes magnitude]
  (let [n (BigInteger. 1 magnitude)
        b (.toByteArray n)
        b (if (and (> (alength b) 1) (zero? (aget b 0))) (Arrays/copyOfRange b 1 (alength b)) b)]
    (bytes-of (be (.bitLength n) 2) b)))

(defn- der-children
  "The TLV elements inside the DER value `b`, as [tag value-bytes]."
  [^bytes b]
  (loop [i 0 out []]
    (if (>= i (alength b))
      out
      (let [tag (bit-and (aget b i) 0xff)
            l0 (bit-and (aget b (inc i)) 0xff)
            [len hdr] (if (< l0 0x80)
                        [l0 2]
                        (let [k (bit-and l0 0x7f)]
                          [(reduce #(+ (* %1 256) (bit-and (aget b (+ i 2 %2)) 0xff)) 0 (range k)) (+ 2 k)]))]
        (recur (+ i hdr len) (conj out [tag (Arrays/copyOfRange b (int (+ i hdr)) (int (+ i hdr len)))]))))))

(defn- rsa-numbers
  "The modulus and exponent of an RSA public key from its X.509 encoding."
  [^bytes spki]
  (let [[[_ spki-body]] (der-children spki)
        [_ [_ bitstring]] (der-children spki-body)
        [[_ rsa]] (der-children (Arrays/copyOfRange ^bytes bitstring 1 (alength ^bytes bitstring)))
        [[_ n] [_ e]] (der-children rsa)]
    [n e]))

(defn keypair
  "A key of `type`, :rsa (of `bits`, 2048 by default) or :ed25519 (the
  algorithm 22 encoding gpg writes), created at `created` seconds."
  ([type created] (keypair type created 2048))
  ([type created bits]
   (let [kp (if (= :rsa type)
              (.generateKeyPair (doto (KeyPairGenerator/getInstance "RSA") (.initialize (int bits))))
              (.generateKeyPair (KeyPairGenerator/getInstance "Ed25519")))
         enc (.getEncoded (.getPublic kp))
         body (if (= :rsa type)
                (let [[n e] (rsa-numbers enc)]
                  (bytes-of 4 (be created 4) 1 (mpi n) (mpi e)))
                (bytes-of 4 (be created 4) 22 9 [0x2B 0x06 0x01 0x04 0x01 0xDA 0x47 0x0F 0x01]
                          (be 263 2) 0x40 (Arrays/copyOfRange enc (- (alength enc) 32) (alength enc))))
         fingerprint (apply str (map #(format "%02X" (bit-and % 0xff))
                             (.digest (MessageDigest/getInstance "SHA-1") (bytes-of 0x99 (be (alength body) 2) body))))]
     {:type type :private (.getPrivate kp) :body body :created created
      :fingerprint fingerprint :key-id (subs fingerprint 24)})))

(defn subpacket
  "A signature subpacket of `type` holding `data`, marked critical when asked."
  ([type data] (subpacket type data false))
  ([type data critical?]
   (let [payload (bytes-of (bit-or type (if critical? 0x80 0)) data)
         n (alength payload)]
     (bytes-of (if (< n 192) [n] [(+ 192 (quot (- n 192) 256)) (mod (- n 192) 256)]) payload))))

(defn created-at [t] (subpacket 2 (be t 4)))
(defn issuer-fingerprint [key] (subpacket 33 (bytes-of 4 (map #(Integer/parseInt (apply str %) 16) (partition 2 (:fingerprint key))))))
(defn issuer-id [key] (subpacket 16 (map #(Integer/parseInt (apply str %) 16) (partition 2 (:key-id key)))))
(defn key-flags [flags] (subpacket 27 [flags]))
(defn key-expires [seconds] (subpacket 9 (be seconds 4)))
(defn sig-expires [seconds] (subpacket 3 (be seconds 4)))

(def ^:private hash-names {2 "SHA1" 8 "SHA256" 9 "SHA384" 10 "SHA512"})
(def ^:private digest-names {2 "SHA-1" 8 "SHA-256" 9 "SHA-384" 10 "SHA-512"})

(defn sign
  "A signature packet body by `key` of `type` over the byte arrays `parts`,
  hashed with `hash` (10, SHA-512, by default), with the `hashed` and
  `unhashed` subpackets."
  [key type parts & {:keys [hash hashed unhashed] :or {hash 10 hashed [] unhashed []}}]
  (let [pk (if (= :rsa (:type key)) 1 22)
        hashed-area (apply bytes-of hashed)
        unhashed-area (apply bytes-of unhashed)
        trailer (bytes-of 4 type pk hash (be (alength hashed-area) 2) hashed-area)
        input (bytes-of (apply bytes-of parts) trailer 4 0xff (be (alength trailer) 4))
        digest (.digest (MessageDigest/getInstance (digest-names hash)) input)
        material (if (= :rsa (:type key))
                   (let [s (doto (Signature/getInstance (str (hash-names hash) "withRSA")) (.initSign (:private key)) (.update input))]
                     (mpi (.sign s)))
                   (let [s (doto (Signature/getInstance "Ed25519") (.initSign (:private key)) (.update digest))
                         sig (.sign s)]
                     (bytes-of (mpi (Arrays/copyOfRange sig 0 32)) (mpi (Arrays/copyOfRange sig 32 64)))))]
    (bytes-of trailer (be (alength unhashed-area) 2) unhashed-area (aget digest 0) (aget digest 1) material)))

(defn packet
  "A packet of `tag` in the new format with a five-octet length."
  [tag ^bytes body]
  (bytes-of (bit-or 0xC0 tag) 0xFF (be (alength body) 4) body))

(defn- key-prefix [^bytes body] (bytes-of 0x99 (be (alength body) 2) body))

(defn- uid-prefix [^bytes uid] (bytes-of 0xB4 (be (alength uid) 4) uid))

(defn certificate
  "A certificate of `primary` with one user ID and the `subkeys`, each a
  map of :key, :flags, :expires (seconds after its creation), :back? (a
  primary key binding signature, true by default, hashed with :back-hash),
  :binding? (true by default) and :revoked?. :primary-flags sets the primary key's flags,
  :primary-expires its expiry in seconds after its creation, :revoked?
  revokes it, and :self-hash the hash of its self-signatures."
  [primary & {:keys [subkeys primary-flags primary-expires revoked? self-hash binding-time] :or {primary-flags 0x03 self-hash 10}}]
  (let [t (or binding-time (:created primary))
        uid (.getBytes "Fixture Key <fixture@example.org>" "UTF-8")
        prefix (key-prefix (:body primary))]
    (apply bytes-of
           (packet 6 (:body primary))
           (when revoked?
             (packet 2 (sign primary 0x20 [prefix] :hashed [(created-at t) (issuer-fingerprint primary)])))
           (packet 13 uid)
           (packet 2 (sign primary 0x13 [prefix (uid-prefix uid)] :hash self-hash
                           :hashed (cond-> [(created-at t) (key-flags primary-flags) (issuer-fingerprint primary)]
                                     primary-expires (conj (key-expires primary-expires)))))
           (for [{:keys [key flags expires back? binding? revoked? back-hash] :or {back? true binding? true back-hash 10}} subkeys
                 :let [parts [prefix (key-prefix (:body key))]
                       back (when back? (sign key 0x19 parts :hash back-hash :hashed [(created-at t) (issuer-fingerprint key)]))]
                 p (concat [(packet 14 (:body key))]
                           (when binding?
                             [(packet 2 (sign primary 0x18 parts :hash self-hash
                                              :hashed (cond-> [(created-at t) (key-flags flags) (issuer-fingerprint primary)]
                                                        expires (conj (key-expires expires)))
                                              :unhashed (if back [(subpacket 32 back)] [])))])
                           (when revoked?
                             [(packet 2 (sign primary 0x28 parts :hashed [(created-at t) (issuer-fingerprint primary)]))]))]
             p))))

(defn data-signature
  "A detached signature packet by `key` over `data` (a string or bytes),
  made at `t`, binary unless :type is 1."
  [key data t & {:keys [type hash hashed unhashed] :or {type 0 hash 10}}]
  (let [data (if (string? data) (.getBytes ^String data "UTF-8") data)
        data (if (= 1 type) (.getBytes (str/replace (String. ^bytes data "UTF-8") #"\r?\n" "\r\n") "UTF-8") data)]
    (packet 2 (sign key type [data] :hash hash
                    :hashed (or hashed [(created-at t) (issuer-fingerprint key)])
                    :unhashed (or unhashed [])))))

(defn crc24 [^bytes b]
  (reduce (fn [crc x]
            (loop [crc (bit-xor crc (bit-shift-left (bit-and (long x) 0xff) 16)) i 0]
              (if (= i 8) crc
                  (let [crc (bit-shift-left crc 1)]
                    (recur (if (pos? (bit-and crc 0x1000000)) (bit-xor crc 0x1864CFB) crc) (inc i))))))
          0xB704CE b))

(defn armor
  "`b` in ASCII armor of `kind`, such as \"PGP SIGNATURE\"."
  [kind ^bytes b]
  (let [encoded (.encodeToString (Base64/getEncoder) b)
        crc (crc24 b)]
    (str "-----BEGIN " kind "-----\n\n"
         (str/join "\n" (map #(apply str %) (partition-all 64 encoded))) "\n"
         "=" (.encodeToString (Base64/getEncoder) (bytes-of (be crc 3))) "\n"
         "-----END " kind "-----\n")))

(defn armored-key [cert] (armor "PGP PUBLIC KEY BLOCK" cert))
(defn armored-sig [sig] (armor "PGP SIGNATURE" sig))
