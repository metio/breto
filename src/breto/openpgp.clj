;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.openpgp
  "OpenPGP signatures, checked in process against one certificate that the
  package definition pins by the fingerprint of its primary key. Only what a
  detached signature over a release needs is read: version 4 keys and
  signatures, RSA of at least 2048 bits and Ed25519, SHA-256, SHA-384 and
  SHA-512. There is no keyring, trust model or network lookup; the pinned
  certificate is the whole trust anchor, so a key a certificate does not
  bind to its primary key with signatures that verify never signs anything.

  A subkey signs only when the newest valid binding signature of the
  primary key gives it the signing flag and carries a primary key binding
  signature made by the subkey itself, as RFC 4880 requires of signing
  subkeys. A signature counts when it was made while its key was valid: a
  key that expired after the release was signed still verifies it, so a
  frozen release stays installable, while a revoked key verifies nothing."
  (:require [clojure.string :as str])
  (:import (java.io FileInputStream InputStream)
           (java.math BigInteger)
           (java.security KeyFactory MessageDigest Signature)
           (java.security.spec X509EncodedKeySpec)
           (java.util Arrays Base64)))

(def max-signature-bytes
  "The largest signature file read. A detached signature is a few hundred
  bytes; the bound keeps a hostile mirror from making breto parse megabytes."
  65536)

(def min-rsa-bits 2048)

(def max-skew-seconds
  "How far in the future a signature's creation time may be, for clocks that
  disagree."
  86400)

(defn- malformed! [message]
  (throw (ex-info message {::malformed true})))

(defn- u8 ^long [^bytes b i] (bit-and (long (aget b (int i))) 0xff))

(defn- cursor [^bytes b] {:b b :pos (volatile! 0) :end (alength b)})

(defn- remaining? [{:keys [pos end]}] (< @pos end))

(defn- take-bytes! ^bytes [{:keys [b pos end]} n]
  (let [p @pos]
    (when (or (neg? n) (> (+ p n) end))
      (malformed! "truncated OpenPGP data"))
    (vreset! pos (+ p n))
    (Arrays/copyOfRange ^bytes b (int p) (int (+ p n)))))

(defn- byte! ^long [c] (u8 (take-bytes! c 1) 0))

(defn- uint! [c n] (reduce (fn [acc _] (+ (* acc 256) (byte! c))) 0 (range n)))

(defn- hex [^bytes b] (apply str (map #(format "%02X" (bit-and (long %) 0xff)) b)))

(defn- unhex ^bytes [s] (byte-array (map #(unchecked-byte (Integer/parseInt (apply str %) 16)) (partition 2 s))))

(defn- concat-bytes ^bytes [& parts]
  (let [out (java.io.ByteArrayOutputStream.)]
    (doseq [^bytes p parts] (.write out p 0 (alength p)))
    (.toByteArray out)))

(defn- be-bytes ^bytes [n width]
  (byte-array (map #(unchecked-byte (bit-and (bit-shift-right n (* 8 %)) 0xff)) (range (dec width) -1 -1))))

(defn- mpi-bytes! ^bytes [c]
  (take-bytes! c (quot (+ (uint! c 2) 7) 8)))

(defn- mpi! ^BigInteger [c] (BigInteger. 1 (mpi-bytes! c)))

;; Armor and packets

(defn crc24
  "The CRC-24 of `b` that ASCII armor appends as its checksum line."
  [^bytes b]
  (reduce (fn [crc x]
            (loop [crc (bit-xor crc (bit-shift-left (bit-and (long x) 0xff) 16)) i 0]
              (if (= i 8)
                crc
                (let [crc (bit-shift-left crc 1)]
                  (recur (if (pos? (bit-and crc 0x1000000)) (bit-xor crc 0x1864CFB) crc) (inc i))))))
          0xB704CE b))

(defn dearmor
  "The bytes inside the ASCII armor block of `kind`, such as \"PGP
  SIGNATURE\", in `text`. Armor headers are skipped; a checksum line, when
  present, must match."
  ^bytes [text kind]
  (let [begin (str "-----BEGIN " kind "-----")
        end (str "-----END " kind "-----")
        lines (map str/trim (str/split-lines text))
        after-begin (rest (drop-while #(not= begin %) lines))
        _ (when-not (some #{begin} lines) (malformed! (str "no " begin " line")))
        [inside tail] (split-with #(not= end %) after-begin)
        _ (when (empty? tail) (malformed! (str "no " end " line")))
        [head body] (split-with (complement str/blank?) inside)
        data (remove str/blank? (if (every? #(re-matches #"[A-Za-z0-9-]+: .*" %) head) body inside))
        [b64 crc] (if (some-> (last data) (str/starts-with? "="))
                    [(butlast data) (subs (last data) 1)]
                    [data nil])
        decoded (try (.decode (Base64/getDecoder) ^String (apply str b64))
                     (catch IllegalArgumentException e (malformed! (str "the armor is no base64: " (ex-message e)))))]
    (when (and crc (not= (crc24 decoded)
                         (try (BigInteger. 1 (.decode (Base64/getDecoder) ^String crc))
                              (catch IllegalArgumentException _ -1))))
      (malformed! "the armor checksum does not match"))
    (when (and crc (not= (count crc) 4))
      (malformed! "the armor checksum is no 24-bit value"))
    decoded))

(defn- new-length! [c]
  (let [o (byte! c)]
    (cond (< o 192) o
          (< o 224) (+ (* (- o 192) 256) (byte! c) 192)
          (= o 255) (uint! c 4)
          :else (malformed! "partial body lengths are not allowed in keys and signatures"))))

(defn packets
  "The packets of `b` as {:tag :body}."
  [^bytes b]
  (let [c (cursor b)]
    (loop [out []]
      (if-not (remaining? c)
        out
        (let [ctb (byte! c)
              _ (when (zero? (bit-and ctb 0x80)) (malformed! "no OpenPGP packet header"))
              [tag len] (if (pos? (bit-and ctb 0x40))
                          [(bit-and ctb 0x3f) (new-length! c)]
                          [(bit-shift-right (bit-and ctb 0x3c) 2)
                           (case (int (bit-and ctb 3))
                             0 (uint! c 1) 1 (uint! c 2) 2 (uint! c 4)
                             (malformed! "indeterminate packet lengths are not allowed"))])]
          (recur (conj out {:tag tag :body (take-bytes! c len)})))))))

(defn- armored? [^bytes b]
  (str/starts-with? (String. b 0 (int (min 64 (alength b))) "ISO-8859-1") "-----BEGIN "))

(defn read-packets
  "The packets of `input`, a string or bytes, armored as `kind` or binary."
  [input kind]
  (let [b (if (string? input) (.getBytes ^String input "UTF-8") input)
        b (if (armored? b) (dearmor (String. ^bytes b "UTF-8") kind) b)]
    (packets b)))

;; Keys

(def ^:private ed25519-oid (unhex "2B06010401DA470F01"))

(def ^:private ed25519-spki (unhex "302A300506032B6570032100"))

(defn- key-hash-prefix ^bytes [^bytes body]
  (concat-bytes (byte-array [(unchecked-byte 0x99)]) (be-bytes (alength body) 2) body))

(defn public-key
  "A version 4 public key or subkey packet body as a map: :fingerprint and
  :key-id in upper-case hex, :created in seconds, and :type :rsa,
  :ed25519 or :unsupported with its key material."
  [^bytes body]
  (let [c (cursor body)
        version (byte! c)]
    (when-not (= 4 version)
      (malformed! (str "OpenPGP version " version " keys are not supported")))
    (let [created (uint! c 4)
          algo (byte! c)
          material (case (int algo)
                     (1 3) {:type :rsa :n (mpi! c) :e (mpi! c)}
                     22 (let [oid (take-bytes! c (byte! c))
                              point (mpi-bytes! c)]
                          (if (and (Arrays/equals oid ^bytes ed25519-oid) (= 33 (alength point)) (= 0x40 (u8 point 0)))
                            {:type :ed25519 :point (Arrays/copyOfRange point 1 33)}
                            {:type :unsupported}))
                     27 {:type :ed25519 :point (take-bytes! c 32)}
                     {:type :unsupported})
          fingerprint (hex (.digest (MessageDigest/getInstance "SHA-1") (key-hash-prefix body)))]
      (assoc material :algo algo :created created :body body
             :fingerprint fingerprint :key-id (subs fingerprint 24)))))

;; Signatures

(defn- subpackets [^bytes area hashed?]
  (let [c (cursor area)]
    (loop [out []]
      (if-not (remaining? c)
        out
        (let [o (byte! c)
              len (cond (< o 192) o
                        (< o 255) (+ (* (- o 192) 256) (byte! c) 192)
                        :else (uint! c 4))
              _ (when (zero? len) (malformed! "empty signature subpacket"))
              data (take-bytes! c len)
              t (u8 data 0)]
          (recur (conj out {:type (bit-and t 0x7f) :critical? (pos? (bit-and t 0x80))
                            :data (Arrays/copyOfRange data 1 (int len)) :hashed? hashed?})))))))

(defn signature
  "A signature packet body as a map: :version, :type, :pk and :hash
  algorithm ids, the :subpackets, the :left16 bits of the hash, the
  signature :material and the :trailer the hash covers."
  [^bytes body]
  (let [c (cursor body)
        version (byte! c)]
    (if-not (= 4 version)
      {:version version}
      (let [type (byte! c) pk (byte! c) hash (byte! c)
            hashed-len (uint! c 2)
            hashed (take-bytes! c hashed-len)
            unhashed (take-bytes! c (uint! c 2))
            left16 (take-bytes! c 2)
            material (case (int pk)
                       (1 3) {:s (mpi! c)}
                       22 {:r (mpi-bytes! c) :s (mpi-bytes! c)}
                       27 {:sig (take-bytes! c 64)}
                       nil)]
        {:version 4 :type type :pk pk :hash hash :left16 left16 :material material
         :trailer (Arrays/copyOfRange body 0 (int (+ 6 hashed-len)))
         :subpackets (into (subpackets hashed true) (subpackets unhashed false))}))))

(defn- hashed-value
  "The data of the first hashed subpacket of `type` in `sig`."
  [sig type]
  (some #(when (and (:hashed? %) (= type (:type %))) (:data %)) (:subpackets sig)))

(defn- any-value [sig type]
  (some #(when (= type (:type %)) (:data %)) (:subpackets sig)))

(defn- uint-of [^bytes b] (when (and b (= 4 (alength b))) (reduce #(+ (* %1 256) (bit-and (long %2) 0xff)) 0 b)))

(defn created [sig] (uint-of (hashed-value sig 2)))

(defn- expiry
  "The time a subpacket of `type` holding seconds after `from` names, nil
  for none or zero."
  [sig type from]
  (when-let [seconds (uint-of (hashed-value sig type))]
    (when (pos? seconds) (+ from seconds))))

(defn- key-flags [sig] (some-> (hashed-value sig 27) (#(when (pos? (alength ^bytes %)) (u8 % 0)))))

(defn- issuers
  "The fingerprint and key id the signature names as its issuer, upper-case hex."
  [sig]
  {:fingerprint (some-> (any-value sig 33) (#(when (= 21 (alength ^bytes %)) (hex (Arrays/copyOfRange ^bytes % 1 21)))))
   :key-id (some-> (any-value sig 16) (#(when (= 8 (alength ^bytes %)) (hex %))))})

(def ^:private understood-subpackets
  "Subpacket types whose meaning is known; one marked critical with any other
  type makes the signature invalid. Notations (20) are among the others,
  since a critical notation asks for a meaning nobody here knows."
  #{2 3 4 5 7 9 11 12 16 21 22 23 25 26 27 28 29 30 31 32 33 34 35 39})

(def ^:private hash-algorithms
  "The accepted hash algorithms. SHA-1 counts only inside a certificate,
  for self-signatures and the primary key binding signatures of subkeys:
  forging one of those takes a second preimage of data the key holder
  chose, which SHA-1 still resists, while a data signature over SHA-1 falls
  to a collision the signer was tricked into signing. Long-lived keys, the
  TeX Live key among them, still carry SHA-1 binding signatures."
  {2 {:name "SHA-1" :digest-info (unhex "3021300906052B0E03021A05000414") :key-only true}
   8 {:name "SHA-256" :digest-info (unhex "3031300D060960864801650304020105000420")}
   9 {:name "SHA-384" :digest-info (unhex "3041300D060960864801650304020205000430")}
   10 {:name "SHA-512" :digest-info (unhex "3051300D060960864801650304020305000440")}})

(defn- finish ^bytes [^MessageDigest md sig]
  (let [^bytes trailer (:trailer sig)]
    (.update md trailer)
    (.update md (byte-array [(unchecked-byte 4) (unchecked-byte 0xff)]))
    (.update md (be-bytes (alength trailer) 4))
    (.digest md)))

(defn- fixed ^bytes [^BigInteger n k]
  (let [b (.toByteArray n)
        len (alength b)]
    (cond (= len k) b
          (and (= len (inc k)) (zero? (aget b 0))) (Arrays/copyOfRange b 1 (int len))
          (< len k) (concat-bytes (byte-array (- k len)) b)
          :else nil)))

(defn- rsa-valid? [{:keys [^BigInteger n ^BigInteger e]} ^BigInteger s ^bytes digest-info ^bytes digest]
  (let [k (quot (+ (.bitLength n) 7) 8)
        t (concat-bytes digest-info digest)
        padding (- k (alength t) 3)]
    (boolean
     (and (>= (.bitLength n) min-rsa-bits) (pos? (.signum s)) (neg? (.compareTo s n)) (>= padding 8)
          (Arrays/equals (fixed (.modPow s e n) k)
                         (concat-bytes (byte-array [0 1]) (byte-array padding (unchecked-byte 0xff)) (byte-array [0]) t))))))

(defn- ed25519-valid? [^bytes point ^bytes sig ^bytes digest]
  (try
    (let [pub (.generatePublic (KeyFactory/getInstance "Ed25519") (X509EncodedKeySpec. (concat-bytes ed25519-spki point)))
          verifier (doto (Signature/getInstance "Ed25519") (.initVerify pub) (.update digest))]
      (.verify verifier sig))
    (catch Exception _ false)))

(defn- left-pad ^bytes [^bytes b n]
  (when (<= (alength b) n) (concat-bytes (byte-array (- n (alength b))) b)))

(defn- math-valid?
  "Whether `sig`, whose hash over the signed data and its trailer is
  `digest`, is a signature of `key`."
  [key sig ^bytes digest]
  (let [{:keys [material pk ^bytes left16]} sig]
    (boolean
     (and material
          (= (u8 digest 0) (u8 left16 0)) (= (u8 digest 1) (u8 left16 1))
          (case (:type key)
            :rsa (and (#{1 3} pk) (rsa-valid? key (:s material) (:digest-info (hash-algorithms (:hash sig))) digest))
            :ed25519 (cond
                       (and (= 22 pk) (= 22 (:algo key)))
                       (let [r (left-pad (:r material) 32) s (left-pad (:s material) 32)]
                         (and r s (ed25519-valid? (:point key) (concat-bytes r s) digest)))
                       (and (= 27 pk) (= 27 (:algo key)))
                       (ed25519-valid? (:point key) (:sig material) digest)
                       :else false)
            false)))))

(defn- digest-of
  "The hash of `parts`, byte arrays, under the hash algorithm of `sig`."
  ^bytes [sig parts]
  (let [md (MessageDigest/getInstance (:name (hash-algorithms (:hash sig))))]
    (doseq [^bytes p parts] (.update md p))
    (finish md sig)))

(defn- problem
  "Why `sig` cannot be checked at all, or nil. `key-sig?` says it is a
  signature inside a certificate, where SHA-1 is accepted."
  [sig key-sig?]
  (cond
    (not= 4 (:version sig)) (str "version " (:version sig) " signatures are not supported")
    (not (and (hash-algorithms (:hash sig)) (or key-sig? (not (:key-only (hash-algorithms (:hash sig)))))))
    (str "hash algorithm " (:hash sig) " is not accepted; SHA-256, SHA-384 and SHA-512 are")
    (nil? (:material sig)) (str "public key algorithm " (:pk sig) " is not supported")
    (nil? (created sig)) "the signature has no hashed creation time"
    (some #(and (:critical? %) (not (understood-subpackets (:type %)))) (:subpackets sig))
    "the signature has a critical subpacket of unknown meaning"))

;; Certificates

(defn- self-signed?
  "Whether `sig` is valid over `parts`, made by `signer`, and no younger
  than the key it binds."
  [signer sig parts]
  (and (nil? (problem sig true))
       (>= (created sig) (:created signer))
       (math-valid? signer sig (digest-of sig parts))))

(defn- newest [sigs] (last (sort-by created sigs)))

(defn- components
  "The packets after the primary key, grouped into user IDs, user
  attributes and subkeys, each with the signatures that follow it."
  [more]
  (reduce (fn [acc {:keys [tag body]}]
            (case (int tag)
              2 (update-in acc [(dec (count acc)) :sigs] conj (signature body))
              (13 14 17) (conj acc {:tag tag :body body :sigs []})
              6 (malformed! "the key holds more than one certificate")
              acc))
          [{:tag 6 :sigs []}]
          more))

(defn normalize-fingerprint
  "`fingerprint` in upper case without spaces."
  [fingerprint]
  (str/upper-case (str/replace (str fingerprint) #"\s" "")))

(defn certificate
  "The keys of the certificate `key`, armored or binary, whose primary key
  must have the v4 fingerprint `pinned`. Each key carries :role, :can-sign?,
  :expires (seconds, nil for never), :revoked? and, when it cannot sign,
  the :reason. A subkey counts as revoked when the primary key is, and
  expires no later than the primary key does."
  [key pinned]
  (let [[head & more] (remove #(#{10 12} (:tag %)) (read-packets key "PGP PUBLIC KEY BLOCK"))
        _ (when-not (= 6 (:tag head)) (malformed! "the key does not start with a public key packet"))
        primary (public-key (:body head))
        pinned (normalize-fingerprint pinned)]
    (when-not (= pinned (:fingerprint primary))
      (throw (ex-info (str "the key's fingerprint is " (:fingerprint primary) ", not the pinned " pinned)
                      {::wrong-key true :fingerprint (:fingerprint primary) :pinned pinned})))
    (let [[own & others] (components more)
          prefix (key-hash-prefix (:body primary))
          valid-own (filter #(self-signed? primary % [prefix]) (:sigs own))
          uid-sigs (for [{:keys [tag body sigs]} others :when (= 13 tag)
                         :let [uid (concat-bytes (byte-array [(unchecked-byte 0xB4)]) (be-bytes (alength ^bytes body) 4) body)]
                         sig sigs
                         :when (and (<= 0x10 (:type sig) 0x13) (self-signed? primary sig [prefix uid]))]
                     sig)
          primary-self (newest (concat uid-sigs (filter #(= 0x1F (:type %)) valid-own)))
          primary-key (assoc primary :role :primary
                             :revoked? (boolean (some #(= 0x20 (:type %)) valid-own))
                             :expires (some-> primary-self (expiry 9 (:created primary)))
                             :can-sign? (boolean (and primary-self (not= :unsupported (:type primary))
                                                      (or (nil? (key-flags primary-self))
                                                          (pos? (bit-and (key-flags primary-self) 0x02))))))
          earliest (fn [& ts] (some->> (seq (remove nil? ts)) (apply min)))
          subkeys (for [{:keys [tag body sigs]} others :when (= 14 tag)
                        :let [sub (public-key body)
                              parts [prefix (key-hash-prefix body)]
                              valid (filter #(and (#{0x18 0x28} (:type %)) (self-signed? primary % parts)) sigs)
                              binding (newest (filter #(= 0x18 (:type %)) valid))
                              flags (some-> binding key-flags)
                              back (some-> binding (any-value 32) signature)
                              back-valid? (boolean (and back (= 0x19 (:type back)) (self-signed? sub back parts)))]]
                    (assoc sub :role :subkey
                           :revoked? (boolean (or (:revoked? primary-key) (some #(= 0x28 (:type %)) valid)))
                           :expires (earliest (some-> binding (expiry 9 (:created sub))) (:expires primary-key))
                           :can-sign? (boolean (and binding flags (pos? (bit-and flags 0x02)) back-valid?
                                                    (not= :unsupported (:type sub))))
                           :reason (cond (nil? binding) "no valid binding signature from the primary key"
                                         (not (and flags (pos? (bit-and flags 0x02)))) "the binding gives it no signing flag"
                                         (not back-valid?) "no valid primary key binding signature from the subkey"
                                         (= :unsupported (:type sub)) "its algorithm is not supported")))]
      (into [(cond-> primary-key
               (not (:can-sign? primary-key))
               (assoc :reason (if primary-self "its self-signature gives it no signing flag" "no valid self-signature")))]
            subkeys))))

(defn key-problem
  "Why the certificate `key` cannot serve as the pinned key `fingerprint`,
  or nil: it does not parse, has another fingerprint, or binds no key that
  may sign."
  [key fingerprint]
  (cond
    (not (re-matches #"[0-9A-F]{40}" (normalize-fingerprint fingerprint)))
    "the fingerprint is not the 40 hex digits of a version 4 key"
    :else
    (try
      (when-not (some :can-sign? (certificate key fingerprint))
        "the key binds no key that may sign")
      (catch clojure.lang.ExceptionInfo e (ex-message e))
      (catch Exception e (str "the key does not parse: " (ex-message e))))))

;; Detached signatures

(defn- stream-digest
  "The hash of the file at `path` as `sig` signs it: the bytes as they are
  for a binary signature, line endings as CR LF for a text signature."
  ^bytes [sig path]
  (let [md (MessageDigest/getInstance (:name (hash-algorithms (:hash sig))))
        buf (byte-array 65536)
        text? (= 1 (:type sig))]
    (with-open [^InputStream in (FileInputStream. (str path))]
      (loop [prev -1]
        (let [n (.read in buf)]
          (when (pos? n)
            (if-not text?
              (do (.update md buf 0 n) (recur prev))
              (recur (loop [i 0 start 0 prev prev]
                       (if (= i n)
                         (do (.update md buf (int start) (int (- n start))) prev)
                         (let [b (u8 buf i)]
                           (if (and (= b 10) (not= prev 13))
                             (do (.update md buf (int start) (int (- i start)))
                                 (.update md (byte 13))
                                 (recur (inc i) i b))
                             (recur (inc i) start b)))))))))))
    (finish md sig)))

(defn- signer-of
  "The key of `keys` that `sig` names as its issuer, nil when it names one
  the certificate does not hold, and every key when it names none."
  [keys sig]
  (let [{:keys [fingerprint key-id]} (issuers sig)]
    (cond
      fingerprint (filter #(= fingerprint (:fingerprint %)) keys)
      key-id (filter #(= key-id (:key-id %)) keys)
      :else keys)))

(defn- verdict
  "Nil when `sig` over the file at `path` is valid at `now` for one of
  `keys`, else why not; a valid one returns {:fingerprint :created}."
  [keys sig path now]
  (if-let [p (problem sig false)]
    {:reason p}
    (let [t (created sig)
          candidates (signer-of keys sig)]
      (cond
        (not (#{0 1} (:type sig))) {:reason (format "signature type 0x%02X is no signature of a document" (:type sig))}
        (> t (+ now max-skew-seconds)) {:reason "the signature was made in the future"}
        (some-> (expiry sig 3 t) (<= now)) {:reason "the signature has expired"}
        (empty? candidates) {:reason (str "made by key " (or (:fingerprint (issuers sig)) (:key-id (issuers sig)))
                                          ", which the pinned certificate does not hold")
                             :wrong-key true}
        :else
        (let [digest (stream-digest sig path)
              results (for [k candidates]
                        (cond
                          (not (math-valid? k sig digest)) {:reason (str "the signature does not match the data for key " (:fingerprint k))}
                          (:revoked? k) {:reason (str "key " (:fingerprint k) " is revoked")}
                          (not (:can-sign? k)) {:reason (str "key " (:fingerprint k) " may not sign: " (:reason k))}
                          (< t (:created k)) {:reason (str "the signature is older than key " (:fingerprint k))}
                          (some-> (:expires k) (<= t)) {:reason (str "key " (:fingerprint k) " had expired when the signature was made")}
                          :else {:valid {:fingerprint (:fingerprint k) :created t}}))]
          (or (first (filter :valid results)) (first results)))))))

(defn verify!
  "Throws unless the detached signature `sig-input` (armored or binary) is
  a valid signature over the file at `path` by a key of the certificate
  `key`, pinned by the fingerprint `pinned`, at the time `now` in seconds.
  Returns the signing key's fingerprint and when it signed. Failures carry
  :breto/problem :signature-invalid with every :reason, plus `context`."
  [key pinned sig-input path now context]
  (let [fail! (fn [message data]
                (throw (ex-info message (merge context {:breto/problem :signature-invalid :fingerprint (normalize-fingerprint pinned)} data))))
        keys (try (certificate key pinned)
                  (catch clojure.lang.ExceptionInfo e (fail! (str "the pinned OpenPGP key is unusable: " (ex-message e)) {:reasons [(ex-message e)]})))
        _ (when (> (if (string? sig-input) (count sig-input) (alength ^bytes sig-input)) max-signature-bytes)
            (fail! (str "the signature of " (:signed context) " is larger than " max-signature-bytes " bytes") {:reasons ["too large"]}))
        sigs (try (->> (read-packets sig-input "PGP SIGNATURE") (filter #(= 2 (:tag %))) (mapv #(signature (:body %))))
                  (catch clojure.lang.ExceptionInfo e (fail! (str "the signature of " (:signed context) " does not parse: " (ex-message e)) {:reasons [(ex-message e)]})))
        _ (when (empty? sigs) (fail! (str "the signature file of " (:signed context) " holds no signature") {:reasons ["no signature packet"]}))
        verdicts (mapv #(verdict keys % path now) sigs)]
    (or (some :valid verdicts)
        (fail! (str "the OpenPGP signature of " (:signed context) " does not verify: " (str/join "; " (distinct (map :reason verdicts))))
               {:reasons (vec (distinct (map :reason verdicts))) :wrong-key (boolean (some :wrong-key verdicts))}))))
