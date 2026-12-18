;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.http
  "Requests to registries, forges and download hosts, all through briko.http,
  which bounds each one by deadlines and a body limit. Lookups read their
  body into memory; downloads stream it to a file."
  (:require [breto.log :as log]
            [briko.http :as http]
            [briko.http.json :as hjson]
            [briko.text :as text]
            [clojure.string :as str])
  (:import (java.nio.charset StandardCharsets)))

(def max-body-bytes
  "The largest body a lookup reads, after decoding. The largest document breto
  fetched for a definition of the package registry on 2026-11-28 was the
  abbreviated npm document of renovate, 37695413 bytes; GitHub release
  listings reached 11055127 bytes (sigstore/cosign). The limit leaves room
  for those to grow while keeping a hostile server from filling memory.
  briko.http holds the received and the decoded bytes to it, so a small
  gzip body cannot expand without bound."
  (* 128 1024 1024))

(def ^:private lookup-options
  "The bounds of every lookup. Connecting takes milliseconds to the hosts
  breto talks to, so 10 s only cuts off a host that does not answer. Five
  minutes carry the largest body measured, 37.7 MB, at 1 Mbit/s even where
  the host does not compress it (gzipped it is 2.5 MB). Five redirects are as
  many as the client followed before, enough for a release download that
  redirects to another host. A host that sends nothing for 30 s, neither
  its headers nor the next bytes of the body, has stalled: a link at
  1 Mbit/s still moves several megabytes in that time, and the bound
  covers the wait for the headers, where a forge assembles a release
  listing, with room to spare over the seconds that takes. Lookups ask
  for gzip and deflate, which shrink a JSON document about fifteen times."
  {:connect-timeout-ms 10000
   :timeout-ms 300000
   :idle-timeout-ms 30000
   :max-bytes max-body-bytes
   :max-redirects 5
   :decompress? true})

(def ^:private unreachable
  "The refusals of briko.http that say the host was not reached in time, or
  stopped sending before the answer was complete."
  #{::http/connect-failed ::http/connect-timeout ::http/tls-failed ::http/timeout
    ::http/idle-timeout ::http/failed ::http/interrupted})

(def ^:private kept-headers
  "The headers a refusal keeps: those that name a wait, and the rest of
  GitHub's rate-limit headers, which tell a limit that is used up from a
  refusal for another reason."
  ["x-ratelimit-limit" "x-ratelimit-remaining" "x-ratelimit-used" "x-ratelimit-resource"
   "x-ratelimit-reset" "retry-after"])

(def ^:private refusal-body-bytes
  "The bytes of a refusal's body read for its excerpt. GitHub's refusals
  are a JSON object of a message and a documentation URL, a few hundred
  bytes."
  4096)

(defn body-excerpt
  "The start of a refusal's `body` as one printable line of at most 500
  columns, made safe by briko.text/excerpt, or nil for an empty body."
  [^bytes body]
  (when (and body (pos? (alength body)))
    (let [n (min (alength body) refusal-body-bytes)]
      (text/excerpt (String. body 0 (int n) StandardCharsets/UTF_8) {:max-columns 500}))))

(defn- now
  "The time in epoch seconds."
  []
  (quot (System/currentTimeMillis) 1000))

(defn rate-wait
  "Whole seconds a host asks for before its next request, read from one
  response's headers (name to first value) at `now` (epoch seconds) by
  briko.http.json/rate-wait-ms: its Retry-After, in seconds or as an HTTP
  date, or the time until its rate limit resets once no requests remain."
  [headers now]
  (let [ms (hjson/rate-wait-ms (update-vals headers vector) (* 1000 (long now)))]
    (quot (+ ms 999) 1000)))

(defonce ^:private not-before
  ;; host -> the epoch second from which it accepts requests again
  (atom {}))

(defn upstream-wait
  "Seconds until every host contacted so far accepts requests again."
  []
  (max 0 (- (reduce max 0 (vals @not-before)) (now))))

(defn rate-limited?
  "Whether failure data is a host refusing requests for now and naming a wait."
  [{:keys [status headers] :as data}]
  (and (= :http-status (:breto/problem data))
       (contains? #{403 429} status)
       (pos? (rate-wait headers (now)))))

(defn- note-wait!
  "Remembers the wait the host of `url` asks for in `headers`."
  [url headers]
  (let [t (now)]
    (swap! not-before assoc (.getHost (java.net.URI. url)) (+ t (rate-wait headers t)))))

(defn- ok!
  "`response` to a `method` request (GET unless named) for `url` once its
  wait is noted, or an :http-status problem unless its status is 2xx. The
  problem names the ::attempts `retrying` made when it made more than one."
  ([url response] (ok! "GET" url response))
  ([method url {:keys [status headers body] :as response}]
  (log/debug method url "->" status)
  (note-wait! url headers)
  (when-not (<= 200 status 299)
    (throw (ex-info (str method " " url " returned " status)
                    (cond-> {:breto/problem :http-status :url url :status status
                             :headers (select-keys headers kept-headers)}
                      (bytes? body) (assoc :body (body-excerpt body))
                      (< 1 (long (::attempts response 1))) (assoc :attempts (::attempts response))))))
  response))

(def max-attempts
  "How often a request whose failure is likely temporary is sent before
  breto gives up. On 2026-12-01 GitHub's release CDN answered requests from
  CI runners for hours with the non-standard status 618 now and then, while
  the same URLs answered 200 elsewhere. Three retries carry a request over
  such a blip without hiding an outage for long."
  4)

(def ^:private first-retry-seconds
  "The wait before the first retry, doubled before each further one, so all
  retries of a request wait 2 + 4 + 8 = 14 s unless the host asks for more."
  2)

(def ^:private longest-retry-wait
  "The longest Retry-After, in seconds, a failed request waits for before its
  next attempt. A host asking for longer is down for longer than a run should
  wait, so its answer stands as the failure."
  60)

(defn- server-error?
  "Whether `status` is an error of the server's own, which the next request
  may not meet. GitHub's CDN answers with statuses beyond 599 as well."
  [status]
  (>= (long status) 500))

(defn- temporary?
  "Whether the failure `data` of a request may pass when it is sent again: a
  host that stalled, or a download that broke off after the host started
  sending. A host that could not be reached at all is left alone, because
  that is how a machine without network fails, and retrying would only
  delay its answer. So is a request that ran into its deadline, which a
  retry would spend again, and one that was interrupted."
  [{:keys [received exception] :as data}]
  (and (= :network (:breto/problem data))
       (not (#{"timeout" "interrupted"} exception))
       (or (= "idle-timeout" exception)
           (pos? (long (or received 0))))))

(defn- retry-wait
  "Seconds to wait before attempt `n` + 1 after attempt `n` answered
  `headers`: the backoff for `n`, or the longer wait the headers name, or
  nil when they name a wait beyond `longest-retry-wait`."
  [n headers]
  (let [asked (if headers (rate-wait headers (now)) 0)
        backoff (* first-retry-seconds (bit-shift-left 1 (dec (long n))))]
    (when (<= asked longest-retry-wait)
      (max backoff asked))))

(defn- sleep-seconds!
  "Waits `seconds`."
  [seconds]
  (Thread/sleep (* 1000 (long seconds))))

(defn- retrying
  "The response of `attempt`, a function of no arguments sending one
  `method` request for `url`, sent again with `sleep!` (seconds) between the
  attempts while its status is a server error or its failure is
  `temporary?`, at most `max-attempts` times in all. The response carries
  the ::attempts made; a failure rethrown after more than one attempt names
  them as :attempts."
  [method url sleep! attempt]
  (loop [n 1]
    (let [[response failure] (try [(attempt) nil]
                                  (catch clojure.lang.ExceptionInfo e [nil e]))
          wait (when (< n (long max-attempts))
                 (cond
                   failure (when (temporary? (ex-data failure)) (retry-wait n nil))
                   (server-error? (:status response)) (retry-wait n (:headers response))))]
      (if wait
        (do (log/debug method url (if failure (ex-message failure) (str "-> " (:status response)))
                       "; attempt" (inc n) "of" max-attempts "in" wait "s")
            (sleep! wait)
            (recur (inc n)))
        (cond
          (nil? failure) (assoc response ::attempts n)
          (= 1 n) (throw failure)
          :else (throw (ex-info (ex-message failure) (assoc (ex-data failure) :attempts n)
                                (ex-cause failure))))))))

(defn- retry-options
  "`opts` split into the options for briko.http and the sleep! between
  attempts, which tests pass as ::sleep! to skip the waits."
  [opts]
  [(dissoc opts ::sleep!) (or (::sleep! opts) sleep-seconds!)])

(defn- refused!
  "Rethrows the briko.http refusal `e` of a `method` request for `url` as a
  breto problem: :network when the host was not reached in time, else
  :http-refused naming the rule the request or its answer broke."
  [method url e]
  (let [{:keys [type limit]} (ex-data e)
        reason (name type)]
    (log/debug method url "refused:" reason)
    (throw (ex-info (str method " " url " failed: " (ex-message e))
                    (cond-> {:breto/problem (if (unreachable type) :network :http-refused)
                             :url url :exception reason}
                      limit (assoc :limit limit))
                    e))))

(defn- with-name
  "`headers` naming the client as breto, unless the caller names it already."
  [headers]
  (cond-> (or headers {})
    (not-any? #(= "user-agent" (str/lower-case (name %))) (keys headers)) (assoc "User-Agent" "breto")))

(defn- lookup
  "The answer to a `method` request for `url` with `headers` under `opts`,
  each header reduced to its first value, as breto's bookkeeping reads
  them. A body sent gzip- or deflate-encoded arrives decoded."
  [method url headers opts]
  (let [response (try
                   (http/request method url (assoc opts :headers (with-name headers)))
                   (catch clojure.lang.ExceptionInfo e
                     (if (http/refusal? e)
                       (refused! (str/upper-case (name method)) url e)
                       (throw e))))]
    (update response :headers update-vals first)))

(defn exists?
  "Whether `url` answers a HEAD request with success, after redirects and
  after the retries `retrying` makes for a server error. Only 404 and 410
  say the asset is absent; any other failure is the :http-status problem
  of `ok!`, so its status and rate-limit headers reach the caller. `opts` go
  to briko.http over the bounds of a lookup: a :transport, or a bound a
  caller narrows."
  ([url] (exists? url nil))
  ([url opts]
   (let [[opts sleep!] (retry-options opts)
         response (retrying "HEAD" url sleep! #(lookup :head url {} (merge lookup-options opts)))]
     (if (#{404 410} (:status response))
       (do (log/debug "HEAD" url "->" (:status response))
           (note-wait! url (:headers response))
           false)
       (do (ok! "HEAD" url response) true)))))

(defn get-text
  "The body of a successful GET of `url` with `headers`, as UTF-8 text,
  retried as `retrying` says when the first attempts fail. `opts` go to
  briko.http over the bounds of a lookup, as in `exists?`."
  ([url headers] (get-text url headers nil))
  ([url headers opts]
   (let [[opts sleep!] (retry-options opts)]
     (String. ^bytes (:body (ok! url (retrying "GET" url sleep! #(lookup :get url headers (merge lookup-options opts)))))
              StandardCharsets/UTF_8))))

(def max-download-bytes
  "The largest release asset a download writes. The largest asset of a
  sample of 25 definitions of the package registry on 2026-11-28 was the
  IntelliJ IDEA archive, 1664140391 bytes, followed by ollama's at
  1649689331; the limit leaves five times that, so it only stops a server
  that sends without end."
  (* 8 1024 1024 1024))

(def ^:private download-options
  "The bounds of every download. Four hours carry the largest asset
  measured, 1.66 GB, at about 1 Mbit/s, the slowest link the lookups are
  sized for as well; a download had no deadline before, and a shorter one
  would cut off a slow but working link. A stalled connection is cut off
  much sooner, once neither headers nor body bytes arrive for 60 s. That
  is twice the bound of a lookup, because a CDN may pause a large file
  while it fetches the object from its origin, and a lossy link can back off
  its retransmissions for tens of seconds before it recovers; a moving
  transfer, however slow, never comes near it. The body goes to a staged file
  beside the target and replaces it only once complete. It is not forced
  to disk, because the file is verified and unpacked right after and a
  crash before that leaves nothing installed. A download asks for the file
  unencoded, since the checksum covers the decoded file; a server that
  gzips or deflates every answer anyway has it decoded as it streams, with
  the limit on the decoded bytes."
  {:connect-timeout-ms 10000
   :timeout-ms (* 4 60 60 1000)
   :idle-timeout-ms 60000
   :max-bytes max-download-bytes
   :max-redirects 5
   :decompress? true})

(defn- download-refused!
  "Rethrows the briko.http refusal `e` of a download as a breto problem, as
  `refused!` does for lookups. A connection that broke off or stalled after
  some bytes arrived carries what was `received` and `expected`, and a file
  that could not be written is a :filesystem problem."
  [url dest e [received expected]]
  (let [{:keys [type reason limit]} (ex-data e)]
    (cond
      (= ::http/file-failed type)
      (throw (ex-info (str "GET " url " could not be written to " dest)
                      {:breto/problem :filesystem :url url :path (str dest)
                       :exception (if reason (name reason) "file-failed")}
                      e))

      (and (unreachable type) (pos? (long received)))
      (throw (ex-info (str "GET " url " broke off after " received " bytes: " (ex-message e))
                      (cond-> {:breto/problem :network :url url :exception (name type) :received received}
                        expected (assoc :expected expected)
                        limit (assoc :limit limit))
                      e))

      :else (refused! "GET" url e))))

(defn download!
  "Saves `url` to `dest`, calling `on-bytes` with the bytes written so far and
  the expected total, when the server states one. `dest` is replaced only by
  a complete body of a 2xx answer: a body shorter than its stated length,
  over `max-download-bytes`, stalled or past the deadline leaves `dest` as
  it was, so an unverified install never keeps a truncated file. A server
  error, a stall or a body that broke off is retried as `retrying` says;
  each attempt stages its own file. `opts` go to briko.http over the bounds
  of a download: a :transport, or a bound a caller narrows."
  ([url dest] (download! url dest nil nil))
  ([url dest on-bytes] (download! url dest on-bytes nil))
  ([url dest on-bytes opts]
   (let [[opts sleep!] (retry-options opts)
         attempt (fn []
                   (let [progress (volatile! [0 nil])
                         track (fn [done size]
                                 (vreset! progress [done size])
                                 (when on-bytes (on-bytes done size)))]
                     (try
                       (-> (http/request :get url (assoc (merge download-options opts)
                                                         :headers {"User-Agent" "breto" "Accept-Encoding" "identity"}
                                                         :as {:file (str dest) :fsync? false :on-progress track}))
                           (update :headers update-vals first))
                       (catch clojure.lang.ExceptionInfo e
                         (if (http/refusal? e)
                           (download-refused! url dest e @progress)
                           (throw e))))))]
     (ok! url (retrying "GET" url sleep! attempt))
     nil)))

(defn client
  "The network operations the installer needs, each passing `opts` to
  briko.http: nil for the real network, or {:transport t} to answer from
  another `briko.http/Transport`, such as briko.http.fake in tests."
  [opts]
  {:get-text (fn [url headers] (get-text url headers opts))
   :download! (fn
                ([url dest] (download! url dest nil opts))
                ([url dest on-bytes] (download! url dest on-bytes opts)))
   :exists? (fn [url] (exists? url opts))
   :upstream-wait upstream-wait})

(def io
  "The network operations the installer needs, on the real network."
  (client nil))
