;; SPDX-FileCopyrightText: The breto Authors
;; SPDX-License-Identifier: 0BSD

(ns breto.http-test
  (:require [babashka.fs :as fs]
            [breto.diagnose :as diagnose]
            [breto.http :as http]
            [briko.http :as bhttp]
            [briko.http.fake :as fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [org.httpkit.server :as httpkit]))

(deftest exhausted-limits-wait-until-the-reset
  (is (= 600 (http/rate-wait {"x-ratelimit-remaining" "0" "x-ratelimit-reset" "1600"} 1000))))

(deftest remaining-requests-need-no-wait
  (is (= 0 (http/rate-wait {"x-ratelimit-remaining" "12" "x-ratelimit-reset" "1600"} 1000)))
  (is (= 0 (http/rate-wait {} 1000))))

(deftest retry-after-is-honoured
  (is (= 90 (http/rate-wait {"retry-after" "90"} 1000)))
  (is (= 600 (http/rate-wait {"retry-after" "90" "x-ratelimit-remaining" "0" "x-ratelimit-reset" "1600"} 1000))))

(deftest resets-in-the-past-need-no-wait
  (is (= 0 (http/rate-wait {"x-ratelimit-remaining" "0" "x-ratelimit-reset" "900"} 1000))))

(deftest http-dates-in-retry-after-are-honoured
  (let [at (.getEpochSecond (java.time.Instant/parse "2026-10-28T07:28:00Z"))]
    (is (= 90 (http/rate-wait {"retry-after" "Wed, 28 Oct 2026 07:28:00 GMT"} (- at 90))))
    (is (= 0 (http/rate-wait {"retry-after" "Wed, 28 Oct 2026 07:28:00 GMT"} (+ at 90))))))

(deftest fractions-in-retry-after-are-ignored
  (is (= 0 (http/rate-wait {"retry-after" "0.5"} 1000))))

(deftest only-refusals-naming-a-wait-count-as-rate-limited
  (is (http/rate-limited? {:breto/problem :http-status :status 429 :headers {"retry-after" "5"}}))
  (is (not (http/rate-limited? {:breto/problem :http-status :status 403 :headers {}})))
  (is (not (http/rate-limited? {:breto/problem :http-status :status 404 :headers {"retry-after" "5"}}))))

(defn- gzipped [^bytes plain]
  (let [out (java.io.ByteArrayOutputStream.)]
    (with-open [gz (java.util.zip.GZIPOutputStream. out)] (.write gz plain))
    (.toByteArray out)))

(defn- serving
  "Calls `f` with the URL of a local server answering every request with
  `plain`, gzip-encoded whenever `gzip?` holds for the request, and stating
  the length of the bytes it sends."
  [plain gzip? f]
  (let [server (httpkit/run-server
                (fn [req]
                  (let [body (if (gzip? req) (gzipped plain) plain)]
                    {:status 200
                     :headers (cond-> {"Content-Length" (str (count body))}
                                (gzip? req) (assoc "Content-Encoding" "gzip"))
                     :body (java.io.ByteArrayInputStream. body)}))
                {:port 0 :legacy-return-value? false})]
    (try
      (f (str "http://127.0.0.1:" (httpkit/server-port server) "/file"))
      (finally (httpkit/server-stop! server)))))

(deftest downloads-are-the-bytes-the-server-holds-whatever-encoding-it-offers
  (let [plain (.getBytes (apply str (repeat 60000 "a")))
        dest (str (fs/create-temp-file))]
    (try
      (doseq [[what gzip? total] [["a server gzipping on request" #(re-find #"gzip" (str (get-in % [:headers "accept-encoding"]))) 60000]
                                  ["a server gzipping every response" (constantly true) nil]]]
        (serving plain gzip?
                 (fn [url]
                   (let [seen (atom nil)]
                     (http/download! url dest #(reset! seen [%1 %2]))
                     (is (= (seq plain) (seq (fs/read-all-bytes dest))) what)
                     (is (= [60000 total] @seen) what)))))
      (finally (fs/delete-if-exists dest)))))

(defn- with-servers
  "Calls `f` with the base URLs of local servers, one for each handler, so a
  redirect from one to another leaves the origin it started at."
  [handlers f]
  (let [servers (mapv #(httpkit/run-server % {:port 0 :legacy-return-value? false}) handlers)]
    (try
      (apply f (map #(str "http://127.0.0.1:" (httpkit/server-port %)) servers))
      (finally (run! httpkit/server-stop! servers)))))

(defn- recording
  "A handler that records each request's uri and headers in `seen` and
  answers with what `respond` returns for the request."
  [seen respond]
  (fn [req]
    (swap! seen conj (select-keys req [:uri :request-method :headers]))
    (respond req)))

(defn- problem-of
  "The data of the problem `f` throws, or nil when it throws none."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(def ^:private no-wait
  "Options that skip the waits between the attempts of a request."
  {::http/sleep! (fn [_])})

(def ^:private asset-url "https://downloads.test/asset.tar.gz")

(def ^:private document-url "https://api.test/v")

(defn- answering
  "A fake transport answering every GET and HEAD with `response`."
  [response]
  (fake/transport [[(constantly true) response]]))

(defn- gzipped-zeros
  "The gzip encoding of `n` zero bytes, streamed so a large `n` needs no
  buffer of that size."
  ^bytes [n]
  (let [out (java.io.ByteArrayOutputStream.)
        chunk (byte-array 65536)]
    (with-open [gz (java.util.zip.GZIPOutputStream. out)]
      (loop [left (long n)]
        (when (pos? left)
          (.write gz chunk 0 (int (min left (alength chunk))))
          (recur (- left (alength chunk))))))
    (.toByteArray out)))

(defn- trickling-body
  "A fake body that sends `n` bytes of the letter a, one every `gap-ms`."
  [n gap-ms]
  (fn []
    (let [left (atom n)]
      (proxy [java.io.InputStream] []
        (read
          ([] (if (pos? @left) (do (Thread/sleep (long gap-ms)) (swap! left dec) 97) -1))
          ([bs] (.read ^java.io.InputStream this bs 0 (alength ^bytes bs)))
          ([bs off len] (if (pos? @left)
                          (do (Thread/sleep (long gap-ms)) (swap! left dec) (aset-byte bs off 97) 1)
                          -1)))))))

(def ^:private bearer
  ;; built at run time, so the source holds no token-shaped literal
  (str "Bearer " (apply str (repeat 8 "t"))))

(deftest text-is-the-body-of-a-successful-answer-to-the-headers-sent
  (let [seen (atom [])]
    (with-servers [(recording seen (fn [_] {:status 200 :body "größe 1.2.3"}))]
      (fn [a]
        (is (= "größe 1.2.3" (http/get-text (str a "/v") {"Accept" "application/json"})))
        (is (= "application/json" (get-in (first @seen) [:headers "accept"])))))))

(deftest a-status-outside-2xx-is-an-http-status-problem-with-its-rate-headers
  (with-servers [(fn [_] {:status 429 :headers {"Retry-After" "7" "X-Other" "x"} :body "slow down"})]
    (fn [a]
      (let [data (problem-of #(http/get-text (str a "/v") {}))]
        (is (= :http-status (:breto/problem data)))
        (is (= 429 (:status data)))
        (is (= {"retry-after" "7"} (:headers data)))
        (is (= "slow down" (:body data)))
        (is (http/rate-limited? data))
        (is (<= 6 (http/upstream-wait) 7))))))

(deftest a-refusal-keeps-githubs-rate-headers-and-a-printable-excerpt-of-its-body
  (with-servers [(fn [_] {:status 403
                          :headers {"X-RateLimit-Limit" "5000" "X-RateLimit-Remaining" "4989"
                                    "X-RateLimit-Used" "11" "X-RateLimit-Resource" "core"
                                    "X-RateLimit-Reset" "1796114754" "X-GitHub-Request-Id" "C422"}
                          :body (str "{\"message\":\"refused\u001b[31m\nby policy\"}" (apply str (repeat 10000 "x")))})]
    (fn [a]
      (let [data (problem-of #(http/get-text (str a "/v") {}))]
        (is (= {"x-ratelimit-limit" "5000" "x-ratelimit-remaining" "4989" "x-ratelimit-used" "11"
                "x-ratelimit-resource" "core" "x-ratelimit-reset" "1796114754"}
               (:headers data)))
        (is (str/starts-with? (:body data) "{\"message\":\"refused"))
        (is (not (re-find #"[\x00-\x1f]" (:body data))))
        (is (<= (count (:body data)) 500))
        (is (not (http/rate-limited? data)))))))

(deftest an-empty-refusal-body-has-no-excerpt
  (is (nil? (http/body-excerpt (byte-array 0))))
  (is (nil? (http/body-excerpt nil))))

(deftest redirects-are-followed-and-keep-the-token-only-on-their-origin
  (let [seen (atom [])]
    (with-servers [(recording seen (fn [_] {:status 200 :body "far"}))]
      (fn [far]
        (with-servers [(recording seen (fn [{:keys [uri]}]
                                         (case uri
                                           "/same" {:status 302 :headers {"Location" "/final"}}
                                           "/final" {:status 200 :body "here"}
                                           "/cross" {:status 302 :headers {"Location" (str far "/asset")}}
                                           {:status 404})))]
          (fn [a]
            (is (= "here" (http/get-text (str a "/same") {"Authorization" bearer})))
            (is (= "far" (http/get-text (str a "/cross") {"Authorization" bearer})))
            (let [by-uri (group-by :uri @seen)]
              (is (= bearer (get-in (first (by-uri "/final")) [:headers "authorization"]))
                  "the origin the request started at keeps the token")
              (is (nil? (get-in (first (by-uri "/asset")) [:headers "authorization"]))
                  "another origin never receives it"))))))))

(deftest endless-redirects-fail
  (with-servers [(fn [_] {:status 302 :headers {"Location" "/loop"}})]
    (fn [a]
      (is (thrown? clojure.lang.ExceptionInfo (http/get-text (str a "/loop") {}))))))

(deftest existence-follows-redirects-to-another-host
  (with-servers [(fn [{:keys [uri]}] (if (= "/asset" uri) {:status 200 :body "x"} {:status 404}))]
    (fn [far]
      (with-servers [(fn [{:keys [uri]}]
                       (case uri
                         "/download" {:status 302 :headers {"Location" (str far "/asset")}}
                         "/gone" {:status 302 :headers {"Location" (str far "/missing")}}
                         {:status 404}))]
        (fn [a]
          (is (true? (http/exists? (str a "/download"))))
          (is (false? (http/exists? (str a "/gone"))))
          (is (false? (http/exists? (str a "/nothing")))))))))

(deftest gzipped-text-arrives-decoded
  (let [plain (.getBytes "{\"tag_name\":\"v1\"}" "UTF-8")]
    (serving plain #(re-find #"gzip" (str (get-in % [:headers "accept-encoding"])))
             (fn [url] (is (= "{\"tag_name\":\"v1\"}" (http/get-text url {})))))))

(deftest a-closed-port-is-a-network-problem
  (let [port (with-open [s (java.net.ServerSocket. 0)] (.getLocalPort s))
        url (str "http://127.0.0.1:" port "/v")]
    (is (= :network (:breto/problem (problem-of #(http/get-text url {})))))
    (is (= :network (:breto/problem (problem-of #(http/exists? url)))))))

(defn- with-raw-server
  "Calls `f` with the base URL of a local server that answers every request
  by calling `respond` with the request's first line and the output stream
  of its connection, for answers no HTTP server library would send."
  [respond f]
  (let [server (java.net.ServerSocket. 0 50 (java.net.InetAddress/getByName "127.0.0.1"))
        worker (future
                 (loop []
                   (when-let [socket (try (.accept server) (catch java.io.IOException _ nil))]
                     (future
                       (with-open [socket socket]
                         (let [in (java.io.BufferedReader. (java.io.InputStreamReader. (.getInputStream socket) "ISO-8859-1"))
                               line (.readLine in)]
                           (loop [] (when (seq (.readLine in)) (recur)))
                           (try (respond line (.getOutputStream socket)) (catch java.io.IOException _ nil)))))
                     (recur))))]
    (try
      (f (str "http://127.0.0.1:" (.getLocalPort server)))
      (finally (.close server) (future-cancel worker)))))

(defn- write-ascii [^java.io.OutputStream out ^String s]
  (.write out (.getBytes s "ISO-8859-1"))
  (.flush out))

(deftest existence-ignores-the-length-a-head-answer-states
  (with-raw-server (fn [_ out] (write-ascii out "HTTP/1.1 200 OK\r\nContent-Length: 734003200\r\nConnection: close\r\n\r\n"))
    (fn [a] (is (true? (http/exists? (str a "/big.tar.gz")))))))

(deftest lookups-name-breto-and-ask-for-gzip-and-deflate
  (let [seen (atom [])]
    (with-servers [(recording seen (fn [_] {:status 200 :body "ok"}))]
      (fn [a]
        (http/get-text (str a "/v") {})
        (is (= "breto" (get-in (first @seen) [:headers "user-agent"])))
        (is (= "gzip, deflate" (get-in (first @seen) [:headers "accept-encoding"])))))))

(deftest endless-redirects-stop-after-five
  (let [seen (atom [])]
    (with-servers [(recording seen (fn [_] {:status 302 :headers {"Location" "/loop"}}))]
      (fn [a]
        (let [data (problem-of #(http/get-text (str a "/loop") {}))]
          (is (= :http-refused (:breto/problem data)))
          (is (= "too-many-redirects" (:exception data)))
          (is (= 6 (count @seen))))))))

(deftest plain-http-to-another-host-is-refused-before-connecting
  (doseq [f [#(http/get-text "http://breto.invalid/v" {}) #(http/exists? "http://breto.invalid/v")]]
    (let [data (problem-of f)]
      (is (= :http-refused (:breto/problem data)))
      (is (= "insecure-url" (:exception data))))))

(deftest a-closed-port-names-the-failed-connection
  (let [port (with-open [s (java.net.ServerSocket. 0)] (.getLocalPort s))]
    (is (= "connect-failed" (:exception (problem-of #(http/get-text (str "http://127.0.0.1:" port "/v") {})))))))

(deftest bodies-beyond-the-limit-are-refused
  (doseq [[what response] [["a stated length" {:headers {"content-length" (str (inc http/max-body-bytes))}
                                               :body (fake/sized-body 0)}]
                           ["a body without a length" {:body (fake/sized-body (inc http/max-body-bytes))}]]]
    (let [data (problem-of #(http/get-text document-url {} {:transport (answering response)}))]
      (is (= :http-refused (:breto/problem data)) what)
      (is (= "too-large" (:exception data)) what)
      (is (= http/max-body-bytes (:limit data)) what)))
  (is (= http/max-body-bytes
         (count (http/get-text document-url {} {:transport (answering {:body (fake/sized-body http/max-body-bytes)})})))
      "a body at the limit is read whole"))

(deftest gzip-bodies-are-held-to-the-limit-once-decoded
  (let [over (answering {:headers {"content-encoding" "gzip"} :body (gzipped-zeros (inc http/max-body-bytes))})
        data (problem-of #(http/get-text document-url {} {:transport over}))]
    (is (= :http-refused (:breto/problem data)))
    (is (= "too-large" (:exception data)))
    (is (= http/max-body-bytes (:limit data))))
  (is (= 5000 (count (http/get-text document-url {}
                                    {:transport (answering {:headers {"content-encoding" "gzip"}
                                                            :body (gzipped-zeros 5000)})})))))

(deftest encodings-breto-did-not-ask-for-are-refused
  (with-servers [(fn [{:keys [uri]}]
                   {:status 200
                    :headers {"Content-Encoding" (if (= "/br" uri) "br" "gzip")}
                    :body "not compressed"})]
    (fn [a]
      (is (= "bad-encoding" (:exception (problem-of #(http/get-text (str a "/br") {})))))
      (is (= "bad-encoding" (:exception (problem-of #(http/get-text (str a "/gz") {}))))))))

(deftest deflated-text-arrives-decoded
  (let [plain (.getBytes "{\"tag_name\":\"v1\"}" "UTF-8")
        deflated (let [out (java.io.ByteArrayOutputStream.)]
                   (with-open [d (java.util.zip.DeflaterOutputStream. out)] (.write d plain))
                   (.toByteArray out))]
    (is (= "{\"tag_name\":\"v1\"}"
           (http/get-text document-url {} {:transport (answering {:headers {"content-encoding" "deflate"} :body deflated})})))))

(deftest a-body-cut-off-at-the-deadline-is-a-network-problem
  (let [data (problem-of #(http/get-text document-url {} {:transport (answering {:body (fake/partial-body "ab" ::bhttp/timeout)})}))]
    (is (= :network (:breto/problem data)))
    (is (= "timeout" (:exception data))))
  (is (= "aaaa" (http/get-text document-url {} {:transport (answering {:body "aaaa"})}))
      "a prompt body arrives within the same deadline"))

(deftest refusals-are-explained
  (doseq [reason ["insecure-url" "too-large" "too-many-redirects" "redirect-refused" "content-encoding"]]
    (let [{:keys [summary advice]} (diagnose/diagnose (ex-info "x" {:breto/problem :http-refused :url "https://x/y"
                                                                    :exception reason :limit 1})
                                                      {})]
      (is (string? summary) reason)
      (is (seq advice) reason)
      (is (not (re-find #"no explanation" summary)) reason))))

(deftest downloads-follow-a-redirect-to-another-host-without-sending-a-token
  (let [seen (atom [])
        dest (str (fs/create-temp-file))]
    (try
      (with-servers [(recording seen (fn [_] {:status 200 :body "asset bytes"}))]
        (fn [far]
          (with-servers [(recording seen (fn [_] {:status 302 :headers {"Location" (str far "/asset")}}))]
            (fn [a]
              (http/download! (str a "/releases/download/v1/tool.tar.gz") dest)
              (is (= "asset bytes" (slurp dest)))
              (is (= ["/releases/download/v1/tool.tar.gz" "/asset"] (map :uri @seen)))
              (is (every? #(nil? (get-in % [:headers "authorization"])) @seen)
                  "neither the forge nor the asset host receives a token")
              (is (every? #(= "identity" (get-in % [:headers "accept-encoding"])) @seen))))))
      (finally (fs/delete-if-exists dest)))))

(deftest a-download-answered-outside-2xx-is-an-http-status-problem-and-writes-nothing
  (let [dest (str (fs/path (fs/create-temp-dir) "asset.tar.gz"))]
    (with-servers [(fn [_] {:status 404 :body "not here"})]
      (fn [a]
        (let [data (problem-of #(http/download! (str a "/asset") dest))]
          (is (= :http-status (:breto/problem data)))
          (is (= 404 (:status data)))
          (is (not (fs/exists? dest))))))))

(deftest a-download-cut-short-of-its-stated-length-is-a-broken-off-network-problem
  (let [dest (str (fs/path (fs/create-temp-dir) "asset.tar.gz"))]
    (with-raw-server (fn [_ out]
                       (write-ascii out "HTTP/1.1 200 OK\r\nContent-Length: 10\r\nConnection: close\r\n\r\nabcd"))
      (fn [a]
        (let [data (problem-of #(http/download! (str a "/asset") dest nil no-wait))]
          (is (= :network (:breto/problem data)))
          (is (= 4 (:received data)))
          (is (= 10 (:expected data)))
          (is (re-find #"broke off after 4 of 10 bytes"
                       (:summary (diagnose/diagnose (ex-info "x" data) {})))))))))

(deftest a-download-from-a-closed-port-is-a-network-problem
  (let [port (with-open [s (java.net.ServerSocket. 0)] (.getLocalPort s))
        dest (str (fs/path (fs/create-temp-dir) "asset.tar.gz"))
        data (problem-of #(http/download! (str "http://127.0.0.1:" port "/asset") dest))]
    (is (= :network (:breto/problem data)))
    (is (nil? (:received data)) "nothing arrived, so the host was not reached")))

(defn- target-holding
  "A file in a new directory holding `content`, standing for an earlier
  download a failed one must leave alone."
  [content]
  (let [dest (str (fs/path (fs/create-temp-dir) "asset.tar.gz"))]
    (spit dest content)
    dest))

(deftest a-download-over-the-limit-is-refused-and-leaves-the-target-as-it-was
  (let [dest (target-holding "earlier")]
    (testing "a stated length over breto's limit"
      (let [t (answering {:headers {"content-length" (str (inc http/max-download-bytes))} :body (fake/sized-body 0)})
            data (problem-of #(http/download! asset-url dest nil {:transport t}))]
        (is (= :http-refused (:breto/problem data)))
        (is (= "too-large" (:exception data)))
        (is (= http/max-download-bytes (:limit data)))
        (is (= "earlier" (slurp dest)))))
    (testing "a body without a length, against a limit the caller narrows"
      (let [t (answering {:body (fake/sized-body 5000)})
            data (problem-of #(http/download! asset-url dest nil {:transport t :max-bytes 4096}))]
        (is (= "too-large" (:exception data)))
        (is (= 4096 (:limit data)))
        (is (= "earlier" (slurp dest)))
        (http/download! asset-url dest nil {:transport t :max-bytes 5000})
        (is (= 5000 (fs/size dest)) "a body at the limit is written whole")))))

(deftest a-download-cut-short-leaves-the-target-as-it-was
  (let [dest (target-holding "earlier")]
    (with-raw-server (fn [_ out]
                       (write-ascii out "HTTP/1.1 200 OK\r\nContent-Length: 10\r\nConnection: close\r\n\r\nabcd"))
      (fn [a]
        (is (= :network (:breto/problem (problem-of #(http/download! (str a "/asset") dest nil no-wait)))))
        (is (= "earlier" (slurp dest)))
        (is (= ["asset.tar.gz"] (map (comp str fs/file-name) (fs/list-dir (fs/parent dest))))
            "no staged file is left beside the target")))))

(deftest a-download-cut-off-at-the-deadline-leaves-the-target-as-it-was
  (let [dest (target-holding "earlier")
        t (answering {:headers {"content-length" "4"} :body (fake/partial-body "ab" ::bhttp/timeout)})
        data (problem-of #(http/download! asset-url dest nil {:transport t}))]
    (is (= :network (:breto/problem data)))
    (is (= "timeout" (:exception data)))
    (is (= 2 (:received data)))
    (is (= "earlier" (slurp dest)))))

(defn- with-stalling-server
  "Calls `f` with the base URL of a local server that answers with the
  headers of a 10-byte body and `sent` bytes of it, then holds the
  connection open without sending more until `f` returns."
  [sent f]
  (let [release (promise)]
    (try
      (with-raw-server (fn [_ out]
                         (write-ascii out (str "HTTP/1.1 200 OK\r\nContent-Length: 10\r\nConnection: close\r\n\r\n" sent))
                         (deref release 30000 nil))
        f)
      (finally (deliver release true)))))

(defn- with-trickling-server
  "Calls `f` with the base URL of a local server that sends a body of `n`
  bytes one at a time, `gap-ms` apart."
  [n gap-ms f]
  (with-raw-server (fn [_ out]
                     (write-ascii out (str "HTTP/1.1 200 OK\r\nContent-Length: " n "\r\nConnection: close\r\n\r\n"))
                     (dotimes [_ n] (Thread/sleep (long gap-ms)) (write-ascii out "a")))
    f))

(defn- staged-files [dest]
  (remove #{(str (fs/file-name dest))} (map (comp str fs/file-name) (fs/list-dir (fs/parent dest)))))

(deftest a-download-stalled-mid-body-past-its-deadline-is-a-broken-off-network-problem
  (let [dest (target-holding "earlier")
        t (answering {:headers {"content-length" "10"} :body (fake/stalled-body "ab")})
        data (problem-of #(http/download! asset-url dest nil {:transport t :timeout-ms 800}))]
    (is (= :network (:breto/problem data)))
    (is (= "timeout" (:exception data)))
    (is (= 2 (:received data)))
    (is (= "earlier" (slurp dest)))
    (is (empty? (staged-files dest)) "no staged file is left beside the target")))

(deftest a-lookup-stalled-mid-body-past-its-deadline-is-a-network-problem
  (let [t (answering {:headers {"content-length" "10"} :body (fake/stalled-body "ab")})
        data (problem-of #(http/get-text document-url {} {:transport t :timeout-ms 800}))]
    (is (= :network (:breto/problem data)))
    (is (= "timeout" (:exception data)))))

(deftest a-download-trickling-within-its-bounds-arrives-whole
  (let [dest (target-holding "earlier")]
    (with-trickling-server 6 100
      (fn [a]
        (http/download! (str a "/asset") dest)
        (is (= "aaaaaa" (slurp dest)))))))

(deftest a-lookup-trickling-within-its-bounds-arrives-whole
  (with-trickling-server 6 100
    (fn [a] (is (= "aaaaaa" (http/get-text (str a "/v") {}))))))

(deftest downloads-keep-a-four-hour-deadline-and-their-other-bounds
  (is (= {:connect-timeout-ms 10000 :timeout-ms (* 4 60 60 1000)
          :max-bytes http/max-download-bytes :max-redirects 5}
         (select-keys @#'http/download-options [:connect-timeout-ms :timeout-ms :max-bytes :max-redirects])))
  (is (= {:connect-timeout-ms 10000 :timeout-ms 300000 :max-bytes http/max-body-bytes :max-redirects 5}
         (select-keys @#'http/lookup-options [:connect-timeout-ms :timeout-ms :max-bytes :max-redirects]))))

(deftest stalled-transfers-are-cut-off-within-a-minute
  (is (= 60000 (:idle-timeout-ms @#'http/download-options)))
  (is (= 30000 (:idle-timeout-ms @#'http/lookup-options))))

(defn- idle-bound
  "Options with an idle bound of `ms`, a deadline long enough that a test
  reaching it fails instead of passing late, and the transport `t`."
  [t ms]
  {:transport t :idle-timeout-ms ms :timeout-ms 10000})

(deftest a-download-stalled-mid-body-is-refused-as-stalled-and-leaves-the-target-as-it-was
  (let [dest (target-holding "earlier")
        t (answering {:headers {"content-length" "10"} :body (fake/partial-body "ab" ::bhttp/idle-timeout)})
        data (problem-of #(http/download! asset-url dest nil (assoc no-wait :transport t)))]
    (is (= :network (:breto/problem data)))
    (is (= "idle-timeout" (:exception data)))
    (is (= 60000 (:limit data)) "breto's own idle bound")
    (is (= 2 (:received data)))
    (is (= 10 (:expected data)))
    (is (= "earlier" (slurp dest)))
    (is (empty? (staged-files dest)) "no staged file is left beside the target")
    (is (re-find #"sent nothing for 60 s after 2 of 10 bytes"
                 (:summary (diagnose/diagnose (ex-info "x" data) {}))))))

(deftest a-download-whose-server-sends-no-headers-is-refused-as-stalled
  (let [dest (target-holding "earlier")
        data (problem-of #(http/download! asset-url dest nil (assoc no-wait :transport (answering (fake/timed-out)))))]
    (is (= :network (:breto/problem data)))
    (is (= "idle-timeout" (:exception data)) "the idle bound is shorter than the deadline")
    (is (nil? (:received data)))
    (is (= "earlier" (slurp dest)))
    (is (re-find #"^The server sent nothing for 60 s, so"
                 (:summary (diagnose/diagnose (ex-info "x" data) {}))))))

(deftest a-download-trickling-under-the-idle-bound-arrives-whole
  (let [dest (target-holding "earlier")]
    (http/download! asset-url dest nil (idle-bound (answering {:body (trickling-body 8 100)}) 400))
    (is (= "aaaaaaaa" (slurp dest)) "800 ms in all, more than the idle bound, in gaps below it")))

(deftest a-lookup-stalled-mid-body-is-refused-as-stalled
  (let [t (answering {:headers {"content-length" "10"} :body (fake/partial-body "ab" ::bhttp/idle-timeout)})
        data (problem-of #(http/get-text document-url {} (assoc no-wait :transport t)))]
    (is (= :network (:breto/problem data)))
    (is (= "idle-timeout" (:exception data)))
    (is (= 30000 (:limit data)) "breto's own idle bound")))

(deftest a-lookup-whose-server-sends-no-headers-is-refused-as-stalled
  (let [data (problem-of #(http/get-text document-url {} (assoc no-wait :transport (answering (fake/timed-out)))))]
    (is (= "idle-timeout" (:exception data)))
    (is (= 30000 (:limit data)))))

(deftest a-lookup-trickling-under-the-idle-bound-arrives-whole
  (is (= "aaaaaaaa" (http/get-text document-url {} (idle-bound (answering {:body (trickling-body 8 100)}) 400)))))

(deftest a-deadline-shorter-than-the-idle-bound-still-names-the-deadline
  (let [dest (target-holding "earlier")
        t (answering {:headers {"content-length" "10"} :body (fake/stalled-body "ab")})]
    (is (= "timeout" (:exception (problem-of #(http/download! asset-url dest nil
                                                              {:transport t :timeout-ms 500 :idle-timeout-ms 5000})))))))

(deftest stalls-are-explained
  (is (= "The server sent nothing for 60 s after 5 bytes, so breto gave up on the stalled connection."
         (:summary (diagnose/diagnose (ex-info "x" {:breto/problem :network :url "https://x/y"
                                                    :exception "idle-timeout" :limit 60000 :received 5})
                                      {})))))

(deftest downloads-name-breto
  (let [seen (atom [])
        dest (str (fs/path (fs/create-temp-dir) "asset.tar.gz"))]
    (with-servers [(recording seen (fn [_] {:status 200 :body "x"}))]
      (fn [a]
        (http/download! (str a "/asset") dest)
        (is (= "breto" (get-in (first @seen) [:headers "user-agent"])))))))

(deftest downloads-stop-after-five-redirects
  (let [seen (atom [])
        dest (str (fs/path (fs/create-temp-dir) "asset.tar.gz"))]
    (with-servers [(recording seen (fn [_] {:status 302 :headers {"Location" "/loop"}}))]
      (fn [a]
        (let [data (problem-of #(http/download! (str a "/loop") dest))]
          (is (= "too-many-redirects" (:exception data)))
          (is (= 6 (count @seen)))
          (is (not (fs/exists? dest))))))))

(deftest a-plain-http-download-from-another-host-is-refused-before-connecting
  (let [data (problem-of #(http/download! "http://breto.invalid/asset" (str (fs/path (fs/create-temp-dir) "a"))))]
    (is (= :http-refused (:breto/problem data)))
    (is (= "insecure-url" (:exception data)))))

(deftest a-download-into-a-missing-directory-is-a-filesystem-problem
  (with-servers [(fn [_] {:status 200 :body "x"})]
    (fn [a]
      (let [dest (str (fs/path (fs/create-temp-dir) "missing" "asset.tar.gz"))
            data (problem-of #(http/download! (str a "/asset") dest))]
        (is (= :filesystem (:breto/problem data)))
        (is (= dest (:path data)))
        (is (= "A file operation failed." (:summary (diagnose/diagnose (ex-info "x" data) {}))))))))

(deftest encoded-downloads-breto-cannot-decode-are-refused
  (with-servers [(fn [{:keys [uri]}]
                   {:status 200
                    :headers {"Content-Encoding" (if (= "/br" uri) "br" "gzip")}
                    :body "not compressed"})]
    (fn [a]
      (let [dest (target-holding "earlier")]
        (doseq [path ["/br" "/gz"]]
          (is (= "bad-encoding" (:exception (problem-of #(http/download! (str a path) dest)))) path)
          (is (= "earlier" (slurp dest)) path))))))

(deftest gzipped-downloads-are-held-to-the-limit-once-decoded
  (let [dest (target-holding "earlier")
        t (answering {:headers {"content-encoding" "gzip"} :body (gzipped-zeros 5000)})
        data (problem-of #(http/download! asset-url dest nil {:transport t :max-bytes 4096}))]
    (is (= "too-large" (:exception data)))
    (is (= "earlier" (slurp dest)))))

(deftest the-client-answers-from-the-transport-it-is-given
  (let [dest (target-holding "earlier")
        t (fake/transport [[[:get document-url] {:body "1.2.3"}]
                           [[:head asset-url] {:status 200}]
                           [[:get asset-url] {:body "asset"}]])
        {:keys [get-text exists? download!]} (http/client {:transport t})]
    (is (= "1.2.3" (get-text document-url {})))
    (is (true? (exists? asset-url)))
    (download! asset-url dest)
    (is (= "asset" (slurp dest)))
    (is (= [[:get document-url] [:head asset-url] [:get asset-url]]
           (map (juxt :method :url) (fake/calls t))))))

(deftest deflated-downloads-arrive-decoded
  (let [plain (.getBytes (apply str (repeat 3000 "b")))
        deflated (let [out (java.io.ByteArrayOutputStream.)]
                   (with-open [d (java.util.zip.DeflaterOutputStream. out)] (.write d plain))
                   (.toByteArray out))
        dest (str (fs/path (fs/create-temp-dir) "asset"))]
    (with-servers [(fn [_] {:status 200 :headers {"Content-Encoding" "deflate"}
                            :body (java.io.ByteArrayInputStream. deflated)})]
      (fn [a]
        (http/download! (str a "/asset") dest)
        (is (= (seq plain) (seq (fs/read-all-bytes dest))))))))

(deftest the-download-limit-leaves-room-above-the-largest-asset-measured
  (is (< (* 4 1664140391) http/max-download-bytes))
  (is (< (long Integer/MAX_VALUE) http/max-download-bytes)
      "an asset may be larger than a byte array can hold"))

(defn- answering-in-turn
  "A handler answering the requests it receives with `responses` in order,
  repeating the last one, and counting them in `seen`."
  [seen responses]
  (fn [_]
    (let [n (swap! seen inc)]
      (nth responses (min (dec n) (dec (count responses)))))))

(defn- recording-waits
  "Options that record each wait between attempts in `waits` instead of
  sleeping."
  [waits]
  {::http/sleep! #(swap! waits conj %)})

(deftest server-errors-are-retried-until-an-answer-succeeds
  (testing "a lookup"
    (let [seen (atom 0) waits (atom [])]
      (with-servers [(answering-in-turn seen [{:status 618} {:status 618} {:status 200 :body "found"}])]
        (fn [a]
          (is (= "found" (http/get-text (str a "/v") {} (recording-waits waits))))
          (is (= 3 @seen))
          (is (= [2 4] @waits) "the wait doubles from 2 s")))))
  (testing "a download"
    (let [seen (atom 0) waits (atom [])
          dest (target-holding "earlier")]
      (with-servers [(answering-in-turn seen [{:status 618 :body "error page"} {:status 502} {:status 200 :body "asset"}])]
        (fn [a]
          (http/download! (str a "/asset") dest nil (recording-waits waits))
          (is (= 3 @seen))
          (is (= "asset" (slurp dest)))
          (is (empty? (staged-files dest)) "no staged file of a failed attempt is left"))))))

(deftest a-server-error-that-persists-fails-after-the-bounded-attempts
  (let [seen (atom 0) waits (atom [])
        dest (target-holding "earlier")]
    (with-servers [(answering-in-turn seen [{:status 503 :body "unavailable"}])]
      (fn [a]
        (let [data (problem-of #(http/download! (str a "/asset") dest nil (recording-waits waits)))
              explained (diagnose/diagnose (ex-info "x" data) {})]
          (is (= http/max-attempts @seen))
          (is (= [2 4 8] @waits))
          (is (= :http-status (:breto/problem data)))
          (is (= 503 (:status data)))
          (is (= http/max-attempts (:attempts data)))
          (is (= "earlier" (slurp dest)) "the target stays as it was")
          (is (re-find #"usually temporary" (:summary explained)))
          (is (some #(re-find #"sent the request 4 times" %) (:facts explained))))))))

(deftest client-errors-are-not-retried
  (let [seen (atom 0) waits (atom [])]
    (with-servers [(answering-in-turn seen [{:status 404} {:status 200 :body "late"}])]
      (fn [a]
        (let [data (problem-of #(http/get-text (str a "/v") {} (recording-waits waits)))]
          (is (= 404 (:status data)))
          (is (nil? (:attempts data)) "a single attempt is not named")
          (is (= 1 @seen))
          (is (empty? @waits)))))))

(deftest a-retry-waits-as-long-as-the-server-asks-within-a-minute
  (testing "a Retry-After longer than the backoff"
    (let [seen (atom 0) waits (atom [])]
      (with-servers [(answering-in-turn seen [{:status 503 :headers {"Retry-After" "30"}} {:status 200 :body "ok"}])]
        (fn [a]
          (is (= "ok" (http/get-text (str a "/v") {} (recording-waits waits))))
          (is (= [30] @waits))))))
  (testing "a Retry-After beyond a minute ends the attempts"
    (let [seen (atom 0) waits (atom [])]
      (with-servers [(answering-in-turn seen [{:status 503 :headers {"Retry-After" "3600"}} {:status 200 :body "ok"}])]
        (fn [a]
          (is (= 503 (:status (problem-of #(http/get-text (str a "/v") {} (recording-waits waits))))))
          (is (= 1 @seen))
          (is (empty? @waits)))))))

(deftest a-download-that-broke-off-is-retried
  (let [seen (atom 0) waits (atom [])
        dest (target-holding "earlier")]
    (with-raw-server (fn [_ out]
                       (write-ascii out (if (= 1 (swap! seen inc))
                                          "HTTP/1.1 200 OK\r\nContent-Length: 10\r\nConnection: close\r\n\r\nabcd"
                                          "HTTP/1.1 200 OK\r\nContent-Length: 10\r\nConnection: close\r\n\r\nabcdefghij")))
      (fn [a]
        (http/download! (str a "/asset") dest nil (recording-waits waits))
        (is (= 2 @seen))
        (is (= [2] @waits))
        (is (= "abcdefghij" (slurp dest)))))))

(deftest unreachable-hosts-and-deadlines-are-not-retried
  (let [waits (atom [])
        port (with-open [s (java.net.ServerSocket. 0)] (.getLocalPort s))]
    (is (= :network (:breto/problem (problem-of #(http/get-text (str "http://127.0.0.1:" port "/v") {} (recording-waits waits))))))
    (let [t (answering {:headers {"content-length" "4"} :body (fake/partial-body "ab" ::bhttp/timeout)})
          data (problem-of #(http/download! asset-url (target-holding "earlier") nil (assoc (recording-waits waits) :transport t)))]
      (is (= "timeout" (:exception data))))
    (is (empty? @waits))))

(deftest existence-checks-retry-server-errors
  (let [seen (atom 0) waits (atom [])]
    (with-servers [(answering-in-turn seen [{:status 500} {:status 200}])]
      (fn [a]
        (is (http/exists? (str a "/asset") (recording-waits waits)))
        (is (= 2 @seen))))))

(deftest existence-answers-false-only-for-a-missing-asset
  (with-servers [(fn [{:keys [uri]}]
                   (case uri
                     "/gone" {:status 410}
                     "/busy" {:status 503}
                     "/slow" {:status 429 :headers {"Retry-After" "7"}}
                     "/forbidden" {:status 403 :headers {"X-RateLimit-Remaining" "0"}}
                     "/no-head" {:status 405}
                     {:status 404}))]
    (fn [a]
      (is (false? (http/exists? (str a "/missing") no-wait)))
      (is (false? (http/exists? (str a "/gone") no-wait)))
      (doseq [[path status] [["/busy" 503] ["/slow" 429] ["/forbidden" 403] ["/no-head" 405]]]
        (let [data (problem-of #(http/exists? (str a path) no-wait))]
          (is (= :http-status (:breto/problem data)) path)
          (is (= status (:status data)) path)))
      (is (= {"retry-after" "7"} (:headers (problem-of #(http/exists? (str a "/slow") no-wait))))))))
