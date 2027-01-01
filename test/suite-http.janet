(use spork/test)
(import spork/http :as http)
(import spork/httpf :as httpf)

(start-suite)

(defn- test-http-item
  [x
   expected-method
   expected-path
   expected-status
   expected-headers]
  (assert (not= :error x) "invalid http")
  (when (not= :error x)
    (assert (= expected-path (in x :path))
            (string "bad path, expected " expected-path ", got " (in x :path)))
    (assert (= expected-headers (freeze (in x :headers)))
            (string/format "bad headers: %.99p" (freeze (in x :headers))))
    (assert (= expected-method (in x :method))
            (string "bad status, expected " expected-status ", got " (in x :status)))
    (assert (= expected-method (in x :method))
            (string "bad method, expected " expected-method ", got " (in x :method)))))

(defn- test-http-parse
  [parser
   payload
   expected-method
   expected-path
   expected-status
   expected-headers]
  (def x (parser nil payload))
  (test-http-item x expected-method expected-path expected-status expected-headers))

(test-http-parse http/read-request @"GET / HTTP/1.0\r\n\r\n" "GET" "/" nil {})
(test-http-parse http/read-request @"GET /abc.janet HTTP/1.0\r\n\r\n" "GET" "/abc.janet" nil {})
(test-http-parse http/read-request @"GET /abc.janet HTTP/1.0\r\na:b\r\n\r\n" "GET" "/abc.janet" nil {"a" "b"})
(test-http-parse http/read-request @"POST /abc.janet HTTP/1.0\r\na:b\r\n\r\nextraextra" "POST" "/abc.janet" nil {"a" "b"})
(test-http-parse http/read-response @"HTTP/1.0 200 \r\na:b\r\n\r\nextraextra" nil nil 200 {"a" "b"}) # ws after 200 is required but empty Reason Phrase is allowed
(test-http-parse http/read-response @"HTTP/1.0 200 OK\r\na:b\r\n\r\nextraextra" nil nil 200 {"a" "b"})
(test-http-parse http/read-response @"HTTP/1.0 200 OK\r\nh:eta\r\nh:heta\r\nt:theta\r\n\r\nextraextra" nil nil 200 {"h" ["eta" "heta"] "t" "theta"})

(defn- close-both
  [[r w]]
  (:close r)
  (:close w))

(with [[r w] (os/pipe) close-both]
  (def fib
    (fiber-fn :e (http/read-request r @"")))
  (ev/go fib nil (ev/chan))
  # Sleep often to allow the reader to make as much progress as possible. Each
  # write here should correspond to a read in read-header which restarts its
  # loop.
  (ev/sleep 1e-6)
  (:write w "GET / HTTP/1.1\r\n")
  (ev/sleep 1e-6)
  (:write w "a:b\r\n")
  (ev/sleep 1e-6)
  (:write w "\r\n")
  (ev/sleep 1e-6)
  (assert
    (= :dead (fiber/status fib))
    "read-header: CRLF not detected across packet boundaries")
  (ev/cancel fib "cancel"))

(defn simple-server
  [req]
  (case (in req :method)
    "GET" {:status 200 :body (in req :path)}
    "POST" {:status 200 :body (http/read-body req)}))

(with [server (http/server simple-server "127.0.0.1" 9816)]
  (test-http-item (http/request "GET" "http://127.0.0.1:9816") nil nil 200
                  {"content-length" "1"}))

(defn body-server
  [req]
  {:status 200 :body (string (http/read-body req))})

(with [server (http/server body-server "127.0.0.1" 9816)]
  (def res (http/request "POST" "http://127.0.0.1:9816" :body "Strong and healthy"))
  (test-http-item res nil nil 200 {"content-length" "18"}))

(with [server (http/server body-server "127.0.0.1" 9816)]
  (def res (http/request "POST" "http://127.0.0.1:9816" :body (string/repeat "a" 2097152)))
  (test-http-item res nil nil 200 {"content-length" "2097152"}))

(with [server (http/server body-server "127.0.0.1" 9816)]
  (def res (http/request "POST" "http://127.0.0.1:9816" :body (string/repeat "a" 4194304)))
  (test-http-item res nil nil 200 {"content-length" "4194304"}))

(with [[r w] (os/pipe) close-both]
  (http/send-response w {:status 200
                         :headers {"Set-Cookie" ["type=biscotti" "flavor=chocolate"]}
                         :body "Hello!"})
  (:close w)
  (assert
    (deep= (:read r :all)
           (buffer "HTTP/1.1 200 OK\r\nSet-Cookie: type=biscotti\r\nSet-Cookie: flavor=chocolate\r\nContent-Length: 6\r\n\r\nHello!"))
    "write-head: duplicate headers"))

(defn- chunk
  [data]
  (string/format "%x\r\n%s\r\n" (length data) data))

(with [[r w] (os/pipe) close-both]
  (http/send-response w {:status 200
                         :body ["a" (string/repeat "a" 16) (string/repeat "a" 256)]})
  (:close w)
  (assert
    (deep= (:read r :all)
           (buffer
             "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n"
             (chunk "a")
             (chunk (string/repeat "a" 16))
             (chunk (string/repeat "a" 256))
             (chunk "")))
    "write-body: chunked encoding"))

(with [[r w] (os/pipe) close-both]
  # on POSIX-compatible systems, throw an error on SIGPIPE instead of silently exiting
  (let [posix-ish [:macos :linux :freebsd :openbsd :netbsd :dragonfly :bsd :posix]
        w (os/which)]
    (when (some |(= $ w) posix-ish)
      (os/sigaction :pipe nil)))

  (:close r) # close the reading end of the pipe so it'll error out
  (var got-error false)
  (def body
    (coro (yield "example data")))
  (defn on-error [err fib]
    (set got-error true))
  (http/send-response w {:status 200 :body body :error on-error})
  (assert got-error))

(with [[r w] (os/pipe) close-both]
  (each len [1 16 256]
    (:write w (chunk (string/repeat "a" len))))
  (:write w "0\r\n\r\n")
  (:close w)
  (assert
    (deep= (buffer (string/repeat "a" (+ 1 16 256)))
           (http/read-body @{:buffer (buffer/new 0)
                             :connection r
                             :headers {"transfer-encoding" "chunked"}}))
    "read-body: chunked encoding, basic"))

# Chunked encoding across packet boundaries: unusual but not impossible.
(with [[r w] (os/pipe) close-both]
  (def init @"4\r\nabcd\r\n")
  (:write w @"4\r\nabcd\r\n0\r\n\r\n")
  (:close w)
  (assert
    (deep= @"abcdabcd" (http/read-body @{:buffer init
                                         :connection r
                                         :headers {"transfer-encoding" "chunked"}}))
    "read-body: chunked encoding, full chunk in first packet"))
(with [[r w] (os/pipe) close-both]
  (def init @"4\r\nab")
  (:write w @"cd\r\n0\r\n\r\n")
  (:close w)
  (assert
    (deep= @"abcd" (http/read-body @{:buffer init
                                     :connection r
                                     :headers {"transfer-encoding" "chunked"}}))
    "read-body: chunked encoding, partial chunk in first packet"))
(with [[r w] (os/pipe) close-both]
  (def init @"4\r\nabcd\r\n4\r\nabcd\r\n4\r\nab")
  (:write w @"cd\r\n0\r\n\r\n")
  (:close w)
  (assert
    (deep= @"abcdabcdabcd" (http/read-body @{:buffer init
                                             :connection r
                                             :headers {"transfer-encoding" "chunked"}}))
    "read-body: chunked encoding, full chunks + partial chunk in first packet"))

# Test the query string grammar by itself.
(assert (deep= @[@{"a" " "}] (peg/match http/query-string-grammar "a=%20")) "query string grammar 1")
(assert (deep= @[@{"a" " " "b" true}] (peg/match http/query-string-grammar "a=%20&b")) "query string grammar 2")
(assert (deep= @[@{"a" " " "b" true}] (peg/match http/query-string-grammar "a=%20;b")) "query string grammar 3")
(assert (deep= @[@{"a" " " "b" "once upon a time"}] (peg/match http/query-string-grammar "a=%20&b=once+upon+a+time")) "query string grammar 4")
(assert (deep= @[@{"a" " " "bedtime story" "once upon a time"}] (peg/match http/query-string-grammar "a=%20&bedtime+story=once+upon+a+time")) "query string grammar 4")

# Tests for sink callback and resolve-url
(with [[r w] (os/pipe) close-both]
  (def init @"4\r\nabcd\r\n0\r\n\r\n")
  (:close w)
  (def chunks @[])
  (http/read-body @{:buffer init :connection r :headers {"transfer-encoding" "chunked"}} (fn [c] (array/push chunks (string c))))
  (assert (= (string/join chunks) "abcd") "read-body: sink callback chunked"))

(with [[r w] (os/pipe) close-both]
  (def init @"hello world")
  (:close w)
  (def chunks @[])
  (http/read-body @{:buffer init :connection r :headers {"content-length" "11"}} (fn [c] (array/push chunks (string c))))
  (assert (= (string/join chunks) "hello world") "read-body: sink callback content-length"))

(assert (= (http/resolve-url "http://example.com/a/b/c" "/d/e") "http://example.com/d/e") "resolve-url root")
(assert (= (http/resolve-url "http://example.com/a/b/c" "d/e") "http://example.com/a/b/d/e") "resolve-url relative")
(assert (= (http/resolve-url "http://example.com/a/b/c/" "d/e") "http://example.com/a/b/c/d/e") "resolve-url dir relative")
(assert (= (http/resolve-url "http://example.com/a/b/c" "https://other.com/foo") "https://other.com/foo") "resolve-url absolute")
(assert (= (http/resolve-url "http://example.com:8080/a/b" "/c?q=1") "http://example.com:8080/c?q=1") "resolve-url with port and query")

(defn- download-test-server
  [req]
  (case (in req :path)
    "/dl-hello" {:status 200 :body "hello streaming download"}
    "/dl-lines" {:status 200 :body "first line\nsecond line\r\nthird line\n"}
    "/dl-chunked" {:status 200 :headers {"transfer-encoding" "chunked"} :body ["chunk-A" "chunk-B" "chunk-C"]}
    "/dl-redir" {:status 302 :headers {"location" "/dl-hello"}}
    "/dl-loop" {:status 302 :headers {"location" "/dl-loop"}}
    {:status 404 :body "not found"}))

(with [server (http/server download-test-server "127.0.0.1" 9822)]
  # Download to buffer
  (def dl-buf @"")
  (def dl-res (http/download "http://127.0.0.1:9822/dl-hello" dl-buf))
  (assert (= (dl-res :status) 200) "download to buffer status")
  (assert (= (string dl-buf) "hello streaming download") "download to buffer content")

  # Download to file
  (def dl-file "test_download.tmp")
  (defer (try (os/rm dl-file) ([_] nil))
    (def f-res (http/download "http://127.0.0.1:9822/dl-hello" dl-file))
    (assert (= (f-res :status) 200) "download to file status")
    (assert (= (string (slurp dl-file)) "hello streaming download") "download to file content"))

  # Download with callback sink
  (def dl-chunks @[])
  (def cb-res (http/download "http://127.0.0.1:9822/dl-hello" (fn [c] (array/push dl-chunks (string c)))))
  (assert (= (cb-res :status) 200) "download callback status")
  (assert (= (string/join dl-chunks) "hello streaming download") "download callback content")

  # Follow redirect
  (def redir-buf @"")
  (def redir-res (http/download "http://127.0.0.1:9822/dl-redir" redir-buf))
  (assert (= (redir-res :status) 200) "download follow redirect status")
  (assert (= (string redir-buf) "hello streaming download") "download follow redirect content")

  # Redirect loop error
  (assert-error "download redirect loop error"
                (http/download "http://127.0.0.1:9822/dl-loop" @"" :max-redirects 3))

  # 404 error
  (assert-error "download 404 error"
                (http/download "http://127.0.0.1:9822/dl-nonexistent" @""))

  # open-stream with (:blocks s)
  (with [s (http/open-stream "http://127.0.0.1:9822/dl-hello")]
    (assert (= (s :status) 200) "open-stream status 200")
    (def blk-buf @"")
    (loop [b :in (:blocks s 4)]
      (buffer/push blk-buf b))
    (assert (= (string blk-buf) "hello streaming download") "open-stream :blocks content"))

  # open-stream with (:blocks s) and reusable buffer
  (with [s (http/open-stream "http://127.0.0.1:9822/dl-hello")]
    (assert (= (s :status) 200) "open-stream status 200 with reusable buf")
    (def blk-buf @"")
    (def scratch (buffer/new 4))
    (loop [b :in (:blocks s 4 scratch)]
      (buffer/push blk-buf b))
    (assert (= (string blk-buf) "hello streaming download") "open-stream :blocks with reusable buffer content"))

  # open-stream with (:lines s)
  (with [s (http/open-stream "http://127.0.0.1:9822/dl-lines")]
    (assert (= (s :status) 200) "open-stream lines status 200")
    (def lines @[])
    (loop [line :in (:lines s)]
      (array/push lines (string line)))
    (assert (deep= lines @["first line" "second line" "third line"]) "open-stream :lines content"))

  # open-stream with (:read s 5) and (:read s :all)
  (with [s (http/open-stream "http://127.0.0.1:9822/dl-hello")]
    (assert (= (string (:read s 5)) "hello") "open-stream :read 5 bytes")
    (assert (= (string (:read s :all)) " streaming download") "open-stream :read :all"))

  # open-stream with redirect
  (with [s (http/open-stream "http://127.0.0.1:9822/dl-redir")]
    (assert (= (s :status) 200) "open-stream follow redirect status")
    (assert (= (string (:read s :all)) "hello streaming download") "open-stream follow redirect content"))

  # request with :stream true
  (with [s (http/request "GET" "http://127.0.0.1:9822/dl-hello" :stream true)]
    (assert (= (s :status) 200) "request with :stream true status")
    (assert (= (string (:read s :all)) "hello streaming download") "request with :stream true content")))

(end-suite)
