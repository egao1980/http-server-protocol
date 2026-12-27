# http-server-protocol

CLOS HTTP **server** lifecycle for [cl-stack](https://github.com/egao1980/cl-stack). Apps are **Clack** functions.

| System | Role |
|--------|------|
| `http-server-protocol` | `serve` / `start` / `stop` / `with-server`; named routes (`make-router`, `add-route`, `mount`, `url-for`, `router-app`) |
| `http-server-backend-hunchentoot` | **Default** — Windows + Unix |
| `http-server-backend-woo` | Unix / libev (call `use-woo-backend`) |
| `http-server-backend-http2` | HTTP/2 + TLS via zellerin `http2` (this repo), or cleartext without `:ssl-cert` / `:ssl-key`. **0.2.0** advertises `SETTINGS_ENABLE_CONNECT_PROTOCOL` and dispatches RFC 8441 Extended CONNECT on `END_HEADERS` (stream stays open after 200). |
| `http-server-http1` | HTTP/1.1 connections over any binary stream, for backends (async, cleartext HTTP/2) |
| `http-server-backend-async` | First-party HTTP/1.1 (+ TLS) on io-socket, event-backend-libuv and the http-protocol codec: `(serve app :backend (make-async-backend))` (0.1.1, #49) |

Brief: [`cl-stack/docs/capabilities/http-server.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/http-server.md).

```lisp
(asdf:load-system "http-server-backend-hunchentoot")

(defun app (env)
  (declare (ignore env))
  '(200 (:content-type "text/plain") ("ok")))

(stack-http-server:with-server (s #'app :port 8080)
  …)
```

`:port 0` lets the OS choose a free port. Once `serve` returns, `(server-host s)` and `(server-port s)` are the address and port of the listening socket, on every backend (#75), as `server_address` of Python's `http.server.HTTPServer`: `:host "localhost"` reads back as `"127.0.0.1"`. They keep their values after `stop`; `start` binds the same address and port again.

## Named routes

A router is a Clack app built from method + path templates (0.5.0, #15).

```lisp
(let ((r (srv:make-router))
      (admin (srv:make-router)))
  (srv:add-route r "/users/{id:int}"
                 (lambda (env)
                   (list 200 '(:content-type "text/plain")
                         (list (format nil "user ~D" (srv:route-param env :id)))))
                 :name "user")
  (srv:add-route r "/users/{id:int}" #'update-user :name "user-put" :method :put)
  (srv:add-route admin "/stats" #'stats :name "stats")
  (srv:mount r "/admin" admin :namespace "admin")
  (srv:url-for r "user" :id 42 :tab "posts")   ; → "/users/42?tab=posts"
  (srv:url-for r "admin:stats")                ; → "/admin/stats"
  (srv:serve (srv:router-app r) :port 8080))
```

- Templates: `{name}` (one segment), `{name:int}`, `{name:float}`, `{name:uuid}`, `{name:path}` (one or more segments). A parameter is a whole segment. Own converters: subclass `segment-converter`, methods on `parse-route-value` / `format-route-value`, `register-route-converter`.
- Match order (Werkzeug's): static segment, then int / float / uuid, then string, then path, then mounts; a dead end backtracks. `match-route` gives a `route-match` (`match-params` plist, `match-template` with mount prefixes).
- Methods: a keyword, a list, or `T` for any. GET also answers HEAD.
- Trailing slash: a route `/users/` answers `/users` with a 308 to `/users/`. A route `/about` does not answer `/about/` (404).
- Percent-encoding: segments are split on the raw path (`:request-uri`), then decoded one by one (encoding-protocol), so `%2F` stays inside its segment. Werkzeug decodes first; it is the one difference from its matcher. `url-for` encodes each segment.
- `router-app` responses: 404, 405 with `Allow`, 308 with `Location` (query kept), 400 for a bad escape or query string. Each comes from the generic `routing-error-response (condition env)`: add a method for your own `routing-error` subclass, or a more specific response. `:not-found` swaps the 404 app; `:on-match` is called with `(env match)` before the handler (for example to set the middleware `:route` request property to `match-template`).
- The handler's env gets `:route`, `:route.template`, `:route.params`, `:route.router`. A mounted Clack app gets `:script-name` / `:path-info` for its prefix. A `router-app` under a prefix drops the raw segments of `:script-name` from `:request-uri`, so `%2F` stays inside its segment there too; it falls back to `:path-info` when the two do not line up.
- `map-routes` walks every route with its full template and qualified name; `route-properties` is a free plist for layers above (OpenAPI).
- Errors: `routing-error` (`route-not-found`, `route-method-not-allowed`, `route-redirect`, `route-bad-path`), `route-conflict` (duplicate name, or same path shape with an overlapping method; restart `replace-route`), `route-template-error`, `url-build-error` / `route-not-defined`. `match-route` and `url-for` offer `use-value`.
- Precedence is the fixed per-segment order above, the same for every route table. It has no layered or configurable rules, so it stays a trie walk outside the logic family. Access rules per route belong in middleware on policy-protocol.
- Parity: `tests/werkzeug-gold.sexp` from `tests/parity/werkzeug_gold.py` (`uv run --with werkzeug python -I tests/parity/werkzeug_gold.py > tests/werkzeug-gold.sexp`): 46 requests and 11 builds against Werkzeug 3.1.

## Response errors

The app contract (Clack) says what to send. When it fails:

- Error before the head is sent: `500`, the error is logged once.
- Error after the head (a streaming body): the error is logged once and the connection is closed. A chunked body gets no last chunk, a `Content-Length` body stays short. The client sees a broken transfer, never a clean response.
- An explicit status with an empty body (`(503 (:retry-after "1") ())`) is sent with an empty body.

- A pathname body that does not open (missing file) is an error before the head: `500` (#127).
- A chunk that is not a string or octet vector counts as an app error at that point (#18). A list body with an element that is neither fails before the head: `500`.

Body shapes, the same on every backend (#107): a list body may mix strings (UTF-8) and octet vectors. On `HEAD`, an empty body keeps the app's `:content-length` (RFC 9110 9.3.2). `:content-length` may be an integer or a string of digits. No backend changes the app's response list (Woo's writer used to set `:content-length` in it). `check-body-shapes` in `tests/raw-client.lisp`; HTTP/2 has its own test.

| Backend | Since | Late failure |
|---------|-------|--------------|
| Hunchentoot | 0.2.0 (#16, #18) | connection closed, no last chunk |
| Woo | 0.4.0 (#19) | connection closed after the queued bytes, no last chunk |
| HTTP/2 | 0.4.0 (#19) | `RST_STREAM` `INTERNAL_ERROR` on that stream; the connection stays up |

HTTP/2 app errors go to the server's `:log` (below).

`HEAD` gets the head only, whatever body the app gives (#123): with `:content-length`, or the length `response-body-length` (exported; NIL for a stream) finds in a list, an octet vector or a file. A response without a body (`(404 ())`) has no `Content-Type` the app did not set and is not chunked (#116). On Hunchentoot a streamed body shorter than its `:content-length` closes the connection. `%F4%90%80%80` (past U+10FFFF) in a path or query reaches the app; the method `get` is not `GET` and gets 501, or 400 from Woo.

## Server header

No backend sends a `Server` header of its own: the name and version of the server software help a peer pick known defects (#111). An app that wants one sets it, `(200 (:server "my-app") …)`, and it goes out once, as set. `check-server-header` in `tests/raw-client.lisp` runs on Hunchentoot, Woo and async; HTTP/2 has its own test.

## Unread request body, Connection: close

An app may answer without reading the request body (an early 413, a 404). The next request on that keep-alive connection must not start in the leftover bytes (#35).

| Backend | Unread body | App's `Connection: close` |
|---------|-------------|---------------------------|
| Hunchentoot | up to `*unread-body-drain-limit*` (64 KiB) is read and dropped, the connection stays; a bigger rest closes it (the head says `Connection: close` when the size is known), after reading up to `*unread-body-discard-limit*` (16 MiB) so a client still sending gets the reply | sent once; the connection closes after the reply |
| Woo | Woo reads the whole body before the app runs | sent once; the connection closes after the reply |
| HTTP/2 | each stream frames its own body: nothing leaks | dropped (connection headers are not allowed on HTTP/2); the stream ends as usual |

A client that asks for it (`Connection: close`, or HTTP/1.0) gets the same close after the reply, streamed or not (#130). `(connection-close-p value)` is true when a `Connection` field value has the `close` option.

An HTTP/1.0 client gets a streamed reply unframed: no `Transfer-Encoding`, the body ends when the connection closes (#138). Woo needs woo 0.12.3 for it.

Over TLS a connection ends with a close_notify, so the client can tell the end from a cut (#137). After a late app error there is none: the client sees a truncation. `check-tls-end` in `tests/raw-client.lisp` runs on Hunchentoot, Woo and async.

Woo answers a request pipelined right after a chunked body from fast-http 0.3.1 on (#36).

## Query string

`(query-params env)` → `(("a" . "1") ("b" . "x y") ("a" . "2"))`: the `:query-string` as an alist in wire order, repeated keys kept (#34). Pairs split on `&` (`;` is a plain character, as in Python 3.10+ `parse_qsl`), `+` is a space, escapes decode as UTF-8, a key without `=` gets `""`, empty pieces are dropped. A bad escape or bad UTF-8 signals `bad-query-string` (a `routing-error`; restart `use-value`); `router-app` answers it with 400.

## Log, backlog, worker cap

`serve` / `backend-make-server` keys, same on every backend:

- `:log` — stream for the server's log lines; `server-log` reads it. NIL: the global `stack-log:*log-backend*` (`*error-output*` unless set), so levels and sinks change at run time. The same log-protocol lines on every backend (#128): app errors at `error`, refused requests (400 / 413 / 431 / 501 …) at `warn` with `status` and `reason`. Each has the peer address and port, method, `target` (the request target without its query, 0.19.0), trace id and span id. An app error's line has the error's type, not its text (0.18.0, below). The logger is the backend's system name.
  - Async also logs a closed connection at `info` and a timeout at `debug`.
  - Hunchentoot's and Woo's own lines go to the same stream (default `*error-output*`, `vom:*log-stream*`); so do http2's (`starting`, `Connected`, `Disconnected`; default `*error-output*`). `http2-server-log` is the same slot as `server-log`.
- `:backlog` — listen backlog. NIL = backend default: Hunchentoot 50, Woo 128 (also its maximum; larger values are capped), HTTP/2 128 (needs http2 ≥ 2.1.15; older ones listen with 5).

```lisp
(serve #'app :port 8080 :backlog 256 :log *my-log*)
```

Worker cap. Hunchentoot runs one thread per connection. Over `max-thread-count` (default 100) a connection waits for a thread until `max-accept-count` connections are open (default `max-thread-count` + 20), then gets `503` ("too many request threads"). Set both on the backend:

```lisp
(serve #'app :backend (make-hunchentoot-backend :max-thread-count 400
                                                :max-accept-count 500))
```

Woo serves every connection from one libev loop: no per-connection threads, no cap. HTTP/2 runs one thread per connection with no cap.

`(make-http2-server-backend :max-concurrent-streams 100)` (0.16.0, #167; the default; NIL: none) limits the open requests of one HTTP/2 connection. One more gets `RST_STREAM REFUSED_STREAM`, which a client may send again.

### Request span (0.13.0, #128)

Each request runs in a telemetry-protocol server span `http.server.request` with `http.request.method`, `url.path` and `http.response.status_code`, so an app's own spans have a parent. It ends as an error for a 5xx and for an app error. `url.path` is the path without the query (0.18.0), and so is `target` in the log lines (0.19.0, #156): a query can hold a token. To log the query, log `:query-string` in your app. A WebSocket tunnel over HTTP/2: until the head. For a backend author:

| Form | Use |
|---|---|
| `(with-request-span (&key method target peer-addr peer-port server remote-addr headers) &body body)` | around one request: span and log context; `server` and `headers` for the trace context below |
| `(note-response-status status)` | when the head goes out |
| `(log-app-error server logger condition &key late)` | the app failed; `late`: after the head |
| `(log-refused-request server logger status reason)` | answered without the app |
| `(log-server-event server level logger message &rest fields)` | any other line |
| `(target-path target)` | a request target without its query, for a line that names one outside `with-request-span` |

### The text of an app error (0.18.0, #154)

An error's text can hold a token or content of the request. So the span has `exception.type` only, and the log line `error=<type>`.

- `(setf http-server-protocol:*log-app-error-text* t)` adds the text to the log line as `text=…`: secrets redacted (`telemetry-protocol:redact-text`, with the policy in force or the default one), at most 1000 characters. For development, or when you know what your app's errors say.
- Use `setf`: server threads do not see a binding around `serve`.
- `telemetry-protocol:*record-exception-messages*` NIL wins over it. The span never has the text.

### Trace context (0.17.0, #150)

A client can send `traceparent`, `tracestate` and `baggage` (W3C). By default the server ignores the first two: each request is a trace of its own. Anyone can send them, so trust is a choice:

```lisp
(serve app :trust-trace-context t)          ; every client: an internal service
(serve app :trust-trace-context             ; only what comes through the proxy
       (lambda (request)
         (equal "10.0.0.5" (getf request :remote-addr))))
```

- The function gets a plist with `:remote-addr`, `:request-uri` and `:headers`; `(request-header request name)` reads a header. A header proves nothing unless your proxy sets it and removes the client's. An error in the function counts as no and leaves a `warn` line.
- Trusted: the request span is a child of the caller's span. No header or a malformed one: a trace of its own.
- `(setf (server-trust-trace-context server) …)` changes it on a server, from the next request on.
- `(request-baggage env)` → the baggage entries, each `(key value property…)`. They are what the client claims, trusted trace or not. The server uses them for nothing: check a value before you rely on it or send it on.

### Read timeout (#62)

`(make-http2-server-backend :read-timeout 20)` (the default; NIL: none): seconds a client may send nothing in the middle of a request body. Its stream gets `RST_STREAM CANCEL`; when the whole connection is silent it is closed. For HTTP/1.1 on a cleartext listener it is the idle time of the connection. One `warn` line each on HTTP/2. The same key on `make-async-backend` (NIL there means 20) and `make-hunchentoot-backend` (20 by default).

A body that stops arriving signals `request-body-timeout` where the app reads it. An app that does not handle it gets `408 Request Timeout` and `Connection: close` from the server (#132). Over TLS too, with a close_notify after the 408 (#140, #141): async and Hunchentoot make their TLS streams with io-socket's `wrap-tls-server`. There the same time limits the handshake. `(make-request-body-stream source on-error)` is the wrapper backends use for it.

### Write timeout (#153)

`:write-timeout` on `make-async-backend`, `make-hunchentoot-backend` and `make-http2-server-backend`: seconds a client may take nothing of a reply (default 20; NIL: no limit). Then the connection is closed and its thread is free. One `info` line, "connection closed"; the app's write gets an error, which is not logged as an app error. A slow client that keeps reading is not touched.

- HTTP/1.1 (async, Hunchentoot, a cleartext HTTP/2 listener): the time counts from the last octets the client took.
- HTTP/2: the time is for one 16 KiB piece of a reply, so a client slower than that per 20 s is closed. That includes the wait for the client's flow-control window (#157).
- Woo: no option. It holds no thread for a slow client: replies wait in memory, and a connection without any traffic is closed after `woo.ev:*connection-timeout*` seconds (900). That limit covers reads and writes together, so a low value also ends quiet event streams.

### Flow control on HTTP/2 (0.16.0, #157)

A write waits until the client's window lets it out, so a reply of any size goes to a client with the default window (64 KiB) and is not kept in memory.

- While it waits, the connection's other frames are read. A request that arrives then is answered after the current one, one app call at a time as before.
- The client resets the stream: the app's write gets an error, which is not logged as an app error. The connection goes on.
- An app that calls its writer from a thread of its own does not wait: up to 1 MiB is queued, then an error (#166).

`start` with `:background nil` returns after `stop` from another thread, on every backend (#125). A backend whose own loop does not block calls `wait-until-stopped`.

## Host and server port

The same on every backend (#134, #108):

- `:server-name` is the name the client asked for, without the port. `:server-port` is the port the server listens on, whatever the client sent.
- `host` in `:headers` is what a Host check reads. HTTP/2: the `:authority` (RFC 9113 8.3.1). HTTP/1.1 on async and the cleartext listener: the Host field, or the authority of an absolute-form target (RFC 9112 3.2.2).
- HTTP/2: no name, or a Host field naming another server than `:authority`, is `400`; the app is not called.
- Async and HTTP/2 answer `400` to a target or Host that does not parse (http-protocol's `parse-request-target`, `parse-host-field`).

## Reading a request header (0.15.0, #145)

`(request-header env "Mcp-Session-Id")` → the value or NIL, the name in any case. `:headers` of every backend is an `equal` hash table with lowercase names; the reader also takes an alist, for hand-built envs.

## Has the client hung up? (0.16.0, #147)

`(request-peer-closed-p env)` → true once the client closed its connection while the app works. Ask it from a long poll, a stream or a slow job, and stop.

- The second value is NIL when the backend cannot tell. The async backend can (0.5.0, cleartext and TLS); Hunchentoot, Woo and HTTP/2 cannot yet.
- Never blocks; a pipelined next request is kept. Any thread may ask, but read the request body first.
- A client that only stopped sending (a half close) counts as gone, as in Go's `net/http`.
- After the reply it answers NIL.

## Repeated HTTP/2 request headers

On a backend stream, `http2-stream-request-header-list` returns ordinary
request fields as an alist in arrival order. Two `x-tag` values appear as
two pairs. Treat the pairs as read-only. Pseudo-headers are separate.
For a single lookup, `http2-stream-request-headers` still returns a hash
table containing the last value for each name, with `host` set from `:authority`.

The `:protocol` pseudo-header (RFC 8441) is the env's `:protocol`, read with `env-connect-protocol`. A client field named `protocol` is an ordinary header (#126).

## Request body

Every backend gives the app `:raw-body` (a binary input stream), `:content-length` (NIL for a chunked body) and `:content-type` (#41). The stream ends at the end of the body, also for a chunked one. HTTP/2 collects the stream's DATA frames before the app runs and credits flow-control windows as they arrive; it needs http2 >= 2.1.18 for a client sending an empty body or one past the windows. `tests/raw-client.lisp` `check-echo-body` runs the same checks (small and 2 MiB, Content-Length and chunked) on Hunchentoot and Woo.

Woo before 0.12.1 never set its sockets non-blocking on macOS, so a read that filled its 64 KiB buffer at the end of a request blocked the loop (no reply, #43). `http-server-backend-woo` 0.6.1 needs woo 0.12.1 (egao1980/woo fork).

### Reading the body (0.8.0, #12)

Read it with the protocol's reader, once:

```lisp
(handler-case (let ((json (srv:request-body-text env :max-bytes (* 1024 1024))))
                (list 200 '(:content-type "application/json") (list (handle json))))
  (srv:request-body-error (c) (srv:request-body-error-response c)))
```

- `(request-body-octets env &key max-bytes)` → simple octet vector. `:content-length` octets when known, else up to the end of the stream (chunked).
- `(request-body-text env &key max-bytes encoding (default-encoding :utf-8))` → string. Charset: `:encoding`, else the `:content-type` charset (`request-charset`, parsed by mime-protocol), else UTF-8; decoded by encoding-protocol.
- `:max-bytes` defaults to `*max-request-body-bytes*` (8 MiB); NIL is no limit. A known length past it fails before reading; a chunked body stops at the limit + 1 octet.
- A string or octet vector `:raw-body` (hand-built test envs) works too.

| Condition (`request-body-error`, an `http-server-error`) | Status | When |
|---|---|---|
| `request-body-too-large` (`request-body-limit`, `request-body-length`) | 413 | over `:max-bytes` |
| `request-body-incomplete` (`request-body-length`, `request-body-received`) | 400 | stream ends before `:content-length` |
| `request-body-timeout` | 408 | the client stopped sending; every backend with a read timeout |
| `request-body-decode-error` (`request-body-charset`, `http-server-error-cause`) | 400 | not valid in its charset; restart `use-value` |
| `request-body-unknown-charset` (a decode error) | 415 | charset encoding-protocol does not know |

`request-body-error-status` gives the status; `request-body-error-response` a plain-text Clack response.

### Media type check (#64)

One check for transports that take one media type (JSON-RPC, MCP), in place of a copied `%json-content-type-p` in each:

```lisp
(handler-case (handle (srv:request-body-text env :require-type "application/json"))
  (srv:request-body-error (c) (srv:request-body-error-response c)))   ; 415 when not JSON
```

Locked decisions:

- `(request-media-type-p env pattern)` → true when ENV's `:content-type` parses with `mime-protocol:parse-media-type` and `(mime-protocol:media-type-match-p media-type pattern)` holds. So: case-insensitive type/subtype, request parameters ignored, parameters on PATTERN must match, `type/*` and `*/*` wildcards, no `+json` suffix matching. No, empty or unparsable `:content-type` → NIL, no condition. The body is not read.
- `:require-type pattern` on `request-body-octets` and `request-body-text`. NIL (default) checks nothing. A mismatch signals before the body is read.
- Condition `request-body-unsupported-media-type`, a `request-body-error` with status 415. Initargs `:expected` (the pattern) and `:content-type` (the request's raw `:content-type`, or NIL); readers `request-body-expected-media-type`, `request-body-content-type`. Its report names both and works with no `:content-type`.
- Restart `continue` around the signal: read the body anyway.

## Mutual TLS

`:ssl-client-ca` + `:ssl-client-verify` on `make-hunchentoot-backend`, `make-woo-backend`, `make-http2-server-backend` (#42) and `make-async-backend` (#99):

- `:required` (default with a CA): the handshake fails without a client certificate from that CA.
- `:optional`: the server asks for one, the handshake goes on without it; routes decide.

The env carries `:ssl-client-cert` (the peer certificate as DER octets, or NIL) and `:ssl-client-verified` (T when it chains to the CA). Read them with `env-client-cert` / `client-cert-verified-p`. The certificate is not parsed here (no X.509 in crypto-protocol yet). Contexts get cl-stack-ssl's TLS defaults. HTTP/2 needs http2 >= 2.1.19.

Per route: `:client-cert :required` on `add-route` or `mount`. On a mount it covers everything under the prefix, the routes of a mounted router included (`match-client-cert` on the match). Without a verified client certificate the router answers 403 `application/problem+json` (RFC 9457).

```lisp
(serve app :port 8443 :ssl-cert "server.crt" :ssl-key "server.key"
           :backend (make-woo-backend :ssl-client-ca "clients-ca.crt"
                                      :ssl-client-verify :optional))
(add-route router "/admin" #'admin :client-cert :required)
```

## Async backend (#49, contract)

A first-party HTTP/1.1 backend on the stack's own I/O, to replace hunchentoot as the default. Locked decisions:

- **System:** `http-server-backend-async` in this repository, like the other three backends (`src/backend-async/`, package `http-server-backend-async`). Version 0.1.0.
- **API:** `make-async-backend (&key ssl-client-ca ssl-client-verify max-workers read-timeout write-timeout)` returns an `async-backend`; `serve … :backend (make-async-backend)` as with the others. Server class `async-server`. Nothing else is exported.
- **Sockets:** `io-socket` (`socket-listen`, `socket-accept`, `close-listener`); TLS through `cl-stack-ssl`. Connections run as tasks on `event-protocol` with `event-backend-libuv`; locks through `concurrency-protocol`. No usocket, no bordeaux-threads.
- **Wire format:** the HTTP/1.1 request head, body framing and chunked streams come from `http-protocol` (egao1980/http-protocol#108, a prerequisite). No parser in the backend.
- **Contract:** the shared raw-client checks the woo and hunchentoot suites run (streaming, late abort, early 500, empty 503, unread body, request body, `Connection: close`, bad framing, bound address, port 0), bind failure, refused half TLS config and TLS. Sealed tests: `tests/async-test.lisp` (14 tests; all pass today with the woo backend standing in for `make-async-backend`). Mutual TLS (`:ssl-client-ca`, `:ssl-client-verify`) follows the "Mutual TLS" section; its test is added after 0.1.0.
- **Not in 0.1.0:** HTTP/2, WebSocket upgrade, Windows-specific code paths beyond what io-socket gives.

## Cleartext HTTP/2 (h2c, #97)

`(serve app :backend (make-http2-server-backend))` with neither `:ssl-cert` nor `:ssl-key` listens in cleartext, so a gRPC server runs without TLS.

- One port, two protocols: a connection that starts with the HTTP/2 preface (prior knowledge, RFC 9113 3.3) is HTTP/2; any other is HTTP/1.1, with the same app and contract. No `Upgrade: h2c` (RFC 9113 dropped it).
- `:url-scheme` is `"http"`; `:remote-addr` / `:remote-port` are the client's.
- One of `:ssl-cert` / `:ssl-key` alone, or a client CA without them, is a start error.
- HTTP/1.1 comes from the system `http-server-http1`: `(serve-connection server stream &key logger scheme remote-addr remote-port extra connection-error read-timeout-p peer-closed-p stop-p busy)` answers the requests on any binary stream. The async backend uses it too.

## Changes

- `http-server-backend-http2` 0.16.0: a reply waits for the client's flow-control window (#157). Over 1 MiB it failed for a client with the default window, and a client that never opened its window held it without limit. Needs http2 2.2.10.
- `http-server-backend-http2` 0.16.0 also: `:max-concurrent-streams`, 100 by default (#167, security). A client's `RST_STREAM` with a code other than `CANCEL` no longer ends the connection's thread (#165, security). A port in use signals `http-server-bind-error` (#161). TLS connections run on io-socket's streams, as on async and Hunchentoot: the handshake is limited to 10 s, and a timeout frees the thread on Windows too.
- `http-server-http1` 0.4.1, `http-server-backend-async` 0.7.1, `http-server-backend-http2` 0.16.0, `http-server-backend-hunchentoot` 0.12.1, `http-server-backend-woo` 0.11.1: a 1xx, 204 or 304 has no body, even when the app gives one, and no `Content-Length` of the server's own; a 304 keeps the app's (#160). Woo itself still writes `Content-Length: 0` on a 204 (#168).
- The same versions of async, HTTP/2 (cleartext listener) and Hunchentoot: a 408 or 400 for a bad request body is one `warn` line, "request refused" (#163). On Hunchentoot a malformed chunk is a 400 (`request-body-error` where the app reads); it was a 500 and an app error (#162).
- `http-server-backend-woo` 0.11.1: an error that ends the event loop is an `error` line in the server's log, "loop exited"; it was a Lisp warning (#164).
- `http-server-backend-async` 0.7.0, `http-server-backend-hunchentoot` 0.12.0, `http-server-backend-http2` 0.15.0: `:write-timeout`, 20 s by default (#153, security). Before, a client that stopped reading held a Hunchentoot or HTTP/2 thread without limit; async used its read timeout and logged nothing.
- `http-server-backend-hunchentoot` 0.12.0 also: on CCL `localhost` is `127.0.0.1`; on ABCL `0.0.0.0` takes IPv4 only, and a request with bad framing gets its 400 (#151). Cleartext connections run on io-socket streams on every Lisp.
- `http-server-protocol` 0.19.0, `http-server-backend-http2` 0.14.1: **`target` in the log lines no longer has the query string**, on every backend and in the app's own lines during a request; it is dropped, not masked. An app that needs the query in its log writes `:query-string` itself. `target-path` is exported for backend authors. `:request-uri`, for the app and for a `:trust-trace-context` function, is unchanged (#156).
- `http-server-protocol` 0.18.0: an app error's text stays out of the request span and the log line, on every backend; `*log-app-error-text*` puts it in the log. `url.path` has no query (#154).
- `http-server-protocol` 0.17.0, `http-server-http1` 0.4.0, `http-server-backend-async` 0.6.0, `http-server-backend-http2` 0.14.0, `http-server-backend-hunchentoot` 0.11.0, `http-server-backend-woo` 0.11.0: `:trust-trace-context` on `serve`, off by default, and `request-baggage` (#150). The request span no longer takes the span around `start` as its parent.
- `http-server-backend-async` 0.6.0 also needs io-socket 0.18.1: on CCL `localhost` is `127.0.0.1`, on ABCL `0.0.0.0` takes IPv4 only (#148).
- `http-server-protocol` 0.16.0, `http-server-http1` 0.3.0, `http-server-backend-async` 0.5.0: `request-peer-closed-p` (#147).
- `http-server-protocol` 0.15.0: `request-header` (#145).
- `http-server-backend-hunchentoot` 0.10.1: over TLS, `:read-timeout` ends silent clients and slow handshakes, 408 for a stopped body, `stop` ends idle workers (#140, security). On Windows the read timeout works over cleartext too (#144).
- `http-server-backend-async` 0.4.1: over TLS, 408 for a stopped body (#141); no close_notify after a late app error (#137).
- `http-server-backend-woo` 0.10.1: needs woo 0.12.3: close_notify at the end of a TLS connection (#137), no chunks for an HTTP/1.0 client (#138).
- `http-server-http1` 0.2.1: `serve-connection` returns `:aborted` after a late app error (#137).
- `http-server-protocol` 0.14.0: `connection-close-p` (#130), `request-body-timeout` and `make-request-body-stream` (#132).
- `http-server-http1` 0.2.0: `:read-timeout-p` on `serve-connection`, 408 for a stopped body (#132); 400 for a bad target or Host, absolute-form replaces Host (#108).
- `http-server-backend-async` 0.4.0: both of these.
- `http-server-backend-http2` 0.13.0: `host` in the env comes from `:authority`, a differing or missing name is 400, `:server-port` is the listener's (#134, security); `:path` must be a path (#108); 408 on the cleartext listener (#132).
- `http-server-backend-hunchentoot` 0.10.0: `:read-timeout` on `make-hunchentoot-backend`, 408 for a stopped body (#132); `:server-port` is the listener's (#134).
- `http-server-backend-woo` 0.10.0: a streamed reply closes the connection when the client asked for it (#130); `:server-port` is the listener's (#134).
- `http-server-backend-async` 0.3.1, `http-server-backend-http2` 0.12.2: stop and wake run with the loop's owner (#135); cleartext reads go through io-socket deadlines (#139).
- `http-server-protocol` 0.13.0: `with-request-span`, `note-response-status`, `log-app-error`, `log-refused-request`, `log-server-event` (#128). Depends on log-protocol and telemetry-protocol. `:log` NIL means the global log-protocol backend.
- `http-server-http1` 0.1.0: new system, the HTTP/1.1 connection code of the async backend (#97).
- `http-server-backend-http2` 0.12.1: compiles without a warning (0.12.0: `+logger+` used before its definition).
- `http-server-backend-http2` 0.12.0: cleartext listener (#97), request span and log lines, 413 and 501 included (#128), `:read-timeout` (#62).
- `http-server-backend-hunchentoot` 0.9.0, `http-server-backend-woo` 0.9.0: request span, log-protocol lines (#128).
- Hunchentoot, Woo, async: with a client CA, a client that resumes its TLS session is served; its handshake failed. The context comes from `cl-stack-ssl:make-tls-server-context` (3.5.9.30) (#112).
- `http-server-backend-async` 0.3.0: on `http-server-http1` and the shared span and log forms (#128, #97).
- `http-server-protocol` 0.12.0: new exports `response-body-length` (#123) and `wait-until-stopped` (#125).
- `http-server-backend-hunchentoot` 0.8.0: `HEAD`, a missing file, `:background nil`, short bodies, replies without a body, odd escapes and method case as under "Response errors" (#123, #127, #125, #116). A list body goes out with its `Content-Length`, not chunked. `:ssl-cert` without `:ssl-key` (or the reverse), and a client CA without both, are start errors; they gave a plaintext server (#124). Windows, through usocket 0.9.0.6: a port in use is refused for a wildcard bind too (#105), a child process does not keep the port (#121), a restart under a redialling client answers (#115), `stop` ends idle keep-alive workers (#120).
- `http-server-backend-woo` 0.8.0: `HEAD` gets the head only (#123); a missing file is a 500 with a body (#127); a list body has a `Content-Length`, a reply without a body is complete (#116).
- `http-server-backend-http2` 0.11.0: `HEAD` (#123), a missing file (#127), `:background nil` (#125), `:protocol` (#126); a refused request leaves http2's stream table (#62). Needs http2 2.2.7, whose client sends the query (#118).
- `http-server-backend-async` 0.2.1: log lines name `HTTP-SERVER-BACKEND-ASYNC` as the logger in every application (#122).
- `http-server-protocol` 0.11.0 (breaking): one running flag, the `running-p` accessor; `server-running-p` and `mark-running` are gone (#88). `http-server-not-running` is gone: it was never signalled (#95). One `cause` slot on `http-server-error`, reader `http-server-error-cause`; `route-error-cause` and `request-body-cause` are gone, and reports come from the slots (#90). `router-app` answers through the exported generic `routing-error-response (condition env)` (#84).
- `http-server-backend-hunchentoot` 0.7.0: no `Server` header naming the software (#111). A list body may hold octet vectors; HEAD keeps the app's `Content-Length`; a string `Content-Length` is accepted (#107). On Windows a port in use on the same address is a bind error, not a second listener; a wildcard bind over a specific one is refused from 0.8.0 on (#105).
- `http-server-backend-woo` 0.7.0: list bodies with octet vectors, HEAD `Content-Length`; the app's header list is no longer changed in place (#107).
- `http-server-backend-async` 0.2.0: HEAD keeps the app's `Content-Length` (#107); repeated `Content-Length` is refused by http-protocol 0.13.0, the local check is gone (#104). Logs through log-protocol 0.1.4 with the peer, method, target and trace in context; one `warn` line per refused request; a telemetry-protocol 0.5.0 span per request (#113).
- `http-server-backend-http2` 0.10.0: a list body may hold octet vectors (#107). `:path-info` is percent-decoded as on the async backend (lenient, `+` stays; the query and `:request-uri` stay raw; encoding-protocol 0.22.0) (#114). Needs http-server-protocol 0.11.0 (`running-p`).
- `http-server-backend-http2` 0.9.1: needs http2 2.2.4: STOP no longer interrupts the listener, so a server stopped right after it started no longer leaves an OpenSSL lock held and hangs the next TLS server (#93).
- `http-server-backend-async` 0.1.2: `:remote-addr` / `:remote-port` are the client's (io-socket 0.15.0 peer readers, text through ip-protocol) (#106). `:path-info` is percent-decoded (encoding-protocol, lenient: a bad escape stays as sent; `+` stays); the query string stays raw. A client that goes away mid-reply is logged as `connection closed: …`, not as an app error (#98). Mutual TLS tests for the async backend, required and optional per route (#99).
- `http-server-backend-async` 0.1.1: needs cl-stack-ssl >= 3.5.9.16 (`cl+ssl-error`); an older installed copy no longer passes the load (#102).
- `http-server-backend-async` 0.1.0: new first-party HTTP/1.1 backend, `make-async-backend (&key ssl-client-ca ssl-client-verify max-workers read-timeout)` (defaults 100 workers, 20 s). One task per connection on event-backend-libuv, keep-alive, pipelining, chunked streaming, TLS through cl-stack-ssl; over `max-workers` new connections wait in the listen backlog. Needs http-protocol 0.12.0. Not yet: `:remote-addr` / `:remote-port` (NIL, egao1980/io-protocol#82), decoded `:path-info` (#98), mutual TLS test and default-backend decision (#99). Hunchentoot stays the default (#49).
- `http-server-protocol` 0.10.0: `request-media-type-p`; `:require-type` on `request-body-octets` / `request-body-text` signals `request-body-unsupported-media-type` (415, restart `continue`) before the body is read (#64).
- `http-server-backend-http2` 0.9.0: http2 is a declared dependency (`http2/server/threaded` 2.2.3) and the backend uses its exported symbols only: no `find-symbol`, `eval` or load at run time (#50, #87). The TLS context outlives the connection threads: a connection accepted as STOP ran faulted in `SSL_new` (#92). An `:authority` with an empty port (`host:`) is port 443, not a 500 (#83).
- `http-server-backend-hunchentoot` 0.6.5: a NIL body on 204 / 304 sends the head only, with no warning (#81); STOP ends idle keep-alive workers (#80); locks through concurrency-protocol.
- `http-server-backend-woo` 0.6.5: calls `clack.handler.woo:run` directly (#50).
- `http-server-protocol` 0.9.1: every exported condition prints with no initargs; the root report printed itself (#82). The unused bordeaux-threads dependency is gone (#89).
- `http-server-backend-woo` 0.6.4: `server-host` and `server-port` return the address and port the OS bound, as the other backends do (#75).
- `http-server-backend-hunchentoot` 0.6.4: a response that fails after its head closes the connection with no last chunk on Hunchentoot 1.3.1.1 too, which ended the chunked body as if complete (#76).
- `http-server-backend-hunchentoot` 0.6.4, `http-server-backend-http2` 0.8.2: `server-host` and `server-port` return the address and port the OS bound; with `:port 0`, `server-port` stayed 0 (#75).
- `http-server-protocol` 0.9.0: `:client-cert :required` on a mount of a router covers its routes (they were served without a certificate); `match-client-cert` (#56).
- `http-server-backend-woo` 0.6.3 requires Woo 0.12.2. Repeated `Content-Length` fields, even identical ones, get a single 400 response and the connection closes before the application runs (#63).
- `http-server-backend-hunchentoot` 0.6.2: a request with both `Content-Length` and `Transfer-Encoding`, more than one `Content-Length`, a length that is not plain digits, or a header name with whitespace gets 400 and the connection closes; the app is not called (#57, RFC 9112 6.3). Hunchentoot / Clack internals listed in one place and checked at load; `.asd` asks for Hunchentoot 1.3.1 and clack-handler-hunchentoot 0.5.0 (#60).
- `http-server-backend-http2` 0.8.1 applies the request body limit only to requests. After Extended CONNECT dispatch, WebSocket DATA frames pass through without counting toward the limit (#69).
- `http-server-backend-http2` 0.7.0: `:max-request-body-bytes` on `make-http2-server-backend` (default `*max-request-body-bytes*`): past it the stream gets 413 and `RST_STREAM`, nothing more is buffered and the app does not run (#58). A method other than GET, HEAD, POST, PUT, DELETE, PATCH, OPTIONS, CONNECT, TRACE gets 501 and is not interned (#59).
- `http-server-protocol` 0.7.0: `:client-cert :required` on routes and mounts (403 problem+json), `env-client-cert`, `client-cert-verified-p`, `route-client-cert` (#42).
- `http-server-backend-http2` 0.6.0: request bodies: `:raw-body`, `:content-length`, `:content-type` (#41); `:remote-addr` / `:remote-port`; `:ssl-client-ca` / `:ssl-client-verify`, peer certificate in the env (#42). Needs http2 >= 2.1.19, cl-stack-ssl >= 3.5.9.10.
- `http-server-backend-woo` 0.6.1: needs woo 0.12.1 (egao1980/woo, O_NONBLOCK fix: no reply after a read that filled the buffer, #43) and fast-http 0.3.1 (a request pipelined after a chunked body, #36). Test client: `status-line` waits again after an early `wait-for-input` return (flaky burst test, #45).
- `http-server-backend-woo` 0.6.0: `:ssl-client-ca` / `:ssl-client-verify`, peer certificate in the env (#42).
- `http-server-backend-hunchentoot` 0.6.1: TLS: a connection that ends after a response (Connection: close) sends close_notify; clients no longer see "unexpected eof" (#38).
- `http-server-backend-hunchentoot` 0.6.0: a chunked `:raw-body` ends at the last chunk (a read past it blocked) (#41); `:ssl-client-verify :optional`, peer certificate in the env (#42).

- `http-server-backend-hunchentoot` 0.5.0: `:ssl-client-ca` (mutual TLS); loads cl-stack-ssl first, so Hunchentoot's cl+ssl uses the stack's OpenSSL.

- `http-server-protocol` 0.6.0: `query-params` and `bad-query-string`; `router-app` answers a `bad-query-string` from the handler with 400 (#34).
- `http-server-backend-hunchentoot` 0.4.0: an unread request body no longer becomes the next request (drained up to `*unread-body-drain-limit*`, else the connection closes); the app's `Connection: close` closes the connection (#35).
- `http-server-backend-woo` 0.5.1: the app's `Connection: close` closes the connection and is the only Connection header (#35).
- `http-server-backend-http2` 0.5.1: HTTP/1.1 connection headers (`Connection`, `Keep-Alive`, `Transfer-Encoding`, `Upgrade`, `Proxy-Connection`) from the app are not sent (#35).

- `http-server-protocol` 0.5.2: `url-build-error` reads `"abc" is not a valid value for :ID (converter int)` (0.5.1 wrote "an uuid") (#31).
- `http-server-protocol` 0.5.1: a `router-app` under a prefix keeps per-segment decoding (#30); condition reports name the template / method, `route-mount` prints its namespace and prefix, "an int" (#31).
- `http-server-backend-hunchentoot` 0.3.1: a bad percent escape in the path or query reaches the app with the raw `:request-uri` (the router answers 400); no more Hunchentoot HTML 400 and HANDLER-DONE log line (#29).
- `http-server-protocol` 0.5.0: named routes: `make-router`, `add-route`, `mount`, `match-route`, `url-for`, `router-app`, `map-routes`, typed converters, Werkzeug parity tests (#15). Depends on encoding-protocol (percent-encoding).
- `http-server-protocol` 0.4.0: `:log` on `serve` / `backend-make-server`, `server-log` (#25). Backends need it: hunchentoot 0.3.0, woo 0.5.0, http2 0.5.0.
- `http-server-backend-hunchentoot` 0.3.0: `:backlog` → `:listen-backlog`; worker cap on `make-hunchentoot-backend` (#26).
- `http-server-backend-woo` 0.5.0: an app error or bad list body before the head gets a `text/plain` "Internal Server Error" 500, like the other backends (Woo's own had an empty body) (#25); `:backlog` (#26); TLS: `:ssl-cert` + `:ssl-key` serve TLS, one without the other (or a `:woo-no-ssl` build) is an `http-server-start-error` before binding (#23); `start` binds in the caller (bind failure → `http-server-bind-error`), a loop that dies at start fails `start`, `running-p` is false after any loop exit, foreground `start` returns after `stop` (#24).
- `http-server-backend-http2` 0.5.0: `http2-server-log` exported; http2's connection lines go to the server's log, not stdout (#25); `:backlog` (#26).
- `http-server-backend-hunchentoot` 0.2.0: own Clack response writer, bad chunks abort (#18); no "Wake-for-shutdown connect failed" on stop (#20).
- `http-server-backend-woo` 0.4.0: response-error contract (#19); tests in `http-server-backend-woo/tests`.
- `http-server-backend-http2` 0.4.0: response-error contract with `RST_STREAM` (#19); fixes plain requests (dispatch was called with a bad keyword and killed the connection thread); streaming writer keeps the stream open until `:close`; string chunks are UTF-8.
- `http-server-protocol` 0.3.0, `http-server-backend-woo` 0.3.0, `http-server-backend-http2` 0.3.0: each published from its own `.asd` (one system per image). Old 0.2.0 tags were multi-system images of the http2/woo backends (#13).
- `http-server-backend-hunchentoot` 0.1.1: late body errors abort the connection; empty bodies stay empty (#16).

## License

MIT — see [LICENSE](LICENSE).
