# http-server-protocol

CLOS HTTP **server** lifecycle for [cl-stack](https://github.com/egao1980/cl-stack). Apps are **Clack** functions.

| System | Role |
|--------|------|
| `http-server-protocol` | `serve` / `start` / `stop` / `with-server`; named routes (`make-router`, `add-route`, `mount`, `url-for`, `router-app`) |
| `http-server-backend-hunchentoot` | **Default** — Windows + Unix |
| `http-server-backend-woo` | Unix / libev (call `use-woo-backend`) |
| `http-server-backend-http2` | HTTP/2 + TLS via zellerin `http2` (this repo; requires `:ssl-cert` / `:ssl-key`). **0.2.0** advertises `SETTINGS_ENABLE_CONNECT_PROTOCOL` and dispatches RFC 8441 Extended CONNECT on `END_HEADERS` (stream stays open after 200). |

Brief: [`cl-stack/docs/capabilities/http-server.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/http-server.md).

```lisp
(asdf:load-system "http-server-backend-hunchentoot")

(defun app (env)
  (declare (ignore env))
  '(200 (:content-type "text/plain") ("ok")))

(stack-http-server:with-server (s #'app :port 8080)
  …)
```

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
- `router-app` responses: 404, 405 with `Allow`, 308 with `Location` (query kept), 400 for a bad escape. `:not-found` swaps the 404 app; `:on-match` is called with `(env match)` before the handler (for example to set the middleware `:route` request property to `match-template`).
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

- A chunk that is not a string or octet vector counts as an app error at that point (#18). A list body with a non-string element fails before the head: `500`.

| Backend | Since | Late failure |
|---------|-------|--------------|
| Hunchentoot | 0.2.0 (#16, #18) | connection closed, no last chunk |
| Woo | 0.4.0 (#19) | connection closed after the queued bytes, no last chunk |
| HTTP/2 | 0.4.0 (#19) | `RST_STREAM` `INTERNAL_ERROR` on that stream; the connection stays up |

HTTP/2 app errors go to the server's `:log` (below).

## Unread request body, Connection: close

An app may answer without reading the request body (an early 413, a 404). The next request on that keep-alive connection must not start in the leftover bytes (#35).

| Backend | Unread body | App's `Connection: close` |
|---------|-------------|---------------------------|
| Hunchentoot | up to `*unread-body-drain-limit*` (64 KiB) is read and dropped, the connection stays; a bigger rest closes it (the head says `Connection: close` when the size is known), after reading up to `*unread-body-discard-limit*` (16 MiB) so a client still sending gets the reply | sent once; the connection closes after the reply |
| Woo | Woo reads the whole body before the app runs | sent once; the connection closes after the reply |
| HTTP/2 | each stream frames its own body: nothing leaks | dropped (connection headers are not allowed on HTTP/2); the stream ends as usual |

Known gap: on Woo a request pipelined right after a chunked body gets no reply (#36).

## Query string

`(query-params env)` → `(("a" . "1") ("b" . "x y") ("a" . "2"))`: the `:query-string` as an alist in wire order, repeated keys kept (#34). Pairs split on `&` (`;` is a plain character, as in Python 3.10+ `parse_qsl`), `+` is a space, escapes decode as UTF-8, a key without `=` gets `""`, empty pieces are dropped. A bad escape or bad UTF-8 signals `bad-query-string` (a `routing-error`; restart `use-value`); `router-app` answers it with 400.

## Log, backlog, worker cap

`serve` / `backend-make-server` keys, same on every backend:

- `:log` — stream for the server's log lines; `server-log` reads it. NIL keeps the backend default.
  - Hunchentoot: the acceptor's message log (default `*error-output*`).
  - Woo: vom output of the server's loop thread (default `vom:*log-stream*`).
  - HTTP/2: app errors and http2's own lines (`starting`, `Connected`, `Disconnected`); default `*error-output*`. `http2-server-log` is the same slot. Needs http2 ≥ 2.1.14 (older ones print the connection lines to stdout).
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

## Mutual TLS (Hunchentoot)

`:ssl-client-ca` on `make-hunchentoot-backend` (0.5.0): the server asks each
TLS client for a certificate and refuses the handshake without one from that
CA file. The context gets cl-stack-ssl's TLS defaults.

```lisp
(serve #'app :port 8443 :ssl-cert "server.crt" :ssl-key "server.key"
             :backend (make-hunchentoot-backend :ssl-client-ca "clients-ca.crt"))
```

## Changes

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
