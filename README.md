# http-server-protocol

CLOS HTTP **server** lifecycle for [cl-stack](https://github.com/egao1980/cl-stack). Apps are **Clack** functions.

| System | Role |
|--------|------|
| `http-server-protocol` | `serve` / `start` / `stop` / `with-server` |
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

## Changes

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
