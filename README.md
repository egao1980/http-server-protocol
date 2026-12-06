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

HTTP/2 app errors go to `http2-server-log` (a stream; default `*error-output*`).

## Changes

- `http-server-backend-hunchentoot` 0.2.0: own Clack response writer, bad chunks abort (#18); no "Wake-for-shutdown connect failed" on stop (#20).
- `http-server-backend-woo` 0.4.0: response-error contract (#19); tests in `http-server-backend-woo/tests`.
- `http-server-backend-http2` 0.4.0: response-error contract with `RST_STREAM` (#19); fixes plain requests (dispatch was called with a bad keyword and killed the connection thread); streaming writer keeps the stream open until `:close`; string chunks are UTF-8.
- `http-server-protocol` 0.3.0, `http-server-backend-woo` 0.3.0, `http-server-backend-http2` 0.3.0: each published from its own `.asd` (one system per image). Old 0.2.0 tags were multi-system images of the http2/woo backends (#13).
- `http-server-backend-hunchentoot` 0.1.1: late body errors abort the connection; empty bodies stay empty (#16).

## License

MIT — see [LICENSE](LICENSE).
