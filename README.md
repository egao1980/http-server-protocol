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

Hunchentoot backend: since 0.1.1 (#16).

## Changes

- `http-server-protocol` 0.3.0, `http-server-backend-woo` 0.3.0, `http-server-backend-http2` 0.3.0: each published from its own `.asd` (one system per image). Old 0.2.0 tags were multi-system images of the http2/woo backends (#13).
- `http-server-backend-hunchentoot` 0.1.1: late body errors abort the connection; empty bodies stay empty (#16).

## License

MIT — see [LICENSE](LICENSE).
