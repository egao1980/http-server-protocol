---
system: http-server-backend-http2
test-system: http-server-backend-http2/tests
brief: README.md
---

# h2c on the http2 backend (egao1980/http-server-protocol#97)

Implement the README section "h2c (#97, contract)". Locked decisions there stay locked.

- With neither `:ssl-cert` nor `:ssl-key`, `start` on an `http2-server` opens a cleartext listener. One of the two alone still signals `http-server-start-error`.
- On that listener: a connection that opens with the HTTP/2 preface is served by http2 (the same connection and stream classes as the TLS path); any other connection is HTTP/1.1, same app, same contract.
- `:url-scheme "http"`, `:remote-addr` / `:remote-port` of the client in the env.
- Public symbols only. `http2/server:detached-threaded-dispatcher` is not exported today (http2 2.2.3): add the export in egao1980/http2 and release before using it, or find another public path.
- HTTP/1.1 through `http-protocol`'s exported codec or an existing backend of this repo; no hand-written HTTP/1.1 parser.
- Bump `http-server-backend-http2` to 0.10.0 (new behaviour); README "Changes" line.

Tests: `tests/h2c-test.lisp` (sealed). Existing tests stay green.
