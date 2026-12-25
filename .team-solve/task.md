---
system: http-server-protocol
test-system: http-server-protocol/tests
brief: README.md
---

# Request media type check (egao1980/http-server-protocol#64)

Implement the README section "Media type check (#64)" in `src/body.lisp` and
`src/conditions.lisp`:

- `request-media-type-p (env pattern)`;
- `:require-type` on `request-body-octets` and `request-body-text`;
- condition `request-body-unsupported-media-type` (415) with its readers and
  a `continue` restart around the signal.

The exports are already in `src/package.lisp`. Sealed tests:
`tests/media-type-test.lisp`. All other tests stay green.

Also, after verify (not part of the sealed run): bump `http-server-protocol`
to 0.10.0 (new API), add a README "Changes" line, and file the migration of
`%json-content-type-p` on rpc-backend-http, rpc-backend-sse and
mcp-backend-streamable-http.
