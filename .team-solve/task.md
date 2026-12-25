---
system: mcp-backend-streamable-http
test-system: mcp-backend-streamable-http/tests
brief: ../cl-stack/docs/capabilities/mcp.md
---

# mcp-backend-streamable-http 0.8.0: the client reads SSE as it arrives (#11)

Issue: https://github.com/egao1980/mcp-backend-streamable-http/issues/11
Brief: section "Streamable HTTP client: SSE as it arrives, GET stream, legacy HTTP+SSE (mcp-backend-streamable-http 0.8.0, locked)" of `docs/capabilities/mcp.md` in egao1980/cl-stack (main). The rules there are locked.

Sealed tests: `tests/stream-test.lisp` (11 cases, 9 fail on the stubs). The other test files stay green; `legacy-405-is-transport-unsupported` was removed by this contract on purpose.

Implement, in `src/backend.lisp`:

1. POST responses read with `:want-stream t`; SSE events routed one by one (`sse-protocol:make-sse-reader`), server requests answered while the stream is open, reading stops at the call's response (close the body). Whole bodies (string / octets) still work, for the loopback backend in `tests/client-test.lisp`.
2. The GET stream: replace the stubs `server-stream`, `open-server-stream`, `close-server-stream`, `server-stream-open-p` (exported already) with the real thing: a reader thread on concurrency-protocol, closing the body stops it without waiting for the server.
3. Legacy HTTP+SSE (2024-11-05): POST 405 / 404 before the first success → GET probe → `endpoint` event → `transport-kind` `:sse`; POST to the endpoint, responses matched by id from the stream; `rpc-protocol:rpc-close` on the transport closes it. No endpoint after a 405 → `mcp-transport-unsupported` as before.

Also: version 0.8.0 in the `.asd`, README section (Client 0.8.0), no new third-party dependencies, conditions per the brief. Stack only: http-backend-async through http-protocol, sse-protocol, concurrency-protocol.

Notes for the run:
- One cl-repo / sbcl process at a time (the 16 GB Mac). The suite takes about 10 s; the stream tests use real sockets on port 0.
- The test servers are in the test file (`%streaming-app`, `%get-stream-app`, `%legacy-sse-app`); they were checked by hand against raw `http:request :want-stream t` calls before sealing.
