# mcp-backend-streamable-http

Streamable HTTP backend for [`mcp-protocol`](https://github.com/egao1980/mcp-protocol). POST JSON-RPC; `Accept: text/event-stream` wraps the JSON body as an SSE `message` event. DELETE ends a session. The server answers GET with 405; the client reads a GET stream when a server offers one (0.8.0).

Client POSTs send `MCP-Protocol-Version`, `Mcp-Method`, and `Mcp-Name`.
`Mcp-Name` is the tool/prompt name or resource URI for `tools/call` /
`prompts/get` / `resources/read`. Legacy servers that return `Mcp-Session-Id`
are echoed on later requests. An `Mcp-Name` that is not plain visible ASCII (a tool
`wörk`) is sent as `=?base64?d8O2cms=?=` and decoded by the server (0.9.0). Dual-era: modern `2026-07-28` and legacy
`2025-11-25`.

Server MUST-gaps:

- `Host` not one of the server's names, or `Origin` not one of them → **403** (0.5.0, below; since 0.5.1 the guard is `middleware-cors:wrap-origin-guard`).
- A body that is not a JSON-RPC 2.0 request object → **400** with `-32700` (not JSON) or `-32600` (batch, scalar, `jsonrpc` not `"2.0"`, non-string `method`, bad `id` or `params`); the checks are `rpc-protocol-json:classify-request` (0.5.1). Batches are not taken. Any other server fault → `-32603` "internal error", its text kept on the server (`rpc-protocol-json:encode-condition-response`). Client side: a reply of any other shape signals `rpc-error` (`rpc-protocol-json:response-result`).
- A POST whose `Content-Type` is not `application/json` (missing included) → **415** (0.6.0, `http-server-protocol:request-body-text :require-type`, http-server-protocol 0.10.0). Breaking: in-process callers must put `:content-type` in the env.
- Header/body mismatch → JSON-RPC **`-32020` HeaderMismatch**, HTTP **400**. Values compare exactly, case included (0.9.0). A 2026-07-28 request (its `_meta` or its `MCP-Protocol-Version` header says so) must have all three headers (`Mcp-Name` for the three methods above); one that is missing is a mismatch too. Requests of older versions need none, notifications neither.
- Notification POST (no JSON-RPC `id`) → **202** empty body; one the server cannot take → **400**, the error body without an `id` (0.9.0).
- Error statuses (0.9.0): unsupported protocol version (`-32022`) → **400**. On 2026-07-28 requests, unknown method (`-32601`) → **404**, missing client capability → **400**. Older versions keep 200 for these two. Everything else is a 200 with the JSON-RPC error.
- Notifications sent before a request fails come first in the SSE answer, then the error (0.9.0).
- Server notifications sent while a request runs (`send-progress`, `mcp-log`) come before the response as SSE `message` events when the client accepts `text/event-stream`. Since 0.9.0 each one goes out at once (Streaming answers, below). With a JSON response they are dropped. The server has no GET stream, so its notifications outside a request (resource updates) are not delivered over HTTP; the client takes them from servers that offer one (Client 0.8.0).

```lisp
(asdf:load-system "mcp-backend-streamable-http") ; app, client and server
(mcp-backend-streamable-http:use-streamable-http-mcp-backend)

;; Clack app (no live server required for tests)
(mcp-backend-streamable-http:make-mcp-app
 (make-instance 'mcp-protocol:mcp-server))

;; serve
(mcp-protocol:mcp-serve server :host "127.0.0.1" :port 8080)

;; client
(mcp-protocol:mcp-connect :url "http://127.0.0.1:8080/" :probe t)
```

## Client (0.4.0)

- `:headers` (alist or hash table of strings, e.g. `(("Authorization" . "Bearer …"))`) go on every POST after the MCP headers. A header that names an MCP header (`Content-Type`, `Accept`, `MCP-Protocol-Version`, `Mcp-Method`, `Mcp-Name`, `Mcp-Session-Id`) is dropped.
- In an SSE response, the server's notifications go to the client's handlers (mcp-protocol 0.4.0 `mcp-client-handle-notification`: list_changed, log, progress, the notification hook), in order, before the call returns. The server's requests (ping, `roots/list`, sampling, elicitation) go to `mcp-client-handle-request`, and the answer is POSTed back. `backend-mcp-connect` takes the client's `:roots :sampling-handler :elicitation-handler :log-handler :log-level :trace-context :progress-handler :on-tools-changed :notification-hook`. Since 0.8.0 the stream is read as it arrives (below).
- `mcp-transport-unsupported` (an `mcp-error`; readers `-url`, `-transport` → `:sse`, `-status`) before the first successful response: HTTP 405 to the POST and no `endpoint` event on the GET probe, or an `endpoint` event in a 2xx POST answer. Since 0.8.0 a legacy server with an `endpoint` event is spoken (below).

```lisp
(handler-case
    (mcp-protocol:mcp-connect :url "https://mcp.example/mcp"
                              :headers '(("Authorization" . "Bearer tok"))
                              :on-tools-changed (lambda (client) (declare (ignore client)) …)
                              :probe t)
  (mcp-backend-streamable-http:mcp-transport-unsupported (c)
    (format t "~a~%" c)))
```

## Client (0.8.0)

- **POST streams.** Every POST asks for `:want-stream t`. An SSE answer is read event by event (`sse-protocol:make-sse-reader`): a notification goes to the client's handlers, a server request is answered by POST at once, while the stream stays open. At the response with the call's id the body is closed and the call returns; later events are not waited for. A stream that ends without it → `rpc-error` "no JSON-RPC response". A JSON answer, or a backend that returns a whole body, is read whole as before.
- **GET stream.** `(open-server-stream client)` → a `server-stream`, or NIL when the server answers the GET with 405. The GET carries `Accept: text/event-stream`, `MCP-Protocol-Version`, `Mcp-Session-Id` and the caller's `:headers`. A reader thread (concurrency-protocol, "mcp-http-server-stream") routes its events: notifications to the client's handlers, requests answered by POST. `server-stream-open-p` is true while it runs. `(close-server-stream s)` closes the body and joins the reader, without waiting for the server; a second call does nothing. The reader thread uses the opener's `http-protocol:*http-backend*`, `*http-client*` and `event-protocol:*event-backend*`.
- **Legacy HTTP+SSE (2024-11-05).** Before the first success, a POST answered 405 or 404 makes the client GET the URL (0.9.0: not when the body is a JSON-RPC error, that is signalled). When the first event is `endpoint`, its data is resolved against the URL (query kept) and the transport speaks HTTP+SSE: messages are POSTed to the endpoint, responses come on the GET stream and are matched by id, the failed request is sent again. `(transport-kind transport)` → `:sse` (else `:streamable-http`). `rpc-protocol:rpc-close` on the transport closes the stream and its reader. `:timeout` bounds the POST and the wait for the response (`rpc-protocol:rpc-timeout`); the stream's end fails the waiting calls (`rpc-protocol:rpc-transport-error`). No `endpoint` after a 404 → the original HTTP error.
- An `endpoint` on another origin (scheme, host or port) is refused before any POST (0.8.1): `mcp-cross-origin-endpoint`, an `mcp-error` with `mcp-cross-origin-endpoint-url` and `-endpoint`. The 2024-11-05 spec puts it on the same origin; elsewhere it would get your `:headers`, `Authorization` included.
- A legacy endpoint's non-2xx answer with a JSON-RPC error body signals that error, like the streamable path (0.8.1). A reader that died of an error (not the connection's end) makes the first `close-server-stream` / `rpc-close` signal `rpc-protocol:rpc-transport-error` naming it.
- Handlers run on the thread that reads the stream: a slow `:on-request` holds the events behind it. On a legacy transport a handler cannot wait for a response on its own stream (`rpc-transport-error`).
- Not yet: reconnects, `Last-Event-ID` resumption.

```lisp
(let* ((client (mcp-protocol:mcp-connect :url "http://127.0.0.1:8080/mcp" :probe t
                                         :on-tools-changed (lambda (c) (declare (ignore c)) …)))
       (stream (mcp-backend-streamable-http:open-server-stream client)))
  (unwind-protect (… work …)
    (when stream (mcp-backend-streamable-http:close-server-stream stream))))

;; done: end the session (and a legacy server's stream)
(rpc-protocol:rpc-close (mcp-protocol:mcp-client-transport client))
```

## Tool parameters in headers (0.9.0)

A tool of a 2026-07-28 server may mark a parameter with `x-mcp-header` in its `inputSchema`, so gateways can route on it:

```lisp
(mcp-protocol:make-mcp-tool
 "execute_sql"
 :input-schema (mcp-protocol:json-object
                "type" "object"
                "properties" (mcp-protocol:json-object
                              "region" (mcp-protocol:json-object
                                        "type" "string" "x-mcp-header" "Region")))
 :handler #'execute-sql)
;; (call-tool client "execute_sql" {region: "us-west1"}) → Mcp-Param-Region: us-west1
```

- **Client.** `list-tools` remembers the marks; `call-tool` sends one `Mcp-Param-*` header per marked argument that is there and not null (integers in decimal, `true` / `false`, Base64 for text that is not plain ASCII). A call before `list-tools`, or after the definition changed, is refused by the server; the client then reads `tools/list` and sends it once more. An integer of 2^53 or more in a marked parameter is an error.
- A tool with an invalid mark (not a header name, there twice, on a `number` or an object, below `items`, `oneOf`, `$defs` …) is left out of `list-tools`, with a warning in the log.
- **Server.** A modern `tools/call` whose `Mcp-Param-*` header is missing, malformed, different from the argument, or without one → `-32020`, HTTP 400. Integers compare as numbers (`42.0` is `42`).
- `:headers` cannot set `Mcp-Param-*`. Older protocol versions neither send nor check them.

## Client sessions (0.9.0)

- A 404 to a request that carried `Mcp-Session-Id` signals as before and forgets the id: `(mcp-protocol:mcp-initialize client)` on the same client opens a new session, its handlers kept. `initialize` never carries an id.
- `(rpc-protocol:rpc-close transport)` ends the session on the server with a DELETE (10 s at most; a refusal or a network error is ignored), then closes the legacy stream if there is one. Close a client when done, or its session stays until the server's idle timeout.
- A handler for a server request (sampling, elicitation) that signals an `rpc-error` answers with it; any other error answers "internal error", its text kept on the host.

## Server: Host, Origin, sessions (0.5.0)

- **Host / Origin (DNS rebinding).** The `Host` header must be `localhost`, `127.0.0.1` or `[::1]` at the bound port, or a name in `:allowed-hosts` (`"name"` = at the bound port, `"name:port"` exact). Names and ports compare exactly, no prefixes. A missing or malformed `Host` is refused. An `Origin`, when sent, must name an allowed host too; `:allowed-origins` replaces that rule with an exact list. `:allowed-hosts :any` drops the Host check (a proxy checks it); `Origin` must then match `Host`.
- **Sessions** (mcp-protocol 0.8.0). A successful `initialize` answers `Mcp-Session-Id`; requests that carry it run in that session (`mcp-protocol:*mcp-session*`): subscriptions, log level, protocol version. Unknown or expired id → **404**. `DELETE` with the id → **204**, state dropped. Idle for `:session-timeout` seconds (3600; NIL = never) → dropped. A request without an id runs in a session of its own, so clients never share state. Ids come from `:session-id-function`; the default draws from secrets-protocol's CSPRNG and returns NIL (stateless server) when no secrets backend is installed. Capped by the server's `:max-sessions`.
- `mcp-serve` / `backend-mcp-serve` take `:allowed-hosts :allowed-origins :authenticate :principal-test :session-id-function :session-timeout`, like `make-mcp-app`, and return the `http-server-protocol` server (`server-port`, `stop`; `:port 0` picks a free port). They serve on `http-server-protocol:*http-server-backend*`, or on **http-server-backend-async** (a declared dependency) when that is NIL (0.7.0). Nothing is loaded at run time. 0.7.0 drops the `/hunchentoot` subsystem and `mcp-http-server-required`: to serve on Hunchentoot, load `http-server-backend-hunchentoot` and bind `*http-server-backend*`.

```lisp
(mcp-protocol:mcp-serve server :host "0.0.0.0" :port 8080
                               :allowed-hosts '("mcp.internal.example"))
```

## Server: streaming answers (0.9.0)

- `mcp-serve` sends a notification the moment the handler does, when the client accepts `text/event-stream` and the HTTP server can stream (`:clack.streaming` in the env; http-server-backend-async, Hunchentoot, Woo). The first one opens the 200, the response closes it. A request without notifications is answered as before, with its own status.
- SSE answers carry `X-Accel-Buffering: no`, so nginx passes events on.
- What the handler sends after the client went away is dropped. Whether the request is cancelled too: next section.
- `make-mcp-app` does this with `:stream t`. It is off by default there: the app then returns a function, and the handler runs when the server calls it, after your code around the app has returned. Special variables you bind around `(funcall app env)` are not bound in the handler, and a caller that reads the list body must call the function. Without it all events come with the response.

## Server: cancelled requests (0.10.0)

- `notifications/cancelled` cancels the token of the running request with that id (`mcp-protocol:mcp-request-cancelled-p`, `check-mcp-cancelled`, `*mcp-cancel-token*`; mcp-protocol 0.12.0).
- Only within one `Mcp-Session-Id`. A request without a session cannot be cancelled this way: two clients may use the same id.
- **A client that hangs up (0.11.0, #46)** follows the request's protocol version:
  - 2026-07-28: the connection's end cancels the request ("The server MUST treat a client disconnect as cancellation of that request"). Seen within 0.2 s on http-server-backend-async 0.5.0; on other HTTP servers when a notification cannot be sent. Nothing more is sent for it.
  - 2025-11-25: it does not ("Disconnection SHOULD NOT be interpreted as the client cancelling its request"); the client sends `notifications/cancelled`.
  - Cancelling is cooperative: a tool that never looks at its token runs to its end.

## Server: caller authentication (0.7.0)

- `:authenticate` on `make-mcp-app` / `mcp-serve`: a function of the Clack env → a principal, or NIL → **401** with `WWW-Authenticate: Bearer`. Checked after the Host / Origin guard, before the session and the body. Without it every caller is anonymous.
- Handlers (tools, resources, prompts) read the principal as `rpc-protocol:*rpc-principal*` (rpc-protocol 0.3.0, as in rpc-backend-http and a2a-protocol). Never take it from the request payload.
- A session serves only the principal that opened it; another principal with that `Mcp-Session-Id` gets **404**, as for an unknown id.
- `:principal-test` (0.9.0, default `equal`): a function of the opener's and the caller's principal, true when they are the same. Strings, keywords and numbers need none; an `:authenticate` that builds a fresh object per request (a claims table, a struct) does, or every call after `initialize` gets 404. An error in it refuses the caller. The first mismatch of an app is logged as a warning that names this option (0.11.1, #49); the client still sees the 404 of an unknown id. Compare what identifies the caller for good (issuer and subject, not a display name), and return NIL when it is missing: `(equal (gethash "sub" a) (gethash "sub" b))` is true for two callers without a `sub`, who then share sessions (#48).
- `(bearer-authenticator tokens)`: the stock function. TOKENS is an alist or hash table of token string → principal (non-NIL; an empty token or a NIL principal is a `type-error`), copied when called. `Authorization: Bearer <token>` (scheme in any case); every token is compared, each with `secrets-protocol:constant-time-equal`.
- Paths outside the MCP app (`/health` and the like) are the caller's own routing.

```lisp
(mcp-protocol:mcp-serve server :host "0.0.0.0" :port 8080
                               :allowed-hosts '("mcp.lan")
                               :authenticate (mcp-backend-streamable-http:bearer-authenticator
                                              '(("tok-mac" . "mac") ("tok-win" . "win"))))
;; a fresh claims table per request: compare issuer and subject, refuse when one is missing
(defun same-subject-p (opener caller)
  (flet ((same (claim)
           (let ((value (gethash claim opener)))
             (and (stringp value)
                  (string/= value "")
                  (equal value (gethash claim caller))))))
    (and (same "iss") (same "sub"))))
(mcp-backend-streamable-http:make-mcp-app
 server :authenticate #'verify-jwt :principal-test #'same-subject-p)
;; in a tool handler:
(lambda (args) (declare (ignore args)) (format nil "hello ~a" rpc-protocol:*rpc-principal*))
```

## Logs and spans (0.9.0)

Log lines go to log-protocol, logger `MCP-BACKEND-STREAMABLE-HTTP`:

| Level | What |
|---|---|
| error | a method or a client-side request handler failed with a host error (the caller sees "internal error"); a principal test failed |
| warn | a session refused because the caller's principal does not match (once per app, 0.11.1); `initialize` opened no session (`:max-sessions`); client: a notification handler failed, an event was not JSON, an answer to a server request did not arrive, the stream reader failed |
| info | request refused (401, 404 session), a client left a streamed answer, a server stream ended, a DELETE failed |

Lines never carry tokens, principals, session ids or params. An error from a function of the application (a method's handler, a principal test, a client-side handler) is logged by its type: its text can hold the arguments (0.9.1, #43). To see the text, log it in the handler. Connection errors are logged with their text.

telemetry-protocol spans, and the log line of a tool that fails, come from mcp-protocol 0.13.0 (see its README): one `:server` span per method, one `:client` span per message.

## Failed connections and timeouts (0.12.0)

A call that runs into its `:timeout` signals `rpc-protocol:rpc-timeout`, which an MCP client turns into `mcp-protocol:mcp-timeout`. A refused or broken connection, or a TLS failure, is an `rpc-protocol:rpc-transport-error`, so an `mcp-protocol:mcp-error` from the client. Both were raw http-protocol conditions.

## License

MIT
