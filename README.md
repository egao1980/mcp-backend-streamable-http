# mcp-backend-streamable-http

Streamable HTTP backend for [`mcp-protocol`](https://github.com/egao1980/mcp-protocol). POST JSON-RPC; `Accept: text/event-stream` wraps the JSON body as an SSE `message` event. DELETE ends a session. GET is 405.

Client POSTs send `MCP-Protocol-Version`, `Mcp-Method`, and `Mcp-Name`.
`Mcp-Name` is the tool/prompt name or resource URI for `tools/call` /
`prompts/get` / `resources/read`. Legacy servers that return `Mcp-Session-Id`
are echoed on later requests. Dual-era: modern `2026-07-28` and legacy
`2025-11-25`.

Server MUST-gaps:

- `Host` not one of the server's names, or `Origin` not one of them → **403** (0.5.0, below; since 0.5.1 the guard is `middleware-cors:wrap-origin-guard`).
- A body that is not a JSON-RPC 2.0 request object → **400** with `-32700` (not JSON) or `-32600` (batch, scalar, `jsonrpc` not `"2.0"`, non-string `method`, bad `id` or `params`); the checks are `rpc-protocol-json:classify-request` (0.5.1). Batches are not taken. Any other server fault → `-32603` "internal error", its text kept on the server (`rpc-protocol-json:encode-condition-response`). Client side: a reply of any other shape signals `rpc-error` (`rpc-protocol-json:response-result`).
- A POST whose `Content-Type` is not `application/json` (missing included) → **415** (0.6.0, `http-server-protocol:request-body-text :require-type`, http-server-protocol 0.10.0). Breaking: in-process callers must put `:content-type` in the env.
- Header/body mismatch → JSON-RPC **`-32020` HeaderMismatch**, HTTP **400**.
- Notification POST (no JSON-RPC `id`) → **202** empty body.
- Server notifications sent while a request runs (`send-progress`, `mcp-log`) come before the response as SSE `message` events when the client accepts `text/event-stream`. With a JSON response they are dropped. There is no GET stream, so notifications outside a request (resource updates) are not delivered over HTTP.

```lisp
(asdf:load-system "mcp-backend-streamable-http") ; app and client
;; For MCP-SERVE, also load an HTTP server backend: the subsystem below pulls
;; in Hunchentoot (or load another backend and call its USE-…-BACKEND):
;; (asdf:load-system "mcp-backend-streamable-http/hunchentoot")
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
- In an SSE response, the server's notifications go to the client's handlers (mcp-protocol 0.4.0 `mcp-client-handle-notification`: list_changed, log, progress, the notification hook), in order, before the call returns. The server's requests (ping, `roots/list`, sampling, elicitation) go to `mcp-client-handle-request`, and the answer is POSTed back. `backend-mcp-connect` takes the client's `:roots :sampling-handler :elicitation-handler :log-handler :progress-handler :on-tools-changed :notification-hook`. The body is read whole, so a server that waits for its answer before it ends the stream is not served yet. There is no GET stream either.
- A legacy HTTP+SSE server (2024-11-05) signals `mcp-transport-unsupported` (an `mcp-error`; readers `-url`, `-transport` → `:sse`, `-status`) before the first successful response. That is HTTP 405 to the POST, or an SSE `endpoint` event.

```lisp
(handler-case
    (mcp-protocol:mcp-connect :url "https://mcp.example/mcp"
                              :headers '(("Authorization" . "Bearer tok"))
                              :on-tools-changed (lambda (client) (declare (ignore client)) …)
                              :probe t)
  (mcp-backend-streamable-http:mcp-transport-unsupported (c)
    (format t "~a~%" c)))
```

## Server: Host, Origin, sessions (0.5.0)

- **Host / Origin (DNS rebinding).** The `Host` header must be `localhost`, `127.0.0.1` or `[::1]` at the bound port, or a name in `:allowed-hosts` (`"name"` = at the bound port, `"name:port"` exact). Names and ports compare exactly, no prefixes. A missing or malformed `Host` is refused. An `Origin`, when sent, must name an allowed host too; `:allowed-origins` replaces that rule with an exact list. `:allowed-hosts :any` drops the Host check (a proxy checks it); `Origin` must then match `Host`.
- **Sessions** (mcp-protocol 0.8.0). A successful `initialize` answers `Mcp-Session-Id`; requests that carry it run in that session (`mcp-protocol:*mcp-session*`): subscriptions, log level, protocol version. Unknown or expired id → **404**. `DELETE` with the id → **204**, state dropped. Idle for `:session-timeout` seconds (3600; NIL = never) → dropped. A request without an id runs in a session of its own, so clients never share state. Ids come from `:session-id-function`; the default draws from secrets-protocol's CSPRNG and returns NIL (stateless server) when no secrets backend is installed. Capped by the server's `:max-sessions`.
- `mcp-serve` / `backend-mcp-serve` take `:allowed-hosts :allowed-origins :authenticate :session-id-function :session-timeout`, like `make-mcp-app`. They need an HTTP server backend (`http-server-protocol:*http-server-backend*`); load **`mcp-backend-streamable-http/hunchentoot`** or another `http-server-backend-*` and select it. With none loaded they signal **`mcp-http-server-required`** (readers: `mcp-http-server-required-system`), naming `http-server-backend-hunchentoot` to install.

```lisp
(mcp-protocol:mcp-serve server :host "0.0.0.0" :port 8080
                               :allowed-hosts '("mcp.internal.example"))
```

## Server: caller authentication (0.7.0)

- `:authenticate` on `make-mcp-app` / `mcp-serve`: a function of the Clack env → a principal, or NIL → **401** with `WWW-Authenticate: Bearer`. Checked after the Host / Origin guard, before the session and the body. Without it every caller is anonymous.
- Handlers (tools, resources, prompts) read the principal as `rpc-protocol:*rpc-principal*` (rpc-protocol 0.3.0, as in rpc-backend-http and a2a-protocol). Never take it from the request payload.
- A session serves only the principal that opened it (`equal`); another principal with that `Mcp-Session-Id` gets **404**, as for an unknown id.
- `(bearer-authenticator tokens)`: the stock function. TOKENS is an alist or hash table of token string → principal (non-NIL; an empty token or a NIL principal is a `type-error`), copied when called. `Authorization: Bearer <token>` (scheme in any case); every token is compared, each with `secrets-protocol:constant-time-equal`.
- Paths outside the MCP app (`/health` and the like) are the caller's own routing.

```lisp
(mcp-protocol:mcp-serve server :host "0.0.0.0" :port 8080
                               :allowed-hosts '("mcp.lan")
                               :authenticate (mcp-backend-streamable-http:bearer-authenticator
                                              '(("tok-mac" . "mac") ("tok-win" . "win"))))
;; in a tool handler:
(lambda (args) (declare (ignore args)) (format nil "hello ~a" rpc-protocol:*rpc-principal*))
```

## License

MIT
