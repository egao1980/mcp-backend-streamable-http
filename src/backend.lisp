(in-package #:mcp-backend-streamable-http)

;;; 0.4.0 (egao1980/mcp-backend-streamable-http#9; cl-stack-code H3e-2a), the
;;; client side a host needs:
;;;
;;; Headers. BACKEND-MCP-CONNECT and MAKE-STREAMABLE-HTTP-RPC-TRANSPORT take
;;;   :HEADERS, an alist (name . value) or a hash table name → value, strings
;;;   (e.g. "Authorization" "Bearer …" from a host's config, any ${VAR} already
;;;   expanded by the host). They go on every POST after the MCP headers;
;;;   one that names an MCP header (Content-Type, Accept, MCP-Protocol-Version,
;;;   Mcp-Method, Mcp-Name, Mcp-Session-Id; any case) is dropped, so an MCP
;;;   header cannot be overridden. A name or value that is not a string →
;;;   TYPE-ERROR at construction.
;;;
;;; Messages the server sends. An SSE response (Content-Type text/event-stream)
;;;   is read event by event, in order. A notification (method, no id) goes to
;;;   the transport's ON-NOTIFICATION; a request (method and id) to ON-REQUEST,
;;;   whose result, or RPC-ERROR (code, message, data; any other ERROR → -32603;
;;;   no ON-REQUEST → -32601), is POSTed back as the JSON-RPC response (the
;;;   streamable HTTP way to answer a server; the reply's HTTP answer is not
;;;   read further). The response whose id is the call's is the result; the
;;;   notifications and requests before it are handled first. BACKEND-MCP-CONNECT
;;;   sets both to MCP-PROTOCOL:MCP-CLIENT-TRANSPORT-HANDLERS (list_changed,
;;;   log, progress, ping, roots, sampling, elicitation reach the client's
;;;   handlers, which it takes as for mcp-backend-stdio: :ROOTS
;;;   :SAMPLING-HANDLER :ELICITATION-HANDLER :LOG-HANDLER :PROGRESS-HANDLER
;;;   :ON-TOOLS-CHANGED :NOTIFICATION-HOOK). Errors in a notification handler
;;;   are dropped.
;;;
;;; 0.8.0 (#11). Every POST asks for :WANT-STREAM T; a streamed SSE body is
;;;   routed as it arrives (a server request is answered while the stream is
;;;   open) and closed at the call's response. A whole body (string, octets) is
;;;   read whole as before. OPEN-SERVER-STREAM GETs the endpoint for the
;;;   server's messages outside a request (a reader thread, CLOSE-SERVER-STREAM).
;;;
;;; Legacy HTTP+SSE (2024-11-05: a GET event stream that names a POST
;;;   endpoint). 0.8.0: before the first success, a POST answered 405 or 404
;;;   → GET probe; a first `endpoint` event switches the transport to :SSE
;;;   (TRANSPORT-KIND): POSTs go to the endpoint, responses come on the stream,
;;;   matched by id; RPC-CLOSE closes it. MCP-TRANSPORT-UNSUPPORTED (an
;;;   MCP-PROTOCOL:MCP-ERROR, so MCP-INITIALIZE's discover fallback and
;;;   %RPC-CALL pass it through unchanged) remains for a 405 whose probe finds
;;;   no endpoint, and for a 2xx POST SSE body whose first event is "endpoint".
;;;   Readers: MCP-TRANSPORT-UNSUPPORTED-URL, -TRANSPORT (:SSE), -STATUS.
;;;   Other HTTP errors stay RPC-ERRORs as before.

(define-condition mcp-transport-unsupported (mcp-protocol:mcp-error)
  ((url :initarg :url :initform nil :reader mcp-transport-unsupported-url)
   (transport :initarg :transport :initform :sse :reader mcp-transport-unsupported-transport)
   (status :initarg :status :initform nil :reader mcp-transport-unsupported-status))
  (:default-initargs :code nil)
  (:report (lambda (c s)
             (format s "~@[~a: ~]the server speaks the legacy HTTP+SSE transport (2024-11-05), which is not supported~@[ (HTTP ~a)~]"
                     (mcp-transport-unsupported-url c)
                     (mcp-transport-unsupported-status c))))
  (:documentation "The server at URL answered as a legacy HTTP+SSE (2024-11-05)
server, not a streamable HTTP one."))

(define-condition mcp-cross-origin-endpoint (mcp-protocol:mcp-error)
  ((url :initarg :url :reader mcp-cross-origin-endpoint-url)
   (endpoint :initarg :endpoint :reader mcp-cross-origin-endpoint-endpoint))
  (:default-initargs :code nil)
  (:report (lambda (c s)
             (format s "~a: the legacy HTTP+SSE endpoint ~a is on another origin; refused"
                     (mcp-cross-origin-endpoint-url c)
                     (mcp-cross-origin-endpoint-endpoint c))))
  (:documentation "0.8.1 (#30): a 2024-11-05 server's `endpoint` event named ENDPOINT,
whose origin (scheme, host, port) differs from the stream's URL. Nothing is
POSTed there: the caller's headers would go with it."))

(defclass streamable-http-mcp-backend (mcp-protocol:mcp-backend) ())

(defun make-streamable-http-mcp-backend ()
  (make-instance 'streamable-http-mcp-backend))

(defun use-streamable-http-mcp-backend ()
  (setf mcp-protocol:*mcp-backend* (make-streamable-http-mcp-backend)))

;;; 0.9.0 (#39): what fails out of the caller's sight is logged (log-protocol,
;;; logger MCP-BACKEND-STREAMABLE-HTTP): server faults at :ERROR; dropped messages
;;; and failed deliveries at :WARN; refusals and a stream's end at :INFO. Never a
;;; token, a principal, params or a session id. One telemetry span per method the
;;; server runs and per call the client makes.

(defun %condition-text (condition)
  (format nil "~a: ~a" (type-of condition) condition))

(defun %condition-type (condition)
  "What a log line says of an error an application's function signalled. Its text
can hold the arguments or the content of the request (0.9.1, #43)."
  (princ-to-string (type-of condition)))

(defmacro %with-method-span ((method params kind id) &body body)
  "BODY in the span of one MCP method. A span keeps the type of an error and not its
text (0.9.1, #43); that holds for the spans opened within BODY as well."
  `(let ((telemetry-protocol:*record-exception-messages* nil))
     (telemetry-protocol:with-span ((%span-name ,method ,params)
                                    :kind ,kind
                                    :attributes (%span-attributes ,method ,params ,id))
       ,@body)))

(defun %call-tool-name (method params)
  "The tool a tools/call names, or NIL."
  (and (string= method "tools/call") (%param-string params "name")))

(defun %span-name (method params)
  (format nil "~a~@[ ~a~]" method (%call-tool-name method params)))

(defun %span-attributes (method params id)
  "Names from OpenTelemetry's MCP conventions."
  (let ((tool (%call-tool-name method params))
        (version (%body-version params)))
    `("mcp.method.name" ,method
      ,@(when id `("jsonrpc.request.id" ,(princ-to-string id)))
      ,@(when version `("mcp.protocol.version" ,version))
      ,@(when tool `(,telemetry-protocol:+gen-ai-tool-name+ ,tool)))))

(defun %wants-sse (env)
  (let ((accept (or (getf env :accept) (http-server-protocol:request-header env "accept") "")))
    (and (stringp accept)
         (search "text/event-stream" accept :test #'char-equal))))

;;; 0.5.0 (#16): the Host / Origin guard against DNS rebinding.
;;; 0.5.1 (#20): it is MIDDLEWARE-CORS:WRAP-ORIGIN-GUARD (middleware-cors 0.4.0,
;;; moved there from here, same rules, decided on policy-protocol): Host must
;;; be localhost, 127.0.0.1, [::1] or one of :ALLOWED-HOSTS ("name" at the
;;; bound port, "name:port" exact; :ANY: no Host check, the Origin must then
;;; name the Host); an Origin must name an allowed host, or be one of
;;; :ALLOWED-ORIGINS when given. A refusal answers 403.

;;; 0.5.0 (#17): a body JSON-RPC 2.0 refuses is answered, not signalled.
;;; 0.5.1 (#20): the checks are RPC-PROTOCOL-JSON:CLASSIFY-REQUEST (no
;;; batches, params an object, "jsonrpc": "2.0" required): -32700 / -32600
;;; answer 400.

(defun %client-answer-p (body)
  "True when BODY is a JSON-RPC response object (no method; a result or an error):
a client's answer to a request the server sent (0.4.0), which CLASSIFY-REQUEST
refuses as a request."
  (let ((msg (ignore-errors (rpc-protocol:decode-message body))))
    (and (hash-table-p msg)
         (not (gethash "method" msg))
         (or (nth-value 1 (gethash "result" msg))
             (nth-value 1 (gethash "error" msg))))))

;;; 0.5.0 (#18): sessions. A successful initialize gets a new Mcp-Session-Id
;;; (from :SESSION-ID-FUNCTION) and the request runs with
;;; MCP-PROTOCOL:*MCP-SESSION* bound to it; so do later requests that carry
;;; it. An unknown or expired id answers 404, DELETE with the id ends the
;;; session (204), and a session idle for :SESSION-TIMEOUT seconds ends at the
;;; next request. Each ending calls MCP-PROTOCOL:END-MCP-SESSION. A request
;;; without an id (2026-07-28 clients, or no id function) runs in a session of
;;; its own that ends with it: no state is shared between clients. The
;;; default id function draws 24 octets from secrets-protocol's CSPRNG; with
;;; no secrets backend installed it returns NIL and the server is stateless.
;;; Ids are capped by the server's :MAX-SESSIONS: past it initialize still
;;; succeeds, without an id.

(defstruct (%sessions (:constructor %make-sessions (id-function timeout principal-test)))
  id-function
  timeout
  principal-test
  ;; true once a principal mismatch was logged; under LOCK
  mismatch-logged
  (table (make-hash-table :test 'equal))
  (lock (concurrency-protocol:make-lock :name "mcp-http-sessions")))

(defun %default-session-id ()
  "A URL-safe id from secrets-protocol's CSPRNG, or NIL without a secrets backend."
  (when secrets-protocol:*secrets-backend*
    (secrets-protocol:token-urlsafe 24)))

(defun %now ()
  (/ (get-internal-real-time) internal-time-units-per-second))

(defun %sweep-sessions (server sessions)
  "End the sessions idle for longer than the timeout."
  (let ((timeout (%sessions-timeout sessions))
        (expired '()))
    (when timeout
      (let ((cutoff (- (%now) timeout))
            (table (%sessions-table sessions)))
        (concurrency-protocol:with-lock ((%sessions-lock sessions))
          (maphash (lambda (id entry) (when (< (car entry) cutoff) (push id expired))) table)
          (dolist (id expired) (remhash id table)))))
    (dolist (id expired)
      (mcp-protocol:end-mcp-session server id))))

(defun %warn-of-mismatch (sessions)
  "Once per app: a live session was refused for its principal (#49).  The client's
404 does not say so; the line names nobody."
  (when (concurrency-protocol:with-lock ((%sessions-lock sessions))
          (unless (%sessions-mismatch-logged sessions)
            (setf (%sessions-mismatch-logged sessions) t)))
    (log-protocol:warn
     "session refused: the caller's principal does not match the one that opened it. This may be another caller. If callers lose their own sessions, :AUTHENTICATE may build a fresh object per request, which the default EQUAL does not match: pass :PRINCIPAL-TEST. Logged once per app.")))

(defun %same-principal-p (sessions opener caller)
  "True when CALLER may use OPENER's session: :PRINCIPAL-TEST says so. An error in
the test, or a principal on one side only, refuses. Two anonymous callers (no
:AUTHENTICATE) are the same."
  (if (and opener caller)
      (or (handler-case (funcall (%sessions-principal-test sessions) opener caller)
            (error (c)
              (log-protocol:log-error "principal test failed, caller refused"
                                      :condition (%condition-type c))
              (return-from %same-principal-p nil)))
          (progn (%warn-of-mismatch sessions)
            nil))
      (and (null opener) (null caller))))

(defun %touch-session (sessions id principal)
  "T when ID is a live session PRINCIPAL may use; its idle clock starts again."
  (flet ((entry () (gethash id (%sessions-table sessions))))
    (let ((entry (concurrency-protocol:with-lock ((%sessions-lock sessions)) (entry))))
      ;; The caller's test runs outside the lock.
      (when (and entry (%same-principal-p sessions (cdr entry) principal))
        (concurrency-protocol:with-lock ((%sessions-lock sessions))
          (when (eq entry (entry))
            (setf (car entry) (%now))
            t))))))

(defun %add-session (server sessions id principal)
  "Record ID as PRINCIPAL's session. NIL when SERVER's :MAX-SESSIONS ids are live."
  (let ((max (mcp-protocol:mcp-server-max-sessions server)))
    (concurrency-protocol:with-lock ((%sessions-lock sessions))
      (let ((table (%sessions-table sessions)))
        (unless (and max (>= (hash-table-count table) max))
          (setf (gethash id table) (cons (%now) principal))
          t)))))

(defun %drop-session (server sessions id)
  "Forget ID and end its mcp-protocol session. T when it was live."
  (when (concurrency-protocol:with-lock ((%sessions-lock sessions))
          (remhash id (%sessions-table sessions)))
    (mcp-protocol:end-mcp-session server id)
    t))

(defun %session-id-p (id)
  "A non-empty string of visible ASCII (the Mcp-Session-Id rule)."
  (and (stringp id) (plusp (length id))
       (every (lambda (c) (char<= #\! c #\~)) id)))

(defun %new-session-id (sessions)
  "The id function's next id, or NIL. Anything else → TYPE-ERROR."
  (let ((id (funcall (%sessions-id-function sessions))))
    (unless (or (null id) (%session-id-p id))
      (error 'type-error :datum id :expected-type '(or null (satisfies %session-id-p))))
    id))

(defun %json-answer (status message)
  "STATUS with the JSON-RPC MESSAGE (encoded) as an application/json body."
  (list status '(:content-type "application/json; charset=utf-8") (list message)))

(defun %header-mismatch (id message)
  (%json-answer 400 (rpc-protocol:encode-error-response
                     mcp-protocol:+mcp-error-header-mismatch+ message :id id)))

;;; 0.9.0 (#34): the request metadata headers of 2026-07-28. A proxy routes or
;;; filters on them, so they must say what the body says: a modern request without
;;; one, or with another value (case counts), answers 400 / -32020. Mcp-Name can
;;; carry any string: one that is not plain visible ASCII goes as
;;; =?base64?<UTF-8 in Base64>?=. The older versions define no Mcp-Method or
;;; Mcp-Name; when such a request has them they are compared all the same.

(defun %body-version (params)
  "The protocol version string PARAMS' _meta names, or NIL."
  (%param-string (mcp-protocol:param params "_meta")
                 "io.modelcontextprotocol/protocolVersion"))

(defun %body-name (method params)
  "What Mcp-Name mirrors: the tool or prompt name, or the resource URI; else NIL."
  (cond ((member method '("tools/call" "prompts/get") :test #'string=)
         (%param-string params "name"))
        ((string= method "resources/read")
         (%param-string params "uri"))))

(defun %modern-request-p (env method params)
  "True for a request of the stateless era (2026-07-28 on): its _meta or its
MCP-Protocol-Version header says so. INITIALIZE belongs to the older versions."
  (or (string= method "server/discover")
      (and (string/= method "initialize")
           (or (mcp-protocol:modern-protocol-version-p (%body-version params))
               (mcp-protocol:modern-protocol-version-p
                (http-server-protocol:request-header env "mcp-protocol-version"))))))

(defun %check-mcp-headers (env method params id id-present)
  "HeaderMismatch (-32020) / HTTP 400 when an MCP header disagrees with the
JSON-RPC body, or a modern request lacks one; else NIL. A notification needs none."
  (let ((required (and id-present (%modern-request-p env method params)))
        (version (http-server-protocol:request-header env "mcp-protocol-version"))
        (name (http-server-protocol:request-header env "mcp-name"))
        (body-version (%body-version params))
        (body-name (%body-name method params)))
    (flet ((check (header value body-value)
             (let ((problem (cond ((and value body-value)
                                   (unless (string= value body-value)
                                     "does not match the request body"))
                                  ((not required) nil)
                                  (body-value "is missing"))))
               (when problem
                 (return-from %check-mcp-headers
                   (%header-mismatch (if id-present id :omit)
                                     (format nil "~a ~a" header problem)))))))
      (check "MCP-Protocol-Version" version
             ;; a header that names a version the body does not is a mismatch too
             (or body-version (and required "")))
      (check "Mcp-Method" (http-server-protocol:request-header env "mcp-method") method)
      (check "Mcp-Name" (and name (or (%decode-header-value name) "")) body-name))
    nil))

(defun %check-param-headers (server env params id)
  "0.9.0 (#41): HeaderMismatch when an Mcp-Param-* header of the tool a modern
tools/call names disagrees with the arguments or is missing; else NIL."
  (let* ((name (%param-string params "name"))
         (tool (find name (mcp-protocol:list-tools server)
                     :key #'mcp-protocol:mcp-tool-name :test #'equal))
         (arguments (mcp-protocol:param params "arguments")))
    (multiple-value-bind (marks problem)
        (and tool (%marked-params (mcp-protocol:mcp-tool-input-schema tool)))
      (when problem
        ;; The tool is the server author's; conforming clients do not list it.
        (log-protocol:warn "tool with an invalid x-mcp-header" :tool name :reason problem))
      (loop for (header-name . path) in marks
            for header = (concatenate 'string "Mcp-Param-" header-name)
            for wrong = (multiple-value-call #'%param-header-problem
                                             (http-server-protocol:request-header env header)
                                             (%param-value arguments path))
            when wrong
              return (%header-mismatch id (format nil "~a ~a" header wrong))))))

;;; 0.9.0 (#35): one place builds the answer to a dispatched method, for success
;;; and error alike, from the encoded response, the notifications sent on the way
;;; and the status 2026-07-28 asks for. A notification is never answered with a
;;; response: 202, or 400 with an error body that has no id. Requests of the older
;;; versions keep 200 for -32601.

(defun %condition-response (condition id)
  "→ (values MESSAGE CODE), the encoded error response for CONDITION. Any
other than an RPC-ERROR or MCP-ERROR is a server fault: its text (paths, values)
stays on the server (0.5.0, #17)."
  (typecase condition
    (mcp-protocol:mcp-error
     (let ((code (or (mcp-protocol:mcp-error-code condition) rpc-protocol:+internal-error+)))
       (values (rpc-protocol:encode-error-response
                code (or (mcp-protocol:mcp-error-message condition) "mcp error")
                :id id :data (mcp-protocol:mcp-error-data condition))
               code)))
    (t
     (values (rpc-protocol-json:encode-condition-response condition :id id)
             (or (and (typep condition 'rpc-protocol:rpc-error)
                      (rpc-protocol:rpc-error-code condition))
                 rpc-protocol:+internal-error+)))))

(defun %error-status (code modern)
  "The HTTP status of an error response with CODE; MODERN: a 2026-07-28 request."
  (cond
    ((or (eql code mcp-protocol:+mcp-error-header-mismatch+)
         (eql code mcp-protocol:+mcp-error-unsupported-protocol-version+))
     400)
    ((not modern) 200)
    ((eql code mcp-protocol:+mcp-error-missing-client-capability+) 400)
    ((eql code rpc-protocol:+method-not-found+) 404)
    (t 200)))

(defun %sse-event (data)
  "DATA (an encoded JSON-RPC message) as the text of one SSE message event."
  (sse-protocol:encode-sse-event (sse-protocol:make-sse-event :event "message" :data data)))

;;; 0.9.0 (#38): the event stream of one answer. With a RESPONDER (Clack's delayed
;;; response) the first notification sends the 200 and each one goes out as it is
;;; sent; without one they are kept for the list body. What the method sends after
;;; the client went away is dropped; whether that also cancels the request depends on
;;; the protocol version (below, #46).

(defparameter +sse-headers+
  '(:content-type "text/event-stream; charset=utf-8"
    :cache-control "no-cache"
    :x-accel-buffering "no"))

(defstruct (%event-stream (:conc-name %events-)
                          (:constructor %make-event-stream (responder &optional on-lost)))
  responder
  (on-lost nil)                         ; called once a notification cannot be sent
  (writer nil)                          ; the open streamed body
  (closed nil)                          ; the answer is complete, or the client gone
  (cancelled nil)                       ; no message may follow (2026-07-28)
  (kept '())                            ; newest first, without a responder
  ;; A tool's worker thread may notify too.
  (lock (concurrency-protocol:make-lock :name "mcp-http-answer")))

(defun %write-event (events data)
  "Send DATA on the streamed body of EVENTS, opened when it is not yet. Call with
the lock held."
  (handler-case
      (progn
        (unless (%events-writer events)
          (setf (%events-writer events)
                (funcall (%events-responder events) (list 200 +sse-headers+))))
        (funcall (%events-writer events) (%sse-event data)))
    (error (c)
      (setf (%events-closed events) t)
      (log-protocol:info "client left the event stream" :condition (%condition-text c)))))

(defun %send-event (events data)
  "The notification DATA (encoded) of a running method."
  (when (concurrency-protocol:with-lock ((%events-lock events))
          (cond ((or (%events-closed events) (%events-cancelled events)) nil)
                ((%events-responder events)
                 (%write-event events data)
                 (%events-closed events))
                (t (push data (%events-kept events)) nil)))
    ;; Outside the lock: a cancel runs the tool's own ON-CANCEL functions.
    (when (%events-on-lost events)
      (funcall (%events-on-lost events)))))

(defun %sse-answer (messages)
  (list 200 +sse-headers+ (mapcar #'%sse-event messages)))

(defun %finish-events (events message)
  "End EVENTS with the response MESSAGE. → true when notifications went before
it: then the second value is the Clack response, NIL when it is already sent."
  (concurrency-protocol:with-lock ((%events-lock events))
    (let ((open (or (%events-writer events) (%events-closed events)))
          (kept (%events-kept events)))
      (when (and open (not (%events-closed events)) (not (%events-cancelled events)))
        (%write-event events message))
      (setf (%events-closed events) t)
      (when (%events-writer events)
        ;; the client may be gone
        (ignore-errors (funcall (%events-writer events) "" :close t)))
      (values (or open kept)
              (and (not open) kept (%sse-answer (reverse (cons message kept))))))))

;;; 0.11.0 (#46): a client that hangs up. 2026-07-28 (Streamable HTTP, Cancellation):
;;; closing the response stream MUST be treated as cancellation of that request.
;;; 2025-11-25 and older (Transports): a disconnection SHOULD NOT be interpreted as
;;; the client cancelling its request, so those are never watched. One thread asks
;;; the HTTP server about every watched request; it ends when there is none left.

(defparameter +hang-up-interval+ 0.2
  "Seconds between two looks at the connections of running requests.")

(defstruct (%watch (:constructor %make-watch (env on-hang-up)))
  "A running request whose client may hang up."
  env on-hang-up)

(defvar *%watches* '() "The %WATCHes of every running request; under *%WATCH-LOCK*.")
(defvar *%watching* nil "True while the watcher thread runs; under *%WATCH-LOCK*.")
(defvar *%watch-lock* (concurrency-protocol:make-lock :name "mcp-http-hang-up"))

(defun %running-watches ()
  "A list of the watches, or NIL when the watcher thread has to end."
  (concurrency-protocol:with-lock (*%watch-lock*)
    (or (copy-list *%watches*)
        (setf *%watching* nil))))

(defun %look-for-hang-ups ()
  "The watcher thread."
  (loop
    (sleep +hang-up-interval+)
    (let ((watches (%running-watches)))
      (unless watches (return))
      (dolist (watch watches)
        (handler-case
            (when (and (http-server-protocol:request-peer-closed-p (%watch-env watch))
                       (%end-watch watch))
              (funcall (%watch-on-hang-up watch)))
          (error (c)
            (log-protocol:log-error "cancelling a request failed"
                                    :condition (%condition-type c))))))))

(defun %end-watch (watch)
  "Forget WATCH. → true when it was still there."
  (concurrency-protocol:with-lock (*%watch-lock*)
    (when (member watch *%watches*)
      (setf *%watches* (delete watch *%watches*))
      t)))

(defun %call-watched (env on-hang-up thunk)
  "THUNK's values. ON-HANG-UP is called once, in the watcher thread, when the client
of ENV closes its connection meanwhile and the HTTP server can tell."
  (if (not (nth-value 1 (http-server-protocol:request-peer-closed-p env)))
      (funcall thunk)
      (let ((watch (%make-watch env on-hang-up)))
        (concurrency-protocol:with-lock (*%watch-lock*)
          (push watch *%watches*)
          (unless *%watching*
            (concurrency-protocol:make-thread #'%look-for-hang-ups
                                              :name "mcp-http hang-up watcher")
            (setf *%watching* t)))
        (unwind-protect (funcall thunk)
          (%end-watch watch)))))

(defun %dispatch (server method params id)
  "MCP-PROTOCOL:DISPATCH-MCP-METHOD in a span. A tool's own error is a result
(isError), not a condition: it is logged by the tool's name."
  (%with-method-span (method params :server id)
                     (let ((result (mcp-protocol:dispatch-mcp-method server method params)))
                       (when (and (string= method "tools/call") (eq t (mcp-protocol:param result "isError")))
                         (telemetry-protocol:set-span-attribute
                          telemetry-protocol:*telemetry-backend* telemetry-protocol:*current-span*
                          telemetry-protocol:+error-type+ "tool_error")
                         (log-protocol:warn "tool answered with an error"
                                            :tool (%call-tool-name method params) :id id))
                       result)))

(defun %run-method (server env method params id id-present &optional responder)
  "Dispatch METHOD → (values RESPONSE OK-P). RESPONSE is NIL when it went out
through RESPONDER, event by event."
  (let* ((sse (and id-present (%wants-sse env)))
         (session mcp-protocol:*mcp-session*)
         (cancel (and id-present
                      (%modern-request-p env method params)
                      (lambda ()
                        (let ((mcp-protocol:*mcp-session* session))
                          (mcp-protocol:mcp-cancel
                           server :request-id id
                           :reason "the client closed the connection")))))
         (events (and sse (%make-event-stream responder cancel))))
    (multiple-value-bind (message error-code)
        (handler-case
            (let ((mcp-protocol:*mcp-notifier*
                    (lambda (note-method note-params)
                      (when events
                        (%send-event events (rpc-protocol:encode-notification
                                             note-method note-params))))))
              (rpc-protocol:encode-response
               (let ((mcp-protocol:*mcp-request-id* (and id-present id))) ; 0.10.0: for notifications/cancelled
                 (flet ((run () (%dispatch server method params id)))
                   (if cancel
                       (%call-watched env
                                      (lambda ()
                                        (log-protocol:info "client hung up, request cancelled"
                                                           :method method :id id)
                                        (when events (setf (%events-cancelled events) t))
                                        (funcall cancel))
                                      #'run)
                       (run))))
               :id id))
          (error (c)
            (unless (typep c '(or mcp-protocol:mcp-error rpc-protocol:rpc-error))
              (log-protocol:log-error "method failed" :method method :id id
                                                      :condition (%condition-type c)))
            (%condition-response c (if id-present id :omit))))
      (multiple-value-bind (notified response)
          (and events (%finish-events events message))
        (values
         (cond
           (notified response)
           ((not id-present)
            (if error-code
                (%json-answer 400 message)
                '(202 () (""))))
           ((and sse (null error-code))
            (%sse-answer (list message)))
           (t
            (%json-answer (%error-status error-code (%modern-request-p env method params))
                          message)))
         (null error-code))))))

(defun %answer-message (server env msg sid sessions &optional responder)
  "The response to request object MSG, in session SID (or a new or one-off one);
NIL when it went out through RESPONDER (%RUN-METHOD)."
  (let* ((method (gethash "method" msg))
         (raw-params (gethash "params" msg))
         (params (if (hash-table-p raw-params) raw-params (mcp-protocol:json-object)))
         (id-present (nth-value 1 (gethash "id" msg)))
         (id (gethash "id" msg)))
    (let ((mismatch (or (%check-mcp-headers env method params id id-present)
                        (and id-present
                             (string= method "tools/call")
                             (%modern-request-p env method params)
                             (%check-param-headers server env params id)))))
      (when mismatch
        (return-from %answer-message mismatch)))
    (labels ((run () (%run-method server env method params id id-present responder))
             (run-alone ()
               (mcp-protocol:with-mcp-session (server (make-symbol "REQUEST"))
                 (values (run)))))
      (cond
        (sid
         (let ((mcp-protocol:*mcp-session* sid))
           (values (run))))
        ((and id-present (string= method "initialize"))
         (let ((new (%new-session-id sessions)))
           (if (null new)
               (run-alone)
               (multiple-value-bind (response ok)
                   (let ((mcp-protocol:*mcp-session* new)) (run))
                 (cond
                   ((and ok (%add-session server sessions new rpc-protocol:*rpc-principal*))
                    (list* (first response)
                           (list* :mcp-session-id new (second response))
                           (cddr response)))
                   (t
                    (log-protocol:warn "initialize opened no session"
                                       :max-sessions (mcp-protocol:mcp-server-max-sessions server))
                    (mcp-protocol:end-mcp-session server new)
                    response))))))
        (t (run-alone))))))

;;; 0.7.0 (#27): caller authentication. :AUTHENTICATE is a function of the
;;; Clack env → a principal, or NIL to refuse (401, WWW-Authenticate: Bearer),
;;; checked after the Host / Origin guard and before the session and the body.
;;; The principal is RPC-PROTOCOL:*RPC-PRINCIPAL* while the request is handled,
;;; and a session answers only the principal that opened it (EQUAL); another
;;; one gets 404, as for an unknown id.

(defparameter +unauthorized-response+
  '(401 (:content-type "text/plain" :www-authenticate "Bearer")
    ("Authorization: Bearer <token> required")))

(defun %bearer-token (env)
  "The token of ENV's `Authorization: Bearer <token>` header (scheme in any case), or NIL."
  (let* ((value (http-server-protocol:request-header env "authorization"))
         (space (and (stringp value) (position #\Space value))))
    (when (and space (string-equal "Bearer" value :end2 space))
      (let ((token (string-trim " " (subseq value space))))
        (and (plusp (length token)) token)))))

(defun %token-entries (tokens)
  "TOKENS (alist or hash table, token string → principal) → a fresh alist of
(octets . principal). An empty token or a NIL principal → TYPE-ERROR."
  (let ((entries '()))
    (flet ((add (token principal)
             (unless (and (stringp token) (plusp (length token)))
               (error 'type-error :datum token :expected-type '(and string (not (string 0)))))
             (unless principal
               (error 'type-error :datum principal :expected-type '(not null)))
             (push (cons (babel:string-to-octets token :encoding :utf-8) principal) entries)))
      (etypecase tokens
        (hash-table (maphash #'add tokens))
        (list (loop for (token . principal) in tokens do (add token principal)))))
    (nreverse entries)))

(defun bearer-authenticator (tokens)
  "An :AUTHENTICATE function for MAKE-MCP-APP / MCP-SERVE: the principal TOKENS
   maps the request's `Authorization: Bearer <token>` to, or NIL. TOKENS is an
   alist or hash table of token string → principal (non-NIL), copied now. Every
   token is compared, each in constant time (SECRETS-PROTOCOL:CONSTANT-TIME-EQUAL)."
  (let ((entries (%token-entries tokens)))
    (lambda (env)
      (let ((given (%bearer-token env)))
        (when given
          (let ((octets (babel:string-to-octets given :encoding :utf-8))
                (found nil))
            (dolist (entry entries found)
              (when (and (secrets-protocol:constant-time-equal octets (car entry))
                         (null found))
                (setf found (cdr entry))))))))))

(defun %stream-answer-p (env message)
  "True when the answer to request object MESSAGE can go out event by event. Not
for INITIALIZE: its session id is a header, known only at the end."
  (and (getf env :clack.streaming)
       (%wants-sse env)
       (nth-value 1 (gethash "id" message))
       (string/= (gethash "method" message) "initialize")))

(defun %log-refusal (env status reason)
  (log-protocol:info "request refused" :status status :reason reason
                                       :remote-addr (getf env :remote-addr)))

(defun make-mcp-app (server &key path allowed-origins allowed-hosts authenticate
                              (principal-test #'equal)
                              (session-id-function #'%default-session-id)
                              (session-timeout 3600)
                              stream)
  "Clack app: POST JSON-RPC. Accept: text/event-stream → SSE message event.
   DELETE with Mcp-Session-Id ends that session; other methods are 405.
   Host and Origin are checked (403) by MIDDLEWARE-CORS:WRAP-ORIGIN-GUARD:
   ALLOWED-HOSTS adds names to localhost, 127.0.0.1 and [::1] (:ANY: no Host
   check), ALLOWED-ORIGINS replaces the Origin rule. AUTHENTICATE (0.7.0): a
   function of the env → principal, or NIL → 401 with WWW-Authenticate: Bearer
   (see BEARER-AUTHENTICATOR); without it every caller is anonymous (NIL). The
   principal is RPC-PROTOCOL:*RPC-PRINCIPAL* in the handlers, and a session
   serves only the principal that opened it (another gets 404). PRINCIPAL-TEST
   (0.9.0, default EQUAL), a function of the opener's and the caller's principal,
   says whether they are the same; an AUTHENTICATE that builds a fresh object per
   request needs one. An error in it refuses the caller (404). Header/body mismatch →
   -32020 / 400. A body RPC-PROTOCOL-JSON:CLASSIFY-REQUEST refuses (not JSON, a
   batch, not a JSON-RPC 2.0 request object, params not an object) → 400 with
   -32700 / -32600; a client's answer to a server request → 202.
   JSON-RPC notifications (no id) → 202 empty body, or 400. Server notifications sent
   while a request is handled (progress, log) precede the response as SSE message
   events; with a plain JSON response they are dropped. STREAM (0.9.0): send each one
   at once when the server streams (:CLACK.STREAMING in the env). The app then returns
   a function that runs the handler when the server calls it, after the app has
   returned: special variables bound around the app's call are not seen there, so it is
   NIL by default (BACKEND-MCP-SERVE passes T). Without it they come with the response.
   Request bodies: HTTP-SERVER-PROTOCOL:REQUEST-BODY-TEXT with :REQUIRE-TYPE
   \"application/json\" (limit *MAX-REQUEST-BODY-BYTES*); a Content-Type other than
   application/json → 415, a body error answers its status (413, 400). A handler
   condition other than an RPC-ERROR or MCP-ERROR answers -32603
   (RPC-PROTOCOL-JSON:ENCODE-CONDITION-RESPONSE).
   Sessions: SESSION-ID-FUNCTION (→ a visible-ASCII string, or NIL for none) names the
   session a successful initialize opens; SESSION-TIMEOUT seconds idle (NIL: never)
   end it. MCP-PROTOCOL:*MCP-SESSION* is bound per request."
  (check-type allowed-hosts (or list (eql :any)))
  (check-type allowed-origins list)
  (check-type session-timeout (or null (real 0)))
  (check-type authenticate (or null function symbol))
  (check-type principal-test (and (or function symbol) (not null)))
  (let* ((sessions (%make-sessions session-id-function session-timeout principal-test))
         (guarded
           (middleware-cors:wrap-origin-guard
            (lambda (env)
              (block app
                (let ((principal (and authenticate (funcall authenticate env))))
                  (when (and authenticate (null principal))
                    (%log-refusal env 401 "no principal")
                    (return-from app +unauthorized-response+))
                  (%sweep-sessions server sessions)
                  (let ((rpc-protocol:*rpc-principal* principal)
                        (sid (http-server-protocol:request-header env "mcp-session-id")))
                    (when (and sid (not (%touch-session sessions sid principal)))
                      (%log-refusal env 404 "unknown or expired session")
                      (return-from app
                        '(404 (:content-type "text/plain") ("unknown or expired session"))))
                    (when (eq (getf env :request-method) :delete)
                      (return-from app
                        (cond ((null sid)
                               '(400 (:content-type "text/plain") ("Mcp-Session-Id required")))
                              (t (%drop-session server sessions sid)
                                 '(204 () ())))))
                    (let ((body (handler-case (http-server-protocol:request-body-text
                                               env :require-type "application/json")
                                  (http-server-protocol:request-body-error (c)
                                    (return-from app
                                      (http-server-protocol:request-body-error-response c))))))
                      (multiple-value-bind (kind value)
                          (rpc-protocol-json:classify-request body :batch nil :params :object)
                        (case kind
                          ((:request :notification)
                           (if (and stream (%stream-answer-p env value))
                               (lambda (responder)
                                 (let* ((rpc-protocol:*rpc-principal* principal)
                                        (response (%answer-message server env value sid sessions responder)))
                                   (when response
                                     (funcall responder response))))
                               (%answer-message server env value sid sessions)))
                          (t
                           (if (%client-answer-p body)
                               '(202 () (""))
                               (list 400
                                     '(:content-type "application/json; charset=utf-8")
                                     (list value)))))))))))
            :allowed-hosts allowed-hosts :allowed-origins allowed-origins)))
    (lambda (env)
      (cond
        ((and path (not (string= (or (getf env :path-info) "/") path)))
         '(404 (:content-type "text/plain") ("not found")))
        ((not (member (getf env :request-method) '(:post :delete)))
         '(405 (:content-type "text/plain" :allow "POST, DELETE") ("POST only")))
        (t (funcall guarded env))))))

(defclass streamable-http-rpc-transport (rpc-protocol:rpc-transport)
  ((url :initarg :url :initform nil :accessor transport-url)
   (protocol-version :initarg :protocol-version
                     :accessor transport-protocol-version
                     :initform mcp-protocol:+mcp-protocol-version+)
   (mcp-name :initarg :mcp-name :accessor transport-mcp-name
             :initform "cl-stack-mcp")
   (session-id :initarg :session-id :initform nil :accessor transport-session-id)
   (next-id :initform 0 :accessor transport-next-id)
   ;; 0.4.0
   (headers :initarg :headers :initform '() :reader transport-headers
            :documentation "Extra request headers, an alist of strings (MCP headers removed).")
   (on-notification :initarg :on-notification :initform nil
                    :accessor transport-on-notification
                    :documentation "(lambda (method params)) for notifications in an SSE response.")
   (on-request :initarg :on-request :initform nil :accessor transport-on-request
               :documentation "(lambda (method params)) → result, for requests in an SSE response.")
   (established :initform nil :accessor transport-established
                :documentation "True after the first 2xx response.")
   ;; 0.9.0 (#41)
   (tool-marks :initform (make-hash-table :test 'equal) :reader %transport-tool-marks
               :documentation "Tool name → its %MARKED-PARAMS, from tools/list; under LOCK.")
   ;; 0.8.0 (#11)
   (kind :initform :streamable-http :accessor %transport-kind
         :documentation ":STREAMABLE-HTTP, or :SSE once a legacy probe found an endpoint.")
   (endpoint :initform nil :accessor %transport-endpoint
             :documentation "The absolute POST URL of a legacy (:SSE) server.")
   (stream :initform nil :accessor %transport-stream
           :documentation "The legacy GET stream (a SERVER-STREAM) once :SSE.")
   (pending :initform (make-hash-table :test 'equal) :reader %transport-pending
            :documentation "Legacy calls waiting for their response: id → %WAITER.")
   (lock :initform (concurrency-protocol:make-lock :name "mcp-http-transport")
         :reader %transport-lock
         :documentation "Guards PENDING, KIND / ENDPOINT / STREAM and each stream's BODY and ENDED.")))

(defparameter +mcp-header-names+
  '("content-type" "accept" "mcp-protocol-version" "mcp-method" "mcp-name" "mcp-session-id")
  "Headers the transport sets itself; :HEADERS cannot override them.")

(defun %mcp-header-p (name)
  (or (member name +mcp-header-names+ :test #'string-equal)
      (uiop:string-prefix-p "mcp-param-" (string-downcase name))))

(defun %normalize-headers (headers)
  "HEADERS (alist or hash table of strings) → an alist, MCP headers removed, in order."
  (let ((pairs (cond ((null headers) '())
                     ((hash-table-p headers)
                      (loop for k being the hash-keys of headers using (hash-value v)
                            collect (cons k v)))
                     ((listp headers) headers)
                     (t (error 'type-error :datum headers :expected-type '(or list hash-table))))))
    (loop for pair in pairs
          do (check-type pair cons)
             (check-type (car pair) string)
             (check-type (cdr pair) string)
          unless (%mcp-header-p (car pair))
            collect (cons (car pair) (cdr pair)))))

(defun make-streamable-http-rpc-transport
    (&key url (protocol-version mcp-protocol:+mcp-protocol-version+)
       (mcp-name "cl-stack-mcp") headers on-notification on-request)
  "A client transport POSTing to URL. HEADERS (0.4.0): extra request headers.
ON-NOTIFICATION / ON-REQUEST (0.4.0): (lambda (method params)) for the messages
the server sends in an SSE response."
  (make-instance 'streamable-http-rpc-transport
                 :url url
                 :protocol-version protocol-version
                 :mcp-name mcp-name
                 :headers (%normalize-headers headers)
                 :on-notification on-notification
                 :on-request on-request))

(defun %close-body (body)
  "Close BODY when it is a stream (a :WANT-STREAM body); later data is not read."
  (when (streamp body)
    (close body :abort t)))

(defun %body-input (body)
  "BODY (a stream, a string or octets) as an input stream."
  (cond ((streamp body) body)
        ((stringp body) (make-string-input-stream body))
        ((vectorp body) (make-string-input-stream (encoding-protocol:decode body :encoding :utf-8)))
        (t (make-string-input-stream ""))))

(defun %sse-content-type-p (content-type)
  (and (stringp content-type)
       (search "text/event-stream" content-type :test #'char-equal)))

(defun %sse-events (body)
  "The events of the SSE text BODY, in order."
  (with-input-from-string (in body)
    (sse-protocol:collect-sse-events in)))

(defun %decode-body (body content-type)
  "The (last) JSON-RPC message of BODY. For error answers only; a 2xx SSE body
goes through %HANDLE-SSE-BODY."
  (if (%sse-content-type-p content-type)
      (let ((ev (car (last (%sse-events body)))))
        (rpc-protocol:decode-message (sse-protocol:sse-event-data ev)))
      (rpc-protocol:decode-message body)))

(defun %legacy-endpoint-event-p (events)
  (let ((first (first events)))
    (and first (equal "endpoint" (sse-protocol:sse-event-type first)))))

(defun %unsupported (transport status)
  (error 'mcp-transport-unsupported
         :url (princ-to-string (transport-url transport))
         :status status
         :message (format nil "~a: the server speaks the legacy HTTP+SSE transport (2024-11-05), which is not supported (HTTP ~a)"
                          (transport-url transport) status)))

(defun %answer-server-request (transport method params id)
  "Run ON-REQUEST for the server's request and POST the response back."
  (let* ((handler (transport-on-request transport))
         (wire (handler-case
                   (if handler
                       (rpc-protocol:encode-response (funcall handler method params) :id id)
                       (rpc-protocol:encode-error-response
                        rpc-protocol:+method-not-found+
                        (format nil "method not found: ~a" method) :id id))
                 (error (c)
                   ;; 0.9.0 (#36): an RPC-ERROR as it is, else "internal error"; the text
                   ;; of a host's error stays here.
                   (unless (typep c 'rpc-protocol:rpc-error)
                     (log-protocol:log-error "handler of a server request failed"
                                             :method method :id id
                                             :condition (%condition-type c)))
                   (rpc-protocol-json:encode-condition-response c :id id)))))
    ;; The reply's own HTTP answer (202) carries nothing for us; a failure to
    ;; deliver it must not cost the call it arrived in.
    (flet ((undelivered (reason)
             (log-protocol:warn "answer to a server request not delivered"
                                :method method :id id :reason reason)))
      (handler-case
          (let ((res (%post-wire transport method wire)))
            (http-protocol:response-data res :octets) ; read and closed
            (unless (<= 200 (http-protocol:response-status res) 299)
              (undelivered (format nil "HTTP ~a" (http-protocol:response-status res)))))
        (error (c) (undelivered (%condition-text c)))))))

(defun %event-message (event)
  "The JSON-RPC message in EVENT's data, or NIL (no data, not JSON: dropped)."
  (let ((data (sse-protocol:sse-event-data event)))
    (when (and data (plusp (length data)))
      (handler-case (rpc-protocol:decode-message data)
        (error ()
          (log-protocol:warn "event dropped, its data is not JSON" :length (length data))
          nil)))))

(defun %route-message (transport msg)
  "Route the server's message MSG: a notification to ON-NOTIFICATION, a request
to ON-REQUEST with its answer POSTed at once. → MSG when it is a response, else NIL."
  (when (hash-table-p msg)
    (multiple-value-bind (method method-p) (gethash "method" msg)
      (cond
        ((not (and method-p (stringp method))) msg)
        ((nth-value 1 (gethash "id" msg))
         (%answer-server-request transport method (gethash "params" msg) (gethash "id" msg))
         nil)
        (t
         (let ((fn (transport-on-notification transport)))
           ;; The one place a notification handler's error is dropped.
           (when fn
             (handler-case (funcall fn method (gethash "params" msg))
               (error (c)
                 (log-protocol:warn "notification handler failed"
                                    :method method :condition (%condition-type c))))))
         nil)))))

(defun %response-for-p (msg id)
  (multiple-value-bind (msg-id id-p) (gethash "id" msg)
    (and id-p (equal msg-id id))))

(defun %handle-sse-body (transport body id)
  "Route every message of the SSE text BODY in order; → the response message for ID
(or the last response when none carries ID), or NIL."
  (let ((response nil) (last-response nil))
    (dolist (ev (%sse-events body))
      (let ((msg (%route-message transport (%event-message ev))))
        (when msg
          (setf last-response msg)
          (when (and (null response) (%response-for-p msg id))
            (setf response msg)))))
    (or response last-response)))

(defun %read-sse-stream (transport body id status)
  "Route the events of the streamed SSE BODY as they arrive. → the response for
ID as soon as it is read (later events are not waited for), else at the end the
last other response, or NIL. The caller closes BODY."
  (let ((reader (sse-protocol:make-sse-reader body))
        (first t) (last-response nil))
    (loop for event = (sse-protocol:read-sse-event reader)
          while event
          do (when (shiftf first nil)
               (when (and (not (transport-established transport))
                          (equal "endpoint" (sse-protocol:sse-event-type event)))
                 (%unsupported transport status))
               (setf (transport-established transport) t))
             (let ((msg (%route-message transport (%event-message event))))
               (when msg
                 (when (%response-for-p msg id)
                   (return-from %read-sse-stream msg))
                 (setf last-response msg))))
    last-response))

;;; 0.9.0 (#41): tool parameters marked with x-mcp-header. The marks come with
;;; tools/list; a tools/call mirrors the marked arguments into Mcp-Param-* headers.
;;; For 2026-07-28 requests only, older versions do not know the mark.

(defun %modern-params-p (params)
  (mcp-protocol:modern-protocol-version-p (%body-version params)))

(defun %tool-marks (transport name)
  (concurrency-protocol:with-lock ((%transport-lock transport))
    (gethash name (%transport-tool-marks transport))))

(defun %take-tool-marks (transport result)
  "Remember the marks of the tools in RESULT, a tools/list result, and take the
tools with an invalid mark out of it."
  (let ((tools (mcp-protocol:param result "tools")))
    (when (typep tools '(and sequence (not string)))
      (flet ((acceptable-p (tool)
               (let ((name (mcp-protocol:param tool "name")))
                 (multiple-value-bind (marks problem)
                     (%marked-params (mcp-protocol:param tool "inputSchema"))
                   (when problem
                     (log-protocol:warn "tool left out of tools/list"
                                        :tool name :reason problem))
                   (concurrency-protocol:with-lock ((%transport-lock transport))
                     (if marks
                         (setf (gethash name (%transport-tool-marks transport)) marks)
                         (remhash name (%transport-tool-marks transport))))
                   (null problem)))))
        (setf (gethash "tools" result) (remove-if-not #'acceptable-p tools))))
    result))

(defun %tool-param-headers (transport method params)
  "The Mcp-Param-* headers of a modern tools/call."
  (when (and (string= method "tools/call") (%modern-params-p params))
    (%param-headers (%tool-marks transport (%param-string params "name"))
                    (mcp-protocol:param params "arguments"))))

(defun %wire-version (transport method params)
  "The MCP-Protocol-Version of a request, or NIL to send none: the version its body
names (0.9.0, #34), else the negotiated one. A body that names none is not a
2026-07-28 request, whatever TRANSPORT was made for."
  (or (%body-version params)
      (if (string= method "initialize")
          (%param-string params "protocolVersion")
          (let ((version (transport-protocol-version transport)))
            (unless (mcp-protocol:modern-protocol-version-p version)
              version)))))

(defun %mcp-headers (transport method &optional params)
  (let ((headers `(("content-type" . "application/json")
                   ("accept" . "application/json, text/event-stream")
                   ("Mcp-Method" . ,method)
                   ("Mcp-Name" . ,(%encode-header-value
                                   (or (%body-name method params)
                                       (transport-mcp-name transport))))))
        (version (%wire-version transport method params))
        (sid (transport-session-id transport)))
    (when version
      (push (cons "MCP-Protocol-Version" version) headers))
    ;; 0.9.0 (#37): INITIALIZE opens a session, so it never names one.
    (when (and sid (string/= method "initialize"))
      (push (cons "Mcp-Session-Id" sid) headers))
    ;; 0.4.0: the caller's headers after the MCP ones (none of them an MCP header).
    (append headers
            (%tool-param-headers transport method params)
            (transport-headers transport))))

(defun %store-session (transport method response)
  "Take the session id of RESPONSE, a 2xx answer to METHOD. INITIALIZE replaces the
old id, also with none (a stateless server)."
  (let* ((sid (http-protocol:response-header response "mcp-session-id"))
         (sid-p (and (stringp sid) (plusp (length sid)))))
    (when (or sid-p (string= method "initialize"))
      (concurrency-protocol:with-lock ((%transport-lock transport))
        (setf (transport-session-id transport) (and sid-p sid))))))

(defun %forget-session (transport sid)
  "0.9.0 (#37): the server no longer knows session SID, so TRANSPORT stops sending
it, unless another call has opened a new one meanwhile."
  (concurrency-protocol:with-lock ((%transport-lock transport))
    (when (and sid (equal sid (transport-session-id transport)))
      (setf (transport-session-id transport) nil))))

(defun %maybe-store-protocol-version (transport method result)
  (when (and (hash-table-p result)
             (member method '("initialize" "server/discover") :test #'string=))
    (let ((ver (gethash "protocolVersion" result)))
      (when (stringp ver)
        (setf (transport-protocol-version transport) ver))))
  result)

(defun %ensure-url (transport)
  (or (transport-url transport)
      (error 'rpc-protocol:rpc-error
             :message "streamable HTTP transport has no :url"
             :code rpc-protocol:+internal-error+)))

(defun %ensure-http-backend ()
  (unless http-protocol:*http-backend*
    (error 'rpc-protocol:rpc-error
           :message "*http-backend* is nil — bind an http-protocol backend"
           :code rpc-protocol:+internal-error+)))

(defun %post-wire (transport method wire &key params timeout)
  "POST the JSON text WIRE with the MCP and caller headers, to the legacy
endpoint once there is one. → the response; its body is a stream when the
backend streams (:WANT-STREAM T), and the caller closes it."
  (%ensure-http-backend)
  (apply #'http:post (or (%transport-endpoint transport) (%ensure-url transport))
         :content wire
         :headers (%mcp-headers transport method params)
         :want-stream t
         (when timeout (list :timeout timeout))))

(defun %call-result (transport method msg)
  (let ((result (if msg
                    (rpc-protocol-json:response-result msg)
                    (error 'rpc-protocol:rpc-error
                           :message (format nil "no JSON-RPC response to ~a" method)
                           :code rpc-protocol:+internal-error+))))
    (%maybe-store-protocol-version transport method result)
    result))

(defun %post (transport method params &key timeout id notify)
  (%with-method-span (method params :client id)
                     (let ((result (if (eq :sse (%transport-kind transport))
                                       (%legacy-send transport method params :timeout timeout :id id :notify notify)
                                       (%streamable-send transport method params :timeout timeout :id id :notify notify))))
                       (if (and (string= method "tools/list") (%modern-params-p params))
                           (%take-tool-marks transport result)
                           result))))

(defun %error-message (text content-type)
  "The JSON-RPC error message in TEXT, a non-2xx answer's body, or NIL. Only a
server that speaks this transport sends one: no reason to probe for HTTP+SSE."
  (let ((msg (ignore-errors (%decode-body text content-type))))
    (and (hash-table-p msg)
         (hash-table-p (gethash "error" msg))
         msg)))

(defun %http-error (status text message)
  "Signal the error of a non-2xx answer: MESSAGE, the JSON-RPC error of its body,
when it has one, else RPC-ERROR \"HTTP <status> <body>\"."
  (if message
      (rpc-protocol-json:response-result message)
      (error 'rpc-protocol:rpc-error
             :message (format nil "HTTP ~a~@[ ~a~]" status
                              (and (plusp (length text)) text))
             :code rpc-protocol:+internal-error+)))

(defun %streamable-send (transport method params &key timeout id notify)
  (let* ((wire (if notify
                   (rpc-protocol:encode-notification method params)
                   (rpc-protocol:encode-request method params :id id)))
         (sid (transport-session-id transport))
         (res (%post-wire transport method wire :params params :timeout timeout))
         (status (http-protocol:response-status res))
         (ctype (http-protocol:response-header res "content-type"))
         (body (http-protocol:response-body res)))
    (when (<= 200 status 299)
      (%store-session transport method res))
    ;; 0.8.0: a streamed SSE answer is routed as it arrives.
    (when (and (<= 200 status 299) (streamp body))
      (cond
        (notify
         (%close-body body)
         (setf (transport-established transport) t)
         (return-from %streamable-send t))
        ((%sse-content-type-p ctype)
         (let ((msg (unwind-protect (%read-sse-stream transport body id status)
                      (%close-body body))))
           (setf (transport-established transport) t)
           (return-from %streamable-send (%call-result transport method msg))))))
    (let* ((text (http-protocol:response-data res :text))
           (success (<= 200 status 299))
           (rpc-error (and (not success) (%error-message text ctype))))
      ;; 0.9.0 (#37): a 404 is the session's end, unless it is about the method.
      (when (and (eql status 404)
                 (not (and rpc-error
                           (eql rpc-protocol:+method-not-found+
                                (gethash "code" (gethash "error" rpc-error))))))
        (%forget-session transport sid))
      (unless (or (transport-established transport) rpc-error)
        ;; 0.8.0: 405 / 404 before the first success → probe for HTTP+SSE.
        (when (member status '(404 405))
          (when (%probe-legacy transport timeout)
            (return-from %streamable-send
              (%legacy-send transport method params :timeout timeout :id id :notify notify)))
          (when (eql status 405)
            (%unsupported transport status)))
        (when (and success (%sse-content-type-p ctype)
                   (%legacy-endpoint-event-p (ignore-errors (%sse-events text))))
          (%unsupported transport status)))
      (unless success
        (%http-error status text rpc-error))
      (setf (transport-established transport) t)
      (if notify
          t
          (%call-result transport method
                        (if (%sse-content-type-p ctype)
                            (%handle-sse-body transport text id)
                            text))))))

;;; 0.8.0 (#11): the GET stream and legacy HTTP+SSE. A SERVER-STREAM is a GET
;;; event stream read by its own thread (concurrency-protocol); its events are
;;; routed like a POST stream's, and on a legacy (:SSE) transport the responses
;;; on it wake the call waiting for their id (%WAITER in the PENDING table).
;;; The reader thread gets the opener's HTTP client context as bindings;
;;; closing the body gives it EOF, so no thread is ever killed.

(defun %thread-bindings ()
  "The opener's HTTP client context, for a thread that POSTs on its behalf.
Never the event loop itself: a loop is run by one thread."
  (list (cons 'http-protocol:*http-backend* http-protocol:*http-backend*)
        (cons 'http-protocol:*http-client* http-protocol:*http-client*)
        (cons 'event-protocol:*event-backend* event-protocol:*event-backend*)))

(defstruct (%waiter (:constructor %make-waiter ()))
  (semaphore (concurrency-protocol:make-semaphore :name "mcp-http-sse-response"))
  (message nil))

(defclass server-stream ()
  ((transport :initarg :transport :reader %stream-transport)
   (body :initarg :body :initform nil
         :documentation "The GET body (an input stream); NIL once a closer or the reader's end took it.")
   (legacy :initarg :legacy :initform nil
           :documentation "True for a legacy probe: the first event is looked at for `endpoint`.")
   (first :initform t)
   (endpoint-data :initform nil :documentation "Data of a first `endpoint` event.")
   (ready :initform (concurrency-protocol:make-semaphore :name "mcp-http-stream-ready")
          :documentation "Signalled at the first event of a legacy probe and at the end.")
   (ended :initform nil :documentation "Set (under the transport's lock) when the reader is done.")
   (failure :initform nil :documentation "0.8.1: the error the reader died of, until a closer reports it.")
   (thread :initform nil))
  (:documentation "A client's open GET stream (OPEN-SERVER-STREAM): the server's
messages outside a request, routed to the client's handlers by a reader thread."))

(defun %stream-headers (transport)
  (let ((headers `(("accept" . "text/event-stream")
                   ("MCP-Protocol-Version" . ,(transport-protocol-version transport)))))
    (when (transport-session-id transport)
      (push (cons "Mcp-Session-Id" (transport-session-id transport)) headers))
    (append headers (transport-headers transport))))

(defun %deliver-response (transport msg)
  "Hand the response MSG to the call waiting for its id; an unknown id is dropped."
  (multiple-value-bind (id id-p) (gethash "id" msg)
    (when id-p
      (let ((waiter (concurrency-protocol:with-lock ((%transport-lock transport))
                      (let ((w (gethash id (%transport-pending transport))))
                        (when w
                          (remhash id (%transport-pending transport))
                          (setf (%waiter-message w) msg)
                          w)))))
        (when waiter
          (concurrency-protocol:signal-semaphore (%waiter-semaphore waiter)))))))

(defun %fail-waiters (transport stream)
  "STREAM ended: when it is TRANSPORT's legacy stream, wake every waiting call
with :CLOSED."
  (let ((waiters (concurrency-protocol:with-lock ((%transport-lock transport))
                   (when (eq stream (%transport-stream transport))
                     (let ((ws (loop for w being the hash-values of (%transport-pending transport)
                                     collect w)))
                       (dolist (w ws) (setf (%waiter-message w) :closed))
                       (clrhash (%transport-pending transport))
                       ws)))))
    (dolist (w waiters)
      (concurrency-protocol:signal-semaphore (%waiter-semaphore w)))))

(defun %stream-event (stream event)
  (with-slots (transport legacy first endpoint-data ready) stream
    (if (and legacy (shiftf first nil))
        (progn
          (when (equal "endpoint" (sse-protocol:sse-event-type event))
            (setf endpoint-data (sse-protocol:sse-event-data event)))
          (concurrency-protocol:signal-semaphore ready))
        (let ((msg (%route-message transport (%event-message event))))
          (when msg
            (%deliver-response transport msg))))))

(defun %stream-ended (stream)
  (with-slots (transport body ended ready) stream
    (%close-body (concurrency-protocol:with-lock ((%transport-lock transport))
                   (setf ended t)
                   (shiftf body nil)))
    (concurrency-protocol:signal-semaphore ready)
    (%fail-waiters transport stream)))

(defun %run-stream (stream input)
  "The reader thread: route INPUT's events until its end, then mark STREAM ended.
Another error ends it too and is kept for CLOSE-SERVER-STREAM (0.8.1)."
  (let ((reader (sse-protocol:make-sse-reader input)))
    (unwind-protect
         (handler-case
             ;; Policy for this thread (no caller can set one): an event past
             ;; the SSE limits is dropped, the stream goes on.
             (handler-bind ((sse-protocol:sse-parse-limit-error #'sse-protocol:skip-event))
               (loop for event = (sse-protocol:read-sse-event reader)
                     while event
                     do (%stream-event stream event))
               (log-protocol:info "server stream ended"))
           ;; The connection broke, or the body was closed under the read:
           ;; that is the stream's end.
           ((or http-protocol:http-error stream-error) (c)
             (log-protocol:info "server stream ended" :condition (%condition-text c)))
           (error (c)
             (log-protocol:warn "server stream reader failed" :condition (%condition-text c))
             (concurrency-protocol:with-lock ((%transport-lock (%stream-transport stream)))
               (setf (slot-value stream 'failure) c))))
      (%stream-ended stream))))

(defun %start-reader (stream input)
  (setf (slot-value stream 'thread)
        (concurrency-protocol:make-thread (lambda () (%run-stream stream input))
                                          :name "mcp-http-server-stream"
                                          :initial-bindings (%thread-bindings))))

(defun %open-stream (transport &key legacy)
  "GET TRANSPORT's URL for its event stream. → (values SERVER-STREAM status);
the stream is NIL (and the body closed) unless the answer is a 2xx event stream."
  (%ensure-http-backend)
  (let* ((sid (transport-session-id transport))
         (res (http:get (%ensure-url transport)
                        :headers (%stream-headers transport)
                        :want-stream t
                        ;; a long-lived stream: a connect limit, no total.
                        :timeout '(:connect 30)))
         (status (http-protocol:response-status res))
         (ctype (http-protocol:response-header res "content-type"))
         (body (http-protocol:response-body res)))
    (cond
      ((and (<= 200 status 299) (%sse-content-type-p ctype))
       (let* ((input (%body-input body))
              (stream (make-instance 'server-stream :transport transport
                                                    :legacy legacy :body input))
              (started nil))
         ;; 0.8.1 (#31): no reader, no open body.
         (unwind-protect (progn (%start-reader stream input) (setf started t))
           (unless started (%close-body input)))
         (values stream status)))
      (t
       (when (eql status 404)
         (%forget-session transport sid))
       (%close-body body)
       (values nil status)))))

(defun open-server-stream (client)
  "GET the MCP endpoint of CLIENT (an MCP-CLIENT on this backend) for the
server's messages outside a request. → a SERVER-STREAM, or NIL when the server
answers 405 (it offers none). Its notifications go to the client's handlers and
its requests are answered by POST, from the stream's reader thread. On a legacy
(:SSE) transport → the transport's own stream. Another answer → RPC-ERROR."
  (let ((transport (mcp-protocol:mcp-client-transport client)))
    (check-type transport streamable-http-rpc-transport)
    (or (%transport-stream transport)
        (multiple-value-bind (stream status) (%open-stream transport)
          (cond (stream stream)
                ((eql status 405) nil)
                (t (error 'rpc-protocol:rpc-error
                          :message (format nil "GET ~a: HTTP ~a, not an event stream"
                                           (transport-url transport) status)
                          :code rpc-protocol:+internal-error+)))))))

(defun close-server-stream (stream)
  "Close STREAM and stop its reader; does not wait for the server. A no-op on a
closed stream. → STREAM. A reader that died of an error (not the connection's
end) → RPC-PROTOCOL:RPC-TRANSPORT-ERROR naming it, from the first close (0.8.1)."
  (check-type stream server-stream)
  (with-slots (transport body thread) stream
    (let ((b (concurrency-protocol:with-lock ((%transport-lock transport))
               (shiftf body nil))))
      ;; The reader's blocked read returns at EOF.
      (%close-body b)
      (unless (eq thread (concurrency-protocol:current-thread))
        (concurrency-protocol:join-thread thread)))
    (let ((failure (concurrency-protocol:with-lock ((%transport-lock transport))
                     (shiftf (slot-value stream 'failure) nil))))
      (when failure
        (error 'rpc-protocol:rpc-transport-error
               :message (format nil "the event stream's reader failed: ~a" failure)
               :code rpc-protocol:+internal-error+))))
  stream)

(defun server-stream-open-p (stream)
  "True while STREAM's reader runs."
  (check-type stream server-stream)
  (with-slots (transport ended) stream
    (concurrency-protocol:with-lock ((%transport-lock transport))
      (not ended))))

(defun transport-kind (transport)
  "The wire TRANSPORT speaks: :STREAMABLE-HTTP, or :SSE (the 2024-11-05 HTTP+SSE
transport, found by a probe after a 405 / 404 before the first success)."
  (check-type transport streamable-http-rpc-transport)
  (%transport-kind transport))

(defun %resolve-endpoint (url data)
  "The endpoint event's DATA resolved against URL (http-protocol's base-URL merge, query kept)."
  (http-protocol:apply-client-base-url!
   (make-instance 'http-protocol:http-client :base-url (princ-to-string url))
   (http-protocol:make-http-request :method :post :url (string-trim '(#\Space #\Tab #\Return #\Newline) data))))

(defun %same-origin-p (a b)
  "True when URLs A and B share scheme, host (any case) and port (the scheme's
default when absent)."
  (let ((a (quri:uri a)) (b (quri:uri b)))
    (and (quri:uri-scheme a)
         (string-equal (quri:uri-scheme a) (quri:uri-scheme b))
         (quri:uri-host a)
         (string-equal (quri:uri-host a) (quri:uri-host b))
         (eql (quri:uri-port a) (quri:uri-port b)))))

(defun %probe-legacy (transport timeout)
  "GET TRANSPORT's URL as a 2024-11-05 server's event stream. → T when its first
event is `endpoint` and the transport now speaks :SSE, else NIL (the stream closed)."
  (let ((stream (%open-stream transport :legacy t)))
    (when stream
      (concurrency-protocol:wait-on-semaphore (slot-value stream 'ready)
                                              :timeout (or timeout 30))
      (let ((data (slot-value stream 'endpoint-data)))
        (cond
          ((and data (plusp (length data)))
           (let ((endpoint (%resolve-endpoint (transport-url transport) data)))
             ;; 0.8.1 (#30): the spec puts the endpoint on the stream's origin; another
             ;; origin would get the caller's headers (Authorization included).
             (unless (%same-origin-p (transport-url transport) endpoint)
               (close-server-stream stream)
               (error 'mcp-cross-origin-endpoint
                      :url (transport-url transport) :endpoint endpoint
                      :message "the legacy HTTP+SSE endpoint is on another origin"))
             (unless (concurrency-protocol:with-lock ((%transport-lock transport))
                       (unless (eq :sse (%transport-kind transport))
                         (setf (%transport-endpoint transport) endpoint
                               (%transport-stream transport) stream
                               (%transport-kind transport) :sse
                               (transport-established transport) t)))
               ;; Another call switched first: use its stream.
               (close-server-stream stream))
             t))
          (t
           (close-server-stream stream)
           nil))))))

(defun %register-waiter (transport id)
  (let ((reason (concurrency-protocol:with-lock ((%transport-lock transport))
                  (let ((stream (%transport-stream transport)))
                    (cond
                      ((or (null stream) (slot-value stream 'ended)) :closed)
                      ((eq (slot-value stream 'thread) (concurrency-protocol:current-thread))
                       :reader)
                      (t (setf (gethash id (%transport-pending transport)) (%make-waiter))))))))
    (case reason
      (:closed
       (error 'rpc-protocol:rpc-transport-error
              :message "the HTTP+SSE stream is closed"
              :code rpc-protocol:+internal-error+))
      (:reader
       (error 'rpc-protocol:rpc-transport-error
              :message "a handler on the HTTP+SSE stream cannot wait for a response on it"
              :code rpc-protocol:+internal-error+))
      (t reason))))

(defun %release-waiter (transport id)
  "Forget the call waiting for ID. → true when it was still waiting."
  (concurrency-protocol:with-lock ((%transport-lock transport))
    (remhash id (%transport-pending transport))))

(defun %legacy-post (transport method wire &key params timeout)
  "POST WIRE to the legacy endpoint; its answer (202) is read and closed. A
non-2xx answer → its JSON-RPC error when the body is one (0.8.1), else RPC-ERROR."
  (let* ((res (%post-wire transport method wire :params params :timeout timeout))
         (status (http-protocol:response-status res))
         (text (http-protocol:response-data res :text)))
    (unless (<= 200 status 299)
      (%http-error status text
                   (%error-message text (http-protocol:response-header res "content-type"))))
    t))

(defun %legacy-send (transport method params &key timeout id notify)
  "Send METHOD on a legacy (:SSE) transport: POST to the endpoint; a request's
response comes on the stream. TIMEOUT bounds the POST and the wait."
  (if notify
      (%legacy-post transport method (rpc-protocol:encode-notification method params)
                    :params params :timeout timeout)
      (let ((waiter (%register-waiter transport id)))
        (unwind-protect
             (progn
               (%legacy-post transport method (rpc-protocol:encode-request method params :id id)
                             :params params :timeout timeout)
               (unless (concurrency-protocol:wait-on-semaphore (%waiter-semaphore waiter)
                                                               :timeout timeout)
                 (when (%release-waiter transport id)
                   (error 'rpc-protocol:rpc-timeout
                          :message (format nil "no response to ~a within ~a s" method timeout)
                          :code rpc-protocol:+internal-error+)))
               (let ((msg (%waiter-message waiter)))
                 (when (eq msg :closed)
                   (error 'rpc-protocol:rpc-transport-error
                          :message (format nil "the HTTP+SSE stream ended before the response to ~a" method)
                          :code rpc-protocol:+internal-error+))
                 (%call-result transport method msg)))
          (%release-waiter transport id)))))

(defun %next-id (transport)
  "TRANSPORT's next request id; the reader thread calls too (0.8.1, #31)."
  (concurrency-protocol:with-lock ((%transport-lock transport))
    (incf (transport-next-id transport))))

(defparameter +max-tool-pages+ 100
  "Pages of tools/list read to find one tool's marks.")

(defun %refresh-tool-marks (transport params timeout)
  "Read tools/list until it names the tool PARAMS call. → true when its marks are not
the ones the refused call was sent with."
  (let* ((name (%param-string params "name"))
         (before (%tool-marks transport name))
         (cursor :omit))
    (loop repeat +max-tool-pages+
          do (let ((page (%post transport "tools/list"
                                (mcp-protocol:json-object
                                 "_meta" (mcp-protocol:param params "_meta")
                                 "cursor" cursor)
                                :timeout timeout :id (%next-id transport))))
               (setf cursor (%param-string page "nextCursor"))
               (when (or (null cursor)
                         (find name (mcp-protocol:param page "tools")
                               :key (lambda (tool) (mcp-protocol:param tool "name"))
                               :test #'equal))
                 (return))))
    (not (equal before (%tool-marks transport name)))))

(defun %call-tool (transport params timeout id)
  "A modern tools/call. Refused for its headers, it reads the tool's definition again
and is sent once more when the marks have changed (or were never read)."
  (flet ((call () (%post transport "tools/call" params :timeout timeout :id id)))
    (handler-case (call)
      (rpc-protocol:rpc-error (c)
        (if (and (eql mcp-protocol:+mcp-error-header-mismatch+
                      (rpc-protocol:rpc-error-code c))
                 (%refresh-tool-marks transport params timeout))
            (call)
            (error c))))))

(defmethod rpc-protocol:backend-rpc-call
    ((transport streamable-http-rpc-transport) method params &key timeout id)
  (let ((id (or id (%next-id transport))))
    (if (and (string= method "tools/call") (%modern-params-p params))
        (%call-tool transport params timeout id)
        (%post transport method params :timeout timeout :id id))))

(defmethod rpc-protocol:backend-rpc-notify
    ((transport streamable-http-rpc-transport) method params)
  (%post transport method params :notify t)
  t)

(defparameter +end-session-timeout+ 10
  "Seconds RPC-CLOSE waits for the DELETE of its session.")

(defun %end-session (transport)
  "DELETE TRANSPORT's session on the server, when there is one (0.9.0, #37). Best
effort: a server may refuse (405) or be gone, and the session then times out."
  (let ((sid (transport-session-id transport)))
    (when sid
      (handler-case
          (progn
            (%ensure-http-backend)
            (http:delete (%ensure-url transport)
                         :headers (%stream-headers transport)
                         :timeout +end-session-timeout+))
        (error (c)
          (log-protocol:info "session not ended on the server"
                             :condition (%condition-text c))))
      (%forget-session transport sid))))

(defmethod rpc-protocol:backend-rpc-close ((transport streamable-http-rpc-transport) &key)
  "End the session on the server (a DELETE, 0.9.0) and close the legacy GET stream
and its reader, when there is one. A no-op the second time."
  (%end-session transport)
  (let ((stream (%transport-stream transport)))
    (when stream
      (close-server-stream stream)))
  transport)

(defmethod rpc-protocol:backend-rpc-serve
    ((transport streamable-http-rpc-transport) handler &key)
  (declare (ignore handler))
  (error 'rpc-protocol:rpc-error
         :message "use backend-mcp-serve / make-mcp-app, not rpc-serve on this transport"
         :code rpc-protocol:+internal-error+))

(defmethod mcp-protocol:backend-mcp-connect
    ((backend streamable-http-mcp-backend) &key url headers
                                             (era :unknown) (probe nil)
                                             name version
                                             protocol-version
                                             roots sampling-handler elicitation-handler
                                             log-handler progress-handler
                                             on-tools-changed notification-hook)
  (let ((client (make-instance 'mcp-protocol:mcp-client
                               :era era
                               :name (or name "cl-stack-mcp")
                               :version (or version "0.1.0")
                               :protocol-version
                               (or protocol-version
                                   mcp-protocol:+mcp-protocol-version+)
                               :roots roots
                               :sampling-handler sampling-handler
                               :elicitation-handler elicitation-handler
                               :log-handler log-handler
                               :progress-handler progress-handler
                               :on-tools-changed on-tools-changed
                               :notification-hook notification-hook)))
    (multiple-value-bind (on-notification on-request)
        (mcp-protocol:mcp-client-transport-handlers client)
      (setf (mcp-protocol:mcp-client-transport client)
            (make-streamable-http-rpc-transport
             :url url
             :protocol-version (or protocol-version mcp-protocol:+mcp-protocol-version+)
             :mcp-name (or name "cl-stack-mcp")
             :headers headers
             :on-notification on-notification
             :on-request on-request)))
    (when probe
      (mcp-protocol:mcp-initialize client)
      (let ((ver (mcp-protocol:mcp-client-protocol-version client))
            (transport (mcp-protocol:mcp-client-transport client)))
        (when (stringp ver)
          (setf (transport-protocol-version transport) ver))))
    client))

(defmethod mcp-protocol:backend-mcp-serve
    ((backend streamable-http-mcp-backend) server
     &key (host "127.0.0.1") (port 8080) (path "/")
       allowed-origins allowed-hosts authenticate (principal-test #'equal)
       (session-id-function #'%default-session-id) (session-timeout 3600))
  "Serve SERVER over HTTP (MAKE-MCP-APP; its keys pass through, :AUTHENTICATE too).
   On HTTP-SERVER-PROTOCOL:*HTTP-SERVER-BACKEND*, or http-server-backend-async
   when that is NIL (0.7.0). → the HTTP-SERVER-PROTOCOL server (SERVER-PORT, STOP)."
  (http-server-protocol:serve (make-mcp-app server :path path
                                                   :allowed-origins allowed-origins
                                                   :allowed-hosts allowed-hosts
                                                   :authenticate authenticate
                                                   :principal-test principal-test
                                                   :session-id-function session-id-function
                                                   :session-timeout session-timeout
                                                   :stream t)
                              :host host :port port
                              :backend (or http-server-protocol:*http-server-backend*
                                           (http-server-backend-async:make-async-backend))))

(use-streamable-http-mcp-backend)
