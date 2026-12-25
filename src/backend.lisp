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
;;;   are dropped. The body is read whole before it is handled, so a server
;;;   that waits for the answer to its request before it ends the stream is
;;;   not served; there is no GET stream (notifications outside a request do
;;;   not arrive).
;;;
;;; Legacy HTTP+SSE (2024-11-05: a GET event stream that names a POST
;;;   endpoint). Before the first successful response, an answer that shows
;;;   that transport signals MCP-TRANSPORT-UNSUPPORTED (an MCP-PROTOCOL:MCP-ERROR,
;;;   so MCP-INITIALIZE's discover fallback and %RPC-CALL pass it through
;;;   unchanged): HTTP 405 (the endpoint exists but takes no POST: the legacy
;;;   GET stream), or a 2xx SSE body whose first event is "endpoint". Readers:
;;;   MCP-TRANSPORT-UNSUPPORTED-URL, -TRANSPORT (:SSE), -STATUS. A host reports
;;;   it per server ("transport sse is not supported yet"). Other HTTP errors
;;;   stay RPC-ERRORs as before.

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

(defclass streamable-http-mcp-backend (mcp-protocol:mcp-backend) ())

(defun make-streamable-http-mcp-backend ()
  (make-instance 'streamable-http-mcp-backend))

(defun use-streamable-http-mcp-backend ()
  (setf mcp-protocol:*mcp-backend* (make-streamable-http-mcp-backend)))

(defun %header (env name)
  (let ((headers (getf env :headers)))
    (cond
      ((hash-table-p headers)
       (or (gethash name headers)
           (gethash (string-downcase name) headers)))
      ((listp headers)
       (cdr (assoc name headers :test #'string-equal)))
      (t nil))))

(defun %wants-sse (env)
  (let ((accept (or (getf env :accept) (%header env "accept") "")))
    (and (stringp accept)
         (search "text/event-stream" accept :test #'char-equal))))

(defun %octets-to-string (octets)
  (babel:octets-to-string octets :encoding :utf-8))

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

(defstruct (%sessions (:constructor %make-sessions (id-function timeout)))
  id-function
  timeout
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

(defun %touch-session (sessions id principal)
  "T when ID is a live session opened by PRINCIPAL (EQUAL); its idle clock starts again."
  (concurrency-protocol:with-lock ((%sessions-lock sessions))
    (let ((entry (gethash id (%sessions-table sessions))))
      (when (and entry (equal (cdr entry) principal))
        (setf (car entry) (%now))
        t))))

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

(defun %header-mismatch (id message)
  (list 400
        '(:content-type "application/json; charset=utf-8")
        (list (rpc-protocol:encode-error-response
               mcp-protocol:+mcp-error-header-mismatch+
               message
               :id id))))

(defun %check-mcp-headers (env method params id)
  "HeaderMismatch (-32020) / HTTP 400 when MCP-* disagrees with the JSON-RPC body."
  (let ((h-ver (%header env "mcp-protocol-version"))
        (h-method (%header env "mcp-method"))
        (h-name (%header env "mcp-name"))
        (b-ver (mcp-protocol:param (mcp-protocol:param params "_meta")
                                   "io.modelcontextprotocol/protocolVersion"))
        (b-name (or (mcp-protocol:param params "name")
                    (mcp-protocol:param params "uri"))))
    (cond
      ((and h-ver b-ver (not (string-equal h-ver b-ver)))
       (%header-mismatch id "MCP-Protocol-Version does not match _meta.protocolVersion"))
      ((and h-method method (not (string-equal h-method method)))
       (%header-mismatch id "Mcp-Method does not match JSON-RPC method"))
      ((and h-name b-name (member method '("tools/call" "prompts/get" "resources/read")
                                  :test #'string=)
            (not (string-equal h-name b-name)))
       (%header-mismatch id "Mcp-Name does not match tool/prompt name or resource URI"))
      (t nil))))

(defun %run-method (server env method params id id-present)
  "Dispatch METHOD → (values RESPONSE OK-P)."
  (handler-case
      (let* ((sse (%wants-sse env))
             (notes '())
             (result (let ((mcp-protocol:*mcp-notifier*
                             (lambda (note-method note-params)
                               (when sse
                                 (push (rpc-protocol:encode-notification note-method note-params)
                                       notes)))))
                       (mcp-protocol:dispatch-mcp-method server method params))))
        (values
         (cond
           ((not id-present)
            '(202 () ("")))
           (sse
            (list 200
                  '(:content-type "text/event-stream; charset=utf-8"
                    :cache-control "no-cache")
                  (mapcar (lambda (data)
                            (sse-protocol:encode-sse-event
                             (sse-protocol:make-sse-event :event "message" :data data)))
                          (append (reverse notes)
                                  (list (rpc-protocol:encode-response result :id id))))))
           (t
            (list 200
                  '(:content-type "application/json; charset=utf-8")
                  (list (rpc-protocol:encode-response result :id id)))))
         t))
    (rpc-protocol:rpc-error (c)
      (values (list (if (eql (rpc-protocol:rpc-error-code c)
                             mcp-protocol:+mcp-error-header-mismatch+)
                        400
                        200)
                    '(:content-type "application/json; charset=utf-8")
                    (list (rpc-protocol:encode-error-response
                           (rpc-protocol:rpc-error-code c)
                           (or (rpc-protocol:rpc-error-message c) "rpc error")
                           :id id :data (rpc-protocol:rpc-error-data c))))
              nil))
    (mcp-protocol:mcp-error (c)
      (values (list 200
                    '(:content-type "application/json; charset=utf-8")
                    (list (rpc-protocol:encode-error-response
                           (or (mcp-protocol:mcp-error-code c)
                               rpc-protocol:+internal-error+)
                           (or (mcp-protocol:mcp-error-message c) "mcp error")
                           :id id :data (mcp-protocol:mcp-error-data c))))
              nil))
    ;; 0.5.0 (#17): anything else is a server fault; its text (paths, values)
    ;; stays on the server.
    (error (c)
      (values (list 200
                    '(:content-type "application/json; charset=utf-8")
                    (list (rpc-protocol-json:encode-condition-response c :id id)))
              nil))))

(defun %answer-message (server env msg sid sessions)
  "The response to request object MSG, in session SID (or a new or one-off one)."
  (let* ((method (gethash "method" msg))
         (raw-params (gethash "params" msg))
         (params (if (hash-table-p raw-params) raw-params (mcp-protocol:json-object)))
         (id-present (nth-value 1 (gethash "id" msg)))
         (id (gethash "id" msg)))
    (let ((mismatch (%check-mcp-headers env method params id)))
      (when mismatch
        (return-from %answer-message mismatch)))
    (flet ((run () (%run-method server env method params id id-present))
           (run-alone ()
             (mcp-protocol:with-mcp-session (server (make-symbol "REQUEST"))
               (values (%run-method server env method params id id-present)))))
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
  (let* ((value (%header env "authorization"))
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

(defun make-mcp-app (server &key path allowed-origins allowed-hosts authenticate
                              (session-id-function #'%default-session-id)
                              (session-timeout 3600))
  "Clack app: POST JSON-RPC. Accept: text/event-stream → SSE message event.
   DELETE with Mcp-Session-Id ends that session; other methods are 405.
   Host and Origin are checked (403) by MIDDLEWARE-CORS:WRAP-ORIGIN-GUARD:
   ALLOWED-HOSTS adds names to localhost, 127.0.0.1 and [::1] (:ANY: no Host
   check), ALLOWED-ORIGINS replaces the Origin rule. AUTHENTICATE (0.7.0): a
   function of the env → principal, or NIL → 401 with WWW-Authenticate: Bearer
   (see BEARER-AUTHENTICATOR); without it every caller is anonymous (NIL). The
   principal is RPC-PROTOCOL:*RPC-PRINCIPAL* in the handlers, and a session
   serves only the principal that opened it (another gets 404). Header/body mismatch →
   -32020 / 400. A body RPC-PROTOCOL-JSON:CLASSIFY-REQUEST refuses (not JSON, a
   batch, not a JSON-RPC 2.0 request object, params not an object) → 400 with
   -32700 / -32600; a client's answer to a server request → 202.
   JSON-RPC notifications (no id) → 202 empty body. Server notifications sent while a
   request is handled (progress, log) precede the response as SSE message events; with
   a plain JSON response they are dropped. Request bodies:
   HTTP-SERVER-PROTOCOL:REQUEST-BODY-TEXT with :REQUIRE-TYPE \"application/json\"
   (limit *MAX-REQUEST-BODY-BYTES*); a Content-Type other than application/json → 415,
   a body error answers its status (413, 400). A handler condition other than an
   RPC-ERROR or MCP-ERROR answers -32603 (RPC-PROTOCOL-JSON:ENCODE-CONDITION-RESPONSE).
   Sessions: SESSION-ID-FUNCTION (→ a visible-ASCII string, or NIL for none) names the
   session a successful initialize opens; SESSION-TIMEOUT seconds idle (NIL: never)
   end it. MCP-PROTOCOL:*MCP-SESSION* is bound per request."
  (check-type allowed-hosts (or list (eql :any)))
  (check-type allowed-origins list)
  (check-type session-timeout (or null (real 0)))
  (check-type authenticate (or null function symbol))
  (let* ((sessions (%make-sessions session-id-function session-timeout))
         (guarded
           (middleware-cors:wrap-origin-guard
            (lambda (env)
              (block app
                (let ((principal (and authenticate (funcall authenticate env))))
                  (when (and authenticate (null principal))
                    (return-from app +unauthorized-response+))
                  (%sweep-sessions server sessions)
                  (let ((rpc-protocol:*rpc-principal* principal)
                        (sid (%header env "mcp-session-id")))
                    (when (and sid (not (%touch-session sessions sid principal)))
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
                           (%answer-message server env value sid sessions))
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
                :documentation "True after the first 2xx response.")))

(defparameter +mcp-header-names+
  '("content-type" "accept" "mcp-protocol-version" "mcp-method" "mcp-name" "mcp-session-id")
  "Headers the transport sets itself; :HEADERS cannot override them.")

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
          unless (member (car pair) +mcp-header-names+ :test #'string-equal)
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

(defun %body-string (response)
  (let ((b (http-protocol:response-body response)))
    (cond
      ((stringp b) b)
      ((and (vectorp b) (not (stringp b)))
       (%octets-to-string b))
      (t ""))))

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
                 (rpc-protocol:rpc-error (c)
                   (rpc-protocol:encode-error-response
                    (or (rpc-protocol:rpc-error-code c) rpc-protocol:+internal-error+)
                    (or (rpc-protocol:rpc-error-message c) "rpc error")
                    :id id :data (rpc-protocol:rpc-error-data c)))
                 (error (c)
                   (rpc-protocol:encode-error-response
                    rpc-protocol:+internal-error+ (princ-to-string c) :id id)))))
    ;; The reply's own HTTP answer (202) carries nothing for us; a failure to
    ;; deliver it must not cost the call it arrived in.
    (ignore-errors (%post-wire transport method wire))))

(defun %handle-sse-body (transport body id)
  "Route every message of the SSE BODY in order; → the response message for ID
(or the last response when none carries ID), or NIL."
  (let ((response nil) (last-response nil))
    (dolist (ev (%sse-events body))
      (let* ((data (sse-protocol:sse-event-data ev))
             (msg (and data (plusp (length data)) (ignore-errors (rpc-protocol:decode-message data)))))
        (when (hash-table-p msg)
          (multiple-value-bind (method method-p) (gethash "method" msg)
            (multiple-value-bind (msg-id id-p) (gethash "id" msg)
              (cond
                ((and method-p (stringp method) (not id-p))
                 (let ((fn (transport-on-notification transport)))
                   (when fn
                     (ignore-errors (funcall fn method (gethash "params" msg))))))
                ((and method-p (stringp method))
                 (%answer-server-request transport method (gethash "params" msg) msg-id))
                (t
                 (setf last-response msg)
                 (when (and id-p (equal msg-id id) (null response))
                   (setf response msg)))))))))
    (or response last-response)))

(defun %param-string (params key)
  (when (hash-table-p params)
    (let ((v (gethash key params)))
      (and (stringp v) v))))

(defun %mcp-name-for (method params default)
  "Modern HTTP: Mcp-Name is the tool/prompt name or resource URI, not the client name."
  (or (and (member method '("tools/call" "prompts/get") :test #'string=)
           (%param-string params "name"))
      (and (string= method "resources/read")
           (%param-string params "uri"))
      default))

(defun %mcp-headers (transport method &optional params)
  (let ((headers `(("content-type" . "application/json")
                   ("accept" . "application/json, text/event-stream")
                   ("MCP-Protocol-Version" . ,(transport-protocol-version transport))
                   ("Mcp-Method" . ,method)
                   ("Mcp-Name" . ,(%mcp-name-for method params
                                                 (transport-mcp-name transport))))))
    (when (transport-session-id transport)
      (push (cons "Mcp-Session-Id" (transport-session-id transport)) headers))
    ;; 0.4.0: the caller's headers after the MCP ones (none of them an MCP header).
    (append headers (transport-headers transport))))

(defun %maybe-store-session (transport response)
  (let ((sid (http-protocol:response-header response "mcp-session-id")))
    (when (and sid (stringp sid) (plusp (length sid)))
      (setf (transport-session-id transport) sid)))
  transport)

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
  "POST the JSON text WIRE with the MCP and caller headers. → the response."
  (%ensure-http-backend)
  (apply #'http:post (%ensure-url transport)
         :content wire
         :headers (%mcp-headers transport method params)
         (when timeout (list :timeout timeout))))

(defun %post (transport method params &key timeout id notify)
  (let* ((body (if notify
                   (rpc-protocol:encode-notification method params)
                   (rpc-protocol:encode-request method params :id id)))
         (res (%post-wire transport method body :params params :timeout timeout))
         (status (http-protocol:response-status res))
         (ctype (http-protocol:response-header res "content-type"))
         (text (%body-string res)))
    (%maybe-store-session transport res)
    (unless (transport-established transport)
      (when (or (eql status 405)
                (and (<= 200 status 299) (%sse-content-type-p ctype)
                     (%legacy-endpoint-event-p (ignore-errors (%sse-events text)))))
        (%unsupported transport status)))
    (cond
      ((<= 200 status 299)
       (setf (transport-established transport) t)
       (cond
         (notify t)
         (t
          (let* ((msg (if (%sse-content-type-p ctype)
                          (%handle-sse-body transport text id)
                          text))
                 (result (if msg
                             (rpc-protocol-json:response-result msg)
                             (error 'rpc-protocol:rpc-error
                                    :message (format nil "no JSON-RPC response to ~a" method)
                                    :code rpc-protocol:+internal-error+))))
            (%maybe-store-protocol-version transport method result)
            result))))
      (t
       (let ((msg (ignore-errors (%decode-body text ctype))))
         (if (and msg (hash-table-p msg) (gethash "error" msg))
             (rpc-protocol-json:response-result msg)
             (error 'rpc-protocol:rpc-error
                    :message (format nil "HTTP ~a~@[ ~a~]" status
                                     (and (plusp (length text)) text))
                    :code rpc-protocol:+internal-error+)))))))

;;; 0.8.0 (#11) contract stubs: the GET stream and the transport kind. The
;;; team-solve run replaces them; see .team-solve/task.md and the brief.

(defclass server-stream ()
  ()
  (:documentation "A client's open GET stream (OPEN-SERVER-STREAM): the server's
messages outside a request, routed to the client's handlers by a reader thread."))

(defun open-server-stream (client)
  "GET the MCP endpoint of CLIENT (an MCP-CLIENT on this backend) for the
server's messages outside a request. → a SERVER-STREAM, or NIL when the server
answers 405 (it offers none)."
  (declare (ignore client))
  (error "open-server-stream: not implemented yet (#11)"))

(defun close-server-stream (stream)
  "Close STREAM and stop its reader; does not wait for the server. A no-op when
already closed."
  (declare (ignore stream))
  (error "close-server-stream: not implemented yet (#11)"))

(defun server-stream-open-p (stream)
  "True while STREAM's reader runs."
  (declare (ignore stream))
  (error "server-stream-open-p: not implemented yet (#11)"))

(defun transport-kind (transport)
  "The wire TRANSPORT speaks: :STREAMABLE-HTTP, or :SSE (the 2024-11-05 HTTP+SSE
transport) once a probe found a legacy server."
  (declare (ignore transport))
  (error "transport-kind: not implemented yet (#11)"))

(defmethod rpc-protocol:backend-rpc-call
    ((transport streamable-http-rpc-transport) method params &key timeout id)
  (%post transport method params
         :timeout timeout
         :id (or id (incf (transport-next-id transport)))))

(defmethod rpc-protocol:backend-rpc-notify
    ((transport streamable-http-rpc-transport) method params)
  (%post transport method params :notify t)
  t)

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
       allowed-origins allowed-hosts authenticate
       (session-id-function #'%default-session-id) (session-timeout 3600))
  "Serve SERVER over HTTP (MAKE-MCP-APP; its keys pass through, :AUTHENTICATE too).
   On HTTP-SERVER-PROTOCOL:*HTTP-SERVER-BACKEND*, or http-server-backend-async
   when that is NIL (0.7.0). → the HTTP-SERVER-PROTOCOL server (SERVER-PORT, STOP)."
  (http-server-protocol:serve (make-mcp-app server :path path
                                                   :allowed-origins allowed-origins
                                                   :allowed-hosts allowed-hosts
                                                   :authenticate authenticate
                                                   :session-id-function session-id-function
                                                   :session-timeout session-timeout)
                              :host host :port port
                              :backend (or http-server-protocol:*http-server-backend*
                                           (http-server-backend-async:make-async-backend))))

(use-streamable-http-mcp-backend)
