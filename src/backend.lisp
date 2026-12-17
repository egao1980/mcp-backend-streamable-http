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
;;;
;;; A request passes when its Host header names the server and its Origin,
;;; when there is one, does too. Names: "localhost", "127.0.0.1" and "[::1]",
;;; plus the caller's :ALLOWED-HOSTS ("name" or "name:port"). An entry
;;; without a port matches the port the server is bound to (the env's
;;; :SERVER-PORT; any port when the env has none). A Host without a port
;;; means the scheme's default. Names and ports compare exactly (no
;;; prefixes), case-insensitively. A missing or malformed Host is refused.
;;; :ALLOWED-HOSTS :ANY turns the Host check off (a proxy in front checks
;;; it); an Origin must then name the request's Host.
;;; :ALLOWED-ORIGINS, when given, replaces the Origin rule: the Origin must be
;;; one of them (STRING-EQUAL). No Origin (not a browser) passes the Origin
;;; rule. A refusal answers 403.

(defparameter *loopback-hosts* '("localhost" "127.0.0.1" "[::1]")
  "Host names every app accepts.")

(defun %parse-port (string)
  (and (<= 1 (length string) 5)
       (every #'digit-char-p string)
       (let ((n (parse-integer string)))
         (and (<= 1 n 65535) n))))

(defun %host-name-char-p (c)
  (or (char<= #\a c #\z) (char<= #\0 c #\9) (member c '(#\. #\- #\_))))

(defun %split-host-port (string)
  "\"name[:port]\" or \"[v6][:port]\" → (values NAME PORT-or-NIL), NAME lower-cased;
NIL when STRING is not one."
  (when (and (stringp string) (plusp (length string)))
    (let* ((s (string-downcase string))
           (bracket (char= (char s 0) #\[))
           (close (and bracket (position #\] s)))
           (end (cond (close (1+ close))
                      (bracket nil)
                      (t (or (position #\: s) (length s)))))
           (name (and end (subseq s 0 end)))
           (rest (and end (subseq s end))))
      (when (and name
                 (if bracket
                     (and (> (length name) 2)
                          (every (lambda (c) (or (digit-char-p c 16) (member c '(#\: #\.))))
                                 (subseq name 1 (1- (length name)))))
                     (and (plusp (length name)) (every #'%host-name-char-p name))))
        (cond ((zerop (length rest)) (values name nil))
              ((char= (char rest 0) #\:)
               (let ((port (%parse-port (subseq rest 1))))
                 (and port (values name port)))))))))

(defun %scheme-port (scheme)
  (if (string-equal scheme "https") 443 80))

(defun %host-allowed-p (name port allowed-hosts server-port)
  "NAME:PORT is a loopback name or one of ALLOWED-HOSTS (see above)."
  (some (lambda (entry)
          (multiple-value-bind (entry-name entry-port) (%split-host-port entry)
            (and entry-name
                 (string= entry-name name)
                 (if entry-port
                     (eql entry-port port)
                     (or (null server-port) (eql port server-port))))))
        (append *loopback-hosts* (and (listp allowed-hosts) allowed-hosts))))

(defun %parse-origin (origin)
  "\"http[s]://host[:port]\" → (values NAME PORT), PORT defaulted by the scheme;
NIL otherwise (\"null\", a path, another scheme)."
  (let ((sep (search "://" origin)))
    (when sep
      (let ((scheme (subseq origin 0 sep)))
        (when (member scheme '("http" "https") :test #'string-equal)
          (multiple-value-bind (name port) (%split-host-port (subseq origin (+ sep 3)))
            (and name (values name (or port (%scheme-port scheme))))))))))

(defun %request-refusal (env allowed-hosts allowed-origins)
  "NIL when ENV passes the Host / Origin guard, else the reason (the 403 body)."
  (let ((server-port (getf env :server-port))
        (origin (%header env "origin")))
    (multiple-value-bind (name port) (%split-host-port (%header env "host"))
      (let ((port (or port (%scheme-port (string (or (getf env :url-scheme) "http"))))))
        (cond
          ((null name) "missing or malformed Host")
          ((and (not (eq allowed-hosts :any))
                (not (%host-allowed-p name port allowed-hosts server-port)))
           "forbidden host")
          ((or (null origin) (equal origin "")) nil)
          ((not (stringp origin)) "forbidden origin")
          (allowed-origins
           (unless (member origin allowed-origins :test #'string-equal)
             "forbidden origin"))
          (t
           (multiple-value-bind (origin-name origin-port) (%parse-origin origin)
             (unless (and origin-name
                          (if (eq allowed-hosts :any)
                              (and (string= origin-name name) (eql origin-port port))
                              (%host-allowed-p origin-name origin-port allowed-hosts
                                               (or server-port port))))
               "forbidden origin"))))))))

;;; 0.5.0 (#17): a body JSON-RPC 2.0 refuses is answered, not signalled.

(defun %json-error (status code message &optional id)
  (list status
        '(:content-type "application/json; charset=utf-8")
        (list (rpc-protocol:encode-error-response code message :id id))))

(defun %classify-message (body)
  "→ (values MESSAGE NIL) for a request object, or (values NIL RESPONSE): 400 with
-32700 (not JSON) or -32600 (a batch, which MCP does not take; not an object; a
method that is not a string; an id that is not a string, an integer or null;
params that are not an object)."
  (let ((msg (handler-case (rpc-protocol:decode-message body)
               ;; any decoder failure is a parse error of the client's body
               (error ()
                 (return-from %classify-message
                   (values nil (%json-error 400 rpc-protocol:+parse-error+ "parse error")))))))
    (flet ((invalid (message &optional id)
             (values nil (%json-error 400 rpc-protocol:+invalid-request+ message id))))
      (cond
        ((and (vectorp msg) (not (stringp msg)))
         (invalid "batch requests are not supported"))
        ((not (hash-table-p msg))
         (invalid "request must be a JSON object"))
        (t
         (multiple-value-bind (id id-p) (gethash "id" msg)
           (multiple-value-bind (method method-p) (gethash "method" msg)
             (let ((params (gethash "params" msg)))
               (cond
                 ((and id-p (not (typep id '(or string integer (eql :null)))))
                  (invalid "id must be a string, an integer or null"))
                 ((and method-p (not (stringp method)))
                  (invalid "method must be a string" id))
                 ((not (or (null params) (eq params :null) (hash-table-p params)))
                  (invalid "params must be an object" id))
                 (t (values msg nil)))))))))))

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
          (maphash (lambda (id seen) (when (< seen cutoff) (push id expired))) table)
          (dolist (id expired) (remhash id table)))))
    (dolist (id expired)
      (mcp-protocol:end-mcp-session server id))))

(defun %touch-session (sessions id)
  "T when ID is a live session; its idle clock starts again."
  (concurrency-protocol:with-lock ((%sessions-lock sessions))
    (let ((table (%sessions-table sessions)))
      (when (nth-value 1 (gethash id table))
        (setf (gethash id table) (%now))
        t))))

(defun %add-session (server sessions id)
  "Record ID. NIL when SERVER's :MAX-SESSIONS ids are live."
  (let ((max (mcp-protocol:mcp-server-max-sessions server)))
    (concurrency-protocol:with-lock ((%sessions-lock sessions))
      (let ((table (%sessions-table sessions)))
        (unless (and max (>= (hash-table-count table) max))
          (setf (gethash id table) (%now))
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
    (error ()
      (values (%json-error 200 rpc-protocol:+internal-error+ "internal error" id) nil))))

(defun %answer-message (server env msg sid sessions)
  "The response to request object MSG, in session SID (or a new or one-off one)."
  (let* ((method (gethash "method" msg))
         (raw-params (gethash "params" msg))
         (params (if (hash-table-p raw-params) raw-params (mcp-protocol:json-object)))
         (id-present (nth-value 1 (gethash "id" msg)))
         (id (gethash "id" msg)))
    (when (and (not method)
               (or (nth-value 1 (gethash "result" msg))
                   (nth-value 1 (gethash "error" msg))))
      ;; 0.4.0: a client's answer to a request the server sent. This app
      ;; sends none, so it is accepted and dropped.
      (return-from %answer-message '(202 () (""))))
    (unless method
      (return-from %answer-message
        (%json-error 400 rpc-protocol:+invalid-request+ "missing method" id)))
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
                   ((and ok (%add-session server sessions new))
                    (list* (first response)
                           (list* :mcp-session-id new (second response))
                           (cddr response)))
                   (t
                    (mcp-protocol:end-mcp-session server new)
                    response))))))
        (t (run-alone))))))

(defun make-mcp-app (server &key path allowed-origins allowed-hosts
                              (session-id-function #'%default-session-id)
                              (session-timeout 3600))
  "Clack app: POST JSON-RPC. Accept: text/event-stream → SSE message event.
   DELETE with Mcp-Session-Id ends that session; other methods are 405.
   Host and Origin are checked (403): ALLOWED-HOSTS adds names to localhost,
   127.0.0.1 and [::1] (:ANY: no Host check), ALLOWED-ORIGINS replaces the
   Origin rule (header of backend.lisp, 0.5.0). Header/body mismatch → -32020 / 400.
   A body that is not a JSON-RPC request object → 400 with -32700 / -32600.
   JSON-RPC notifications (no id) → 202 empty body. Server notifications sent while a
   request is handled (progress, log) precede the response as SSE message events; with
   a plain JSON response they are dropped. Request bodies:
   HTTP-SERVER-PROTOCOL:REQUEST-BODY-TEXT (limit *MAX-REQUEST-BODY-BYTES*); a body
   error answers its status (413, 400, 415).
   Sessions: SESSION-ID-FUNCTION (→ a visible-ASCII string, or NIL for none) names the
   session a successful initialize opens; SESSION-TIMEOUT seconds idle (NIL: never)
   end it. MCP-PROTOCOL:*MCP-SESSION* is bound per request."
  (check-type allowed-hosts (or list (eql :any)))
  (check-type allowed-origins list)
  (check-type session-timeout (or null (real 0)))
  (let ((sessions (%make-sessions session-id-function session-timeout)))
    (lambda (env)
      (block app
        (when (and path (not (string= (or (getf env :path-info) "/") path)))
          (return-from app
            '(404 (:content-type "text/plain") ("not found"))))
        (unless (member (getf env :request-method) '(:post :delete))
          (return-from app
            '(405 (:content-type "text/plain" :allow "POST, DELETE") ("POST only"))))
        (let ((refusal (%request-refusal env allowed-hosts allowed-origins)))
          (when refusal
            (return-from app (list 403 '(:content-type "text/plain") (list refusal)))))
        (%sweep-sessions server sessions)
        (let ((sid (%header env "mcp-session-id")))
          (when (and sid (not (%touch-session sessions sid)))
            (return-from app
              '(404 (:content-type "text/plain") ("unknown or expired session"))))
          (when (eq (getf env :request-method) :delete)
            (return-from app
              (cond ((null sid)
                     '(400 (:content-type "text/plain") ("Mcp-Session-Id required")))
                    (t (%drop-session server sessions sid)
                       '(204 () ())))))
          (let ((body (handler-case (http-server-protocol:request-body-text env)
                        (http-server-protocol:request-body-error (c)
                          (return-from app
                            (http-server-protocol:request-body-error-response c))))))
            (multiple-value-bind (msg refusal) (%classify-message body)
              (or refusal
                  (%answer-message server env msg sid sessions)))))))))

(defun %ensure-http-server ()
  (or http-server-protocol:*http-server-backend*
      (progn
        (asdf:load-system "http-server-backend-hunchentoot")
        (funcall (find-symbol "USE-HUNCHENTOOT-BACKEND"
                              :http-server-backend-hunchentoot)))))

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

(defun %raise-rpc (msg)
  (let ((err (gethash "error" msg)))
    (if err
        (error 'rpc-protocol:rpc-error
               :code (or (gethash "code" err) rpc-protocol:+internal-error+)
               :message (gethash "message" err)
               :data (gethash "data" err))
        (gethash "result" msg))))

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
                          (rpc-protocol:decode-message text)))
                 (result (if (hash-table-p msg)
                             (%raise-rpc msg)
                             (error 'rpc-protocol:rpc-error
                                    :message (format nil "no JSON-RPC response to ~a" method)
                                    :code rpc-protocol:+internal-error+))))
            (%maybe-store-protocol-version transport method result)
            result))))
      (t
       (let ((msg (ignore-errors (%decode-body text ctype))))
         (if (and msg (hash-table-p msg) (gethash "error" msg))
             (%raise-rpc msg)
             (error 'rpc-protocol:rpc-error
                    :message (format nil "HTTP ~a~@[ ~a~]" status
                                     (and (plusp (length text)) text))
                    :code rpc-protocol:+internal-error+)))))))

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
       allowed-origins allowed-hosts
       (session-id-function #'%default-session-id) (session-timeout 3600))
  "Serve SERVER over HTTP (MAKE-MCP-APP; its keys pass through)."
  (%ensure-http-server)
  (http-server-protocol:serve (make-mcp-app server :path path
                                                   :allowed-origins allowed-origins
                                                   :allowed-hosts allowed-hosts
                                                   :session-id-function session-id-function
                                                   :session-timeout session-timeout)
                              :host host :port port))

(use-streamable-http-mcp-backend)
