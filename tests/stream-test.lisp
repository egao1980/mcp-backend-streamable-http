(in-package #:mcp-backend-streamable-http/tests)

;;; 0.8.0 (#11) contract: the client reads SSE as it arrives. Real sockets:
;;; hand-written Clack apps on http-server-backend-async (a streamed body is
;;; (lambda (responder) ...)), the client on http-backend-async.
;;;   A. POST responses: each event is routed when it arrives; a server request
;;;      is answered while its stream is still open; reading stops at the
;;;      call's response.
;;;   B. The GET stream: OPEN-SERVER-STREAM / CLOSE-SERVER-STREAM /
;;;      SERVER-STREAM-OPEN-P.
;;;   C. The legacy HTTP+SSE transport (2024-11-05) is spoken: POST 405 (or
;;;      404) before the first success → GET probe → endpoint event →
;;;      TRANSPORT-KIND :SSE.

(defmacro with-http-app ((url app) &body body)
  "BODY with URL naming APP served on a fresh port, and the async client bound."
  (let ((srv (gensym "SRV")))
    `(let* ((,srv (http-server-protocol:serve ,app :port 0
                                               :backend (http-server-backend-async:make-async-backend)))
            (,url (format nil "http://127.0.0.1:~d/" (http-server-protocol:server-port ,srv))))
       (unwind-protect (with-async-client () ,@body)
         (http-server-protocol:stop ,srv)))))

(defun %sse (json)
  (sse-protocol:encode-sse-event (sse-protocol:make-sse-event :event "message" :data json)))

(defun %text-result (text id)
  (rpc-protocol:encode-response
   (%obj "content" (vector (%obj "type" "text" "text" text))) :id id))

(defun %seconds-since (start)
  (/ (- (get-internal-real-time) start) internal-time-units-per-second))

(defun %wait (semaphore seconds)
  (concurrency-protocol:wait-on-semaphore semaphore :timeout seconds))

(defun %streaming-app (on-call &key (inner (mcp-backend-streamable-http:make-mcp-app
                                           (%busy-server)
                                           :session-id-function (constantly nil)))
                                     on-answer)
  "MAKE-MCP-APP over the busy server, except: a tools/call POST is answered by
(funcall ON-CALL write id), WRITE being the SSE writer of a streamed
200 response (it is closed after); a POST of a client's answer (no method)
 calls ON-ANSWER with the message and gets 202."
  (lambda (env)
    (let* ((text (http-server-protocol:request-body-text env))
           (msg (ignore-errors (rpc-protocol:decode-message text))))
      (cond
        ((and (hash-table-p msg) (not (nth-value 1 (gethash "method" msg))))
         (when on-answer (funcall on-answer msg))
         '(202 () ("")))
        ((and (hash-table-p msg) (equal "tools/call" (gethash "method" msg)))
         (let ((id (gethash "id" msg)))
           (lambda (responder)
             (let ((write (funcall responder '(200 (:content-type "text/event-stream"
                                                    :cache-control "no-cache")))))
               (unwind-protect (funcall on-call (lambda (json) (funcall write (%sse json))) id)
                 (ignore-errors (funcall write "" :close t)))))))
        (t (funcall inner (list* :raw-body text env)))))))

(defun %legacy-connect (url &rest keys)
  (apply #'mcp-protocol:backend-mcp-connect
         (mcp-backend-streamable-http:make-streamable-http-mcp-backend)
         :url url keys))

;;; A. POST responses

(deftest server-request-is-answered-while-its-stream-is-open
  (let ((answered (concurrency-protocol:make-semaphore)) (answer nil))
    (with-http-app (url (%streaming-app
                         (lambda (write id)
                           (funcall write (rpc-protocol:encode-request "roots/list" (%obj) :id "srv-1"))
                           (funcall write (%text-result
                                           (if (%wait answered 3)
                                               (gethash "uri" (elt (gethash "roots" (gethash "result" answer)) 0))
                                               "no answer")
                                           id)))
                         :on-answer (lambda (msg) (setf answer msg)
                                      (concurrency-protocol:signal-semaphore answered))))
      (let ((client (%legacy-connect url :era :legacy
                                         :roots (list (mcp-protocol:make-mcp-root "file:///w"))))
            (start (get-internal-real-time)))
        (mcp-protocol:mcp-initialize client)
        (ok (equal "file:///w" (%tool-text (mcp-protocol:call-tool client "busy" nil)))
            "the server got roots/list's answer before it ended the stream")
        (ok (< (%seconds-since start) 2.5) "no wait for the server's timeout")
        (ok (equal "srv-1" (and answer (gethash "id" answer))))))))

(deftest notifications-are-routed-as-they-arrive
  (let ((logged (concurrency-protocol:make-semaphore)))
    (with-http-app (url (%streaming-app
                         (lambda (write id)
                           (funcall write (rpc-protocol:encode-notification
                                           "notifications/message"
                                           (%obj "level" "info" "data" "step one")))
                           (funcall write (%text-result (if (%wait logged 3) "seen" "not seen") id)))))
      (let ((client (%legacy-connect url :era :legacy
                                         :log-handler (lambda (m)
                                                        (declare (ignore m))
                                                        (concurrency-protocol:signal-semaphore logged)))))
        (mcp-protocol:mcp-initialize client)
        (ok (equal "seen" (%tool-text (mcp-protocol:call-tool client "busy" nil)))
            "the log handler ran while the response was still open")))))

(deftest reading-stops-at-the-calls-response
  (with-http-app (url (%streaming-app
                       (lambda (write id)
                         (funcall write (%text-result "early" id))
                         (sleep 3)
                         (funcall write (rpc-protocol:encode-notification
                                         "notifications/message" (%obj "level" "info" "data" "late"))))))
    (let ((client (%legacy-connect url :era :legacy))
          (start (get-internal-real-time)))
      (mcp-protocol:mcp-initialize client)
      (ok (equal "early" (%tool-text (mcp-protocol:call-tool client "busy" nil))))
      (ok (< (%seconds-since start) 2) "the call returns at its response, not at the end of the stream"))))

(deftest a-stream-without-the-response-is-an-error
  (with-http-app (url (%streaming-app
                       (lambda (write id)
                         (declare (ignore id))
                         (funcall write (rpc-protocol:encode-notification
                                         "notifications/message" (%obj "level" "info" "data" "only"))))))
    (let ((client (%legacy-connect url :era :legacy)))
      (mcp-protocol:mcp-initialize client)
      (ok (signals (mcp-protocol:call-tool client "busy" nil) 'error)))))

;;; B. The GET stream

(defun %get-stream-app (&key (inner (mcp-backend-streamable-http:make-mcp-app
                                     (%busy-server)
                                     :session-id-function (let ((n 0))
                                                            (lambda () (format nil "g-~d" (incf n))))))
                          on-get on-answer)
  "INNER for POST and DELETE; a GET gets a streamed SSE 200 written by
(funcall ON-GET write env); a client's answer (no method) calls ON-ANSWER."
  (lambda (env)
    (if (eq :get (getf env :request-method))
        (lambda (responder)
          (let ((write (funcall responder '(200 (:content-type "text/event-stream"
                                                 :cache-control "no-cache")))))
            (unwind-protect (funcall on-get (lambda (json) (funcall write (%sse json))) env)
              (ignore-errors (funcall write "" :close t)))))
        (let* ((text (http-server-protocol:request-body-text env))
               (msg (ignore-errors (rpc-protocol:decode-message text))))
          (if (and (hash-table-p msg) (not (nth-value 1 (gethash "method" msg))))
              (progn (when on-answer (funcall on-answer msg)) '(202 () ("")))
              (funcall inner (list* :raw-body text env)))))))

(deftest get-stream-routes-notifications-and-answers-requests
  (let ((changed (concurrency-protocol:make-semaphore))
        (answered (concurrency-protocol:make-semaphore))
        (release (concurrency-protocol:make-semaphore))
        (answer nil) (get-headers nil))
    (with-http-app (url (%get-stream-app
                         :on-get (lambda (write env)
                                   (setf get-headers (getf env :headers))
                                   (funcall write (rpc-protocol:encode-notification
                                                   "notifications/tools/list_changed" (%obj)))
                                   (funcall write (rpc-protocol:encode-request "ping" (%obj) :id "g1"))
                                   (%wait release 5))
                         :on-answer (lambda (msg) (setf answer msg)
                                      (concurrency-protocol:signal-semaphore answered))))
      (let ((client (%legacy-connect url :era :legacy
                                         :headers '(("X-Trace" . "abc"))
                                         :on-tools-changed
                                         (lambda (c) (declare (ignore c))
                                           (concurrency-protocol:signal-semaphore changed)))))
        (mcp-protocol:mcp-initialize client)
        (let ((stream (mcp-backend-streamable-http:open-server-stream client)))
          (unwind-protect
               (progn
                 (ok (typep stream 'mcp-backend-streamable-http:server-stream))
                 (ok (mcp-backend-streamable-http:server-stream-open-p stream))
                 (ok (%wait changed 3) "list_changed on the GET stream reached the client")
                 (ok (= 1 (mcp-protocol:mcp-client-tools-generation client)))
                 (ok (%wait answered 3) "the ping on the GET stream was answered by POST")
                 (ok (equal "g1" (and answer (gethash "id" answer))))
                 (ok (hash-table-p (and answer (gethash "result" answer))))
                 (ok (and get-headers (search "text/event-stream" (gethash "accept" get-headers "")))
                     "GET asks for text/event-stream")
                 (ok (and get-headers (equal "g-1" (gethash "mcp-session-id" get-headers)))
                     "GET carries the session id")
                 (ok (and get-headers (equal "abc" (gethash "x-trace" get-headers)))
                     "GET carries the caller's headers"))
            (concurrency-protocol:signal-semaphore release)
            (mcp-backend-streamable-http:close-server-stream stream)))))))

(deftest close-server-stream-does-not-wait-for-the-server
  (let ((release (concurrency-protocol:make-semaphore)))
    (with-http-app (url (%get-stream-app :on-get (lambda (write env)
                                                   (declare (ignore write env))
                                                   (%wait release 10))))
      (let ((client (%legacy-connect url :era :legacy)))
        (mcp-protocol:mcp-initialize client)
        (let ((stream (mcp-backend-streamable-http:open-server-stream client))
              (start nil))
          (unwind-protect
               (progn
                 (ok (mcp-backend-streamable-http:server-stream-open-p stream))
                 (setf start (get-internal-real-time))
                 (mcp-backend-streamable-http:close-server-stream stream)
                 (ok (< (%seconds-since start) 2) "close returns without the server ending the stream")
                 (ok (not (mcp-backend-streamable-http:server-stream-open-p stream)))
                 (ok (progn (mcp-backend-streamable-http:close-server-stream stream) t)
                     "a second close is a no-op"))
            (concurrency-protocol:signal-semaphore release)))))))

(deftest get-stream-is-nil-when-the-server-offers-none
  ;; MAKE-MCP-APP answers GET with 405: the spec's "no stream at this endpoint".
  (with-http-app (url (mcp-backend-streamable-http:make-mcp-app (%busy-server)))
    (let ((client (%legacy-connect url :era :legacy)))
      (mcp-protocol:mcp-initialize client)
      (ok (null (mcp-backend-streamable-http:open-server-stream client))))))

;;; C. Legacy HTTP+SSE (2024-11-05)

(defun %legacy-sse-app (server &key on-request (endpoint "/messages?sessionId=abc"))
  "A 2024-11-05 server for SERVER: POST / → 405; GET / → an SSE stream whose
first event is `endpoint` (data ENDPOINT), then every queued message; POST
/messages → 202, its request dispatched and the response (after the
notifications sent while it ran) queued on the stream. A POST without a
method (a client's answer) is passed to ON-REQUEST's :answer case. ON-REQUEST,
when given, is called as (funcall on-request method params enqueue) first and
may return a result itself. Returns (values app posts) where POSTS is a
function → the POST request URIs seen, oldest first."
  (let ((queue '()) (lock (concurrency-protocol:make-lock :name "legacy-queue"))
        (ready (concurrency-protocol:make-semaphore)) (posts '()))
    (labels ((enqueue (json)
               (concurrency-protocol:with-lock (lock) (setf queue (append queue (list json))))
               (concurrency-protocol:signal-semaphore ready))
             (take ()
               (concurrency-protocol:with-lock (lock) (pop queue))))
      (values
       (lambda (env)
         (let ((method (getf env :request-method))
               (path (getf env :path-info)))
           (cond
             ((and (eq method :get) (equal path "/"))
              (lambda (responder)
                (let ((write (funcall responder '(200 (:content-type "text/event-stream"
                                                       :cache-control "no-cache")))))
                  (funcall write (sse-protocol:encode-sse-event
                                  (sse-protocol:make-sse-event :event "endpoint"
                                                               :data (if (functionp endpoint)
                                                                         (funcall endpoint)
                                                                         endpoint))))
                  (loop with deadline = (+ (get-internal-real-time)
                                           (* 10 internal-time-units-per-second))
                        while (< (get-internal-real-time) deadline)
                        do (when (%wait ready 0.2)
                             (let ((json (take)))
                               (when json
                                 (unless (ignore-errors (funcall write (%sse json)) t)
                                   (return))))))
                  (ignore-errors (funcall write "" :close t)))))
             ((and (eq method :post) (equal path "/messages"))
              (push (getf env :request-uri) posts)
              (let* ((msg (rpc-protocol:decode-message (http-server-protocol:request-body-text env)))
                     (rpc-method (gethash "method" msg))
                     (id-p (nth-value 1 (gethash "id" msg)))
                     (params (or (gethash "params" msg) (%obj))))
                (cond
                  ((null rpc-method)
                   (when on-request (funcall on-request :answer msg #'enqueue)))
                  ((not id-p) nil)
                  (t
                   (concurrency-protocol:make-thread
                    (lambda ()
                      (let ((mcp-protocol:*mcp-session* "legacy-1")
                            (mcp-protocol:*mcp-notifier*
                              (lambda (m p) (enqueue (rpc-protocol:encode-notification m p)))))
                        (enqueue
                         (handler-case
                             (rpc-protocol:encode-response
                              (or (and on-request (funcall on-request rpc-method params #'enqueue))
                                  (mcp-protocol:dispatch-mcp-method server rpc-method params))
                              :id (gethash "id" msg))
                           (mcp-protocol:mcp-error (c)
                             (rpc-protocol:encode-error-response
                              (or (mcp-protocol:mcp-error-code c) rpc-protocol:+internal-error+)
                              (or (mcp-protocol:mcp-error-message c) "error")
                              :id (gethash "id" msg)))
                           (rpc-protocol:rpc-error (c)
                             (rpc-protocol:encode-error-response
                              (or (rpc-protocol:rpc-error-code c) rpc-protocol:+internal-error+)
                              (or (rpc-protocol:rpc-error-message c) "error")
                              :id (gethash "id" msg))))))))))
                '(202 () (""))))
             (t '(405 (:content-type "text/plain" :allow "GET") ("Method Not Allowed"))))))
       (lambda () (reverse posts))))))

(deftest legacy-http-sse-is-spoken
  (multiple-value-bind (app posts) (%legacy-sse-app (%busy-server))
    (with-http-app (url app)
      (let* ((seen '())
             (client (%legacy-connect url :log-level "debug"
                                          :notification-hook
                                      (lambda (c method params)
                                        (declare (ignore c params))
                                        (push method seen)))))
        (mcp-protocol:mcp-initialize client)
        (ok (eq :sse (mcp-backend-streamable-http:transport-kind
                      (mcp-protocol:mcp-client-transport client)))
            "the client switched to HTTP+SSE")
        (ok (equal '("busy") (mapcar #'mcp-protocol:mcp-tool-name (mcp-protocol:list-tools client))))
        (ok (equal "done" (%tool-text (mcp-protocol:call-tool client "busy" nil))))
        (ok (equal '("notifications/message" "notifications/progress"
                     "notifications/tools/list_changed")
                   (remove-if-not (lambda (m) (member m '("notifications/message" "notifications/progress"
                                                          "notifications/tools/list_changed")
                                                      :test #'string=))
                                  (reverse seen)))
            "the call's notifications came over the stream, in order")
        (ok (and (funcall posts)
                 (every (lambda (uri) (equal "/messages?sessionId=abc" uri)) (funcall posts)))
            "every message went to the endpoint, query kept")
        (rpc-protocol:rpc-close (mcp-protocol:mcp-client-transport client))))))

(deftest legacy-server-requests-are-answered-at-the-endpoint
  (let ((answered (concurrency-protocol:make-semaphore)) (answer nil))
    (multiple-value-bind (app posts)
        (%legacy-sse-app (%busy-server)
                         :on-request (lambda (method params enqueue)
                                       (declare (ignorable params))
                                       (cond
                                         ((eq method :answer)
                                          (setf answer params) ; the message, see %LEGACY-SSE-APP
                                          (concurrency-protocol:signal-semaphore answered)
                                          nil)
                                         ((equal method "tools/call")
                                          (funcall enqueue (rpc-protocol:encode-request "ping" (%obj) :id "l1"))
                                          (%obj "content" (vector (%obj "type" "text"
                                                                        "text" (if (%wait answered 3)
                                                                                   "answered"
                                                                                   "no answer")))))
                                         (t nil))))
      (with-http-app (url app)
        (let ((client (%legacy-connect url)))
          (mcp-protocol:mcp-initialize client)
          (ok (equal "answered" (%tool-text (mcp-protocol:call-tool client "busy" nil))))
          (ok (and answer (hash-table-p answer) (equal "l1" (gethash "id" answer))))
          (ok (every (lambda (uri) (equal "/messages?sessionId=abc" uri)) (funcall posts)))
          (rpc-protocol:rpc-close (mcp-protocol:mcp-client-transport client)))))))

(deftest legacy-probe-without-an-endpoint-is-unsupported
  (with-http-app (url (lambda (env)
                        (declare (ignore env))
                        '(405 (:content-type "text/plain") ("Method Not Allowed"))))
    (handler-case (progn (mcp-protocol:mcp-initialize (%legacy-connect url))
                         (ok nil "initialize must fail"))
      (mcp-backend-streamable-http:mcp-transport-unsupported (c)
        (ok (typep c 'mcp-protocol:mcp-error))
        (ok (eql 405 (mcp-backend-streamable-http:mcp-transport-unsupported-status c)))
        (ok (eq :sse (mcp-backend-streamable-http:mcp-transport-unsupported-transport c)))
        (ok (equal url (mcp-backend-streamable-http:mcp-transport-unsupported-url c)))))))

(deftest streamable-http-transport-kind
  (with-http-app (url (mcp-backend-streamable-http:make-mcp-app (%busy-server)))
    (let ((client (%legacy-connect url)))
      (mcp-protocol:mcp-initialize client)
      (ok (eq :streamable-http (mcp-backend-streamable-http:transport-kind
                                (mcp-protocol:mcp-client-transport client)))))))

;;; 0.8.1 (#30): the endpoint must be on the stream's origin (2024-11-05 spec).
;;; Another origin is refused before any POST, so the caller's headers
;;; (Authorization included) never reach it.

(defun %recording-app ()
  "An app that records every request it gets (method, URI, Authorization) and
answers 202. → (values app seen), SEEN a function → the records, oldest first."
  (let ((seen '()) (lock (concurrency-protocol:make-lock :name "recording")))
    (values (lambda (env)
              (concurrency-protocol:with-lock (lock)
                (push (list (getf env :request-method) (getf env :request-uri)
                            (gethash "authorization" (getf env :headers)))
                      seen))
              '(202 () ("")))
            (lambda () (concurrency-protocol:with-lock (lock) (reverse seen))))))

(deftest-parametrize legacy-cross-origin-endpoint-is-refused
    ((make-endpoint) :ids ("another-port" "protocol-relative")
     ((lambda (other-url) (format nil "~amessages?sessionId=abc" other-url)))
     ((lambda (other-url)
        (format nil "//~a/messages" (subseq other-url 7 (1- (length other-url)))))))
  (multiple-value-bind (other seen) (%recording-app)
    (with-http-app (other-url other)
      (let ((endpoint (funcall make-endpoint other-url)))
        (with-http-app (url (%legacy-sse-app (%busy-server) :endpoint endpoint))
          (let ((client (%legacy-connect url :headers '(("Authorization" . "Bearer s3cret")))))
            (handler-case (progn (mcp-protocol:mcp-initialize client)
                            (ok nil "initialize must fail"))
              (mcp-backend-streamable-http:mcp-cross-origin-endpoint (c)
                (ok (typep c 'mcp-protocol:mcp-error))
                (ok (equal url (mcp-backend-streamable-http:mcp-cross-origin-endpoint-url c)))
                (ok (equal (format nil "~amessages~:[~;?sessionId=abc~]" other-url
                                   (search "sessionId" endpoint))
                           (mcp-backend-streamable-http:mcp-cross-origin-endpoint-endpoint c))
                    "the resolved endpoint is named")
                (ok (not (search "s3cret" (princ-to-string c))) "no token in the report")))
            (ok (null (funcall seen)) "the other origin got no request")
            (ok (eq :streamable-http (mcp-backend-streamable-http:transport-kind
                                      (mcp-protocol:mcp-client-transport client)))
                "the transport did not switch")))))))

(deftest legacy-same-origin-absolute-endpoint-is-used
  (let ((port-url nil))
    (multiple-value-bind (app posts)
        (%legacy-sse-app (%busy-server)
                         :endpoint (lambda () (format nil "~amessages?sessionId=abc"
                                                      (string-upcase port-url :end 4))))
      (with-http-app (url app)
        (setf port-url url)
        (let ((client (%legacy-connect url)))
          (mcp-protocol:mcp-initialize client)
          (ok (eq :sse (mcp-backend-streamable-http:transport-kind
                        (mcp-protocol:mcp-client-transport client))))
          (ok (equal "done" (%tool-text (mcp-protocol:call-tool client "busy" nil))))
          (ok (every (lambda (uri) (equal "/messages?sessionId=abc" uri)) (funcall posts)))
          (rpc-protocol:rpc-close (mcp-protocol:mcp-client-transport client)))))))

;;; 0.8.1 (#31): robustness of the client streams.

(defmacro with-replaced-function ((name function) &body body)
  "BODY with this system's internal NAME replaced by FUNCTION (a fault seam for
own tests), restored after."
  (let ((old (gensym "OLD")))
    `(let ((,old (fdefinition ',name)))
       (setf (fdefinition ',name) ,function)
       (unwind-protect (progn ,@body)
         (setf (fdefinition ',name) ,old)))))

(defun %pinging-get-app (closed)
  "%GET-STREAM-APP whose GET writes a notification every 0.1 s until a write
fails (the client closed the body), then signals CLOSED."
  (%get-stream-app :on-get (lambda (write env)
                             (declare (ignore env))
                             (loop repeat 100
                                   while (ignore-errors
                                           (funcall write (rpc-protocol:encode-notification
                                                           "notifications/message" (%obj)))
                                           t)
                                   do (sleep 0.1))
                             (concurrency-protocol:signal-semaphore closed))))

(deftest get-body-is-closed-when-the-reader-cannot-start
  (let ((closed (concurrency-protocol:make-semaphore)))
    (with-http-app (url (%pinging-get-app closed))
      (let ((client (%legacy-connect url :era :legacy)))
        (mcp-protocol:mcp-initialize client)
        (with-replaced-function (mcp-backend-streamable-http::%start-reader
                                 (lambda (stream input)
                                   (declare (ignore stream input))
                                   (error "no threads")))
          (ok (signals (mcp-backend-streamable-http:open-server-stream client) 'simple-error)))
        (ok (%wait closed 5) "the GET body was closed")))))

(deftest close-after-a-reader-failure-is-a-transport-error
  (with-http-app (url (%pinging-get-app (concurrency-protocol:make-semaphore)))
    (let ((client (%legacy-connect url :era :legacy)))
      (mcp-protocol:mcp-initialize client)
      (let ((stream nil) (died (concurrency-protocol:make-semaphore)))
        (with-replaced-function (mcp-backend-streamable-http::%stream-event
                                 (lambda (stream event)
                                   (declare (ignore stream event))
                                   (concurrency-protocol:signal-semaphore died)
                                   (error "reader bug")))
          (setf stream (mcp-backend-streamable-http:open-server-stream client))
          (ok (%wait died 5)))
        (loop repeat 50 while (mcp-backend-streamable-http:server-stream-open-p stream)
              do (sleep 0.1))
        (ok (not (mcp-backend-streamable-http:server-stream-open-p stream)) "the stream ended")
        (handler-case (progn (mcp-backend-streamable-http:close-server-stream stream)
                        (ok nil "close must report the reader's failure"))
          (rpc-protocol:rpc-transport-error (c)
            (ok (search "reader bug" (princ-to-string c)) "the cause is named")))
        (ok (progn (mcp-backend-streamable-http:close-server-stream stream) t)
            "a second close is a no-op")))))

(deftest legacy-error-body-is-decoded
  (let ((inner (%legacy-sse-app (%busy-server))))
    (with-http-app (url (lambda (env)
                          (let* ((text (and (eq :post (getf env :request-method))
                                            (http-server-protocol:request-body-text env)))
                                 (msg (and text (ignore-errors (rpc-protocol:decode-message text)))))
                            (if (and (hash-table-p msg) (equal "tools/call" (gethash "method" msg)))
                                (list 400 '(:content-type "application/json")
                                      (list (rpc-protocol:encode-error-response
                                             rpc-protocol:+invalid-params+ "bad arguments"
                                             :id (gethash "id" msg))))
                                (funcall inner (if text (list* :raw-body text env) env))))))
      (let ((client (%legacy-connect url)))
        (mcp-protocol:mcp-initialize client)
        (ok (eq :sse (mcp-backend-streamable-http:transport-kind
                      (mcp-protocol:mcp-client-transport client))))
        (handler-case (progn (mcp-protocol:call-tool client "busy" nil)
                        (ok nil "the call must fail"))
          (error (c)
            (ok (search "bad arguments" (princ-to-string c)) "the JSON-RPC error's message")
            (ok (not (search "HTTP 400" (princ-to-string c))) "not the bare HTTP status")))
        (rpc-protocol:rpc-close (mcp-protocol:mcp-client-transport client))))))

(deftest next-id-is-unique-across-threads
  (let* ((transport (mcp-backend-streamable-http:make-streamable-http-rpc-transport
                     :url "http://127.0.0.1:1/"))
         (lock (concurrency-protocol:make-lock :name "ids"))
         (ids '())
         (threads (loop repeat 8
                        collect (concurrency-protocol:make-thread
                                 (lambda ()
                                   (let ((mine (loop repeat 2000
                                                     collect (mcp-backend-streamable-http::%next-id transport))))
                                     (concurrency-protocol:with-lock (lock)
                                       (setf ids (nconc mine ids)))))))))
    (mapc #'concurrency-protocol:join-thread threads)
    (ok (= 16000 (length (remove-duplicates ids))) "no id handed out twice")
    (ok (= 16000 (reduce #'max ids)))))

;;; 0.9.0 (#37): the client's session over real sockets.

(defun %recording-session-app (seen &optional (server (%busy-server)))
  "MAKE-MCP-APP with ids s-1, s-2, …; (funcall SEEN method session-id) per request."
  (let ((app (%session-app server)))
    (lambda (env)
      (funcall seen (getf env :request-method)
               (gethash "mcp-session-id" (getf env :headers)))
      (funcall app env))))

(deftest a-dead-session-is-replaced-by-initialize
  (let ((app (%session-app (%busy-server))))
    (with-http-app (url app)
      (let* ((client (%legacy-connect url :era :legacy))
             (transport (mcp-protocol:mcp-client-transport client)))
        (mcp-protocol:mcp-initialize client)
        (ok (equal "s-1" (mcp-backend-streamable-http:transport-session-id transport)))
        (http:delete url :headers '(("Mcp-Session-Id" . "s-1")))
        (ok (handler-case (progn (mcp-protocol:list-tools client) nil)
              (mcp-protocol:mcp-error (c) (search "404" (princ-to-string c))))
            "the call in the dead session still signals")
        (ok (null (mcp-backend-streamable-http:transport-session-id transport))
            "and the id is forgotten")
        (mcp-protocol:mcp-initialize client)
        (ok (equal "s-2" (mcp-backend-streamable-http:transport-session-id transport)))
        (ok (= 1 (length (mcp-protocol:list-tools client))))))))

(deftest initialize-never-names-a-session
  (let ((seen '()))
    (with-http-app (url (%recording-session-app (lambda (m sid) (push (list m sid) seen))))
      (let ((client (%legacy-connect url :era :legacy)))
        (mcp-protocol:mcp-initialize client)
        (setf seen '())
        (mcp-protocol:mcp-initialize client)
        (ok (equal '(:post nil) (first (last seen))))
        (ok (equal "s-2" (mcp-backend-streamable-http:transport-session-id
                          (mcp-protocol:mcp-client-transport client))))))))

(deftest rpc-close-ends-the-session-on-the-server
  (let ((seen '()))
    (with-http-app (url (%recording-session-app (lambda (m sid) (push (list m sid) seen))))
      (let* ((client (%legacy-connect url :era :legacy))
             (transport (mcp-protocol:mcp-client-transport client)))
        (mcp-protocol:mcp-initialize client)
        (rpc-protocol:rpc-close transport)
        (rpc-protocol:rpc-close transport)
        (ok (equal '((:delete "s-1")) (remove :delete seen :key #'first :test-not #'eq))
            "one DELETE")
        (ok (eql 404 (http-protocol:response-status
                      (http:post url :content (%discover-body)
                                     :headers '(("Content-Type" . "application/json")
                                                ("Mcp-Session-Id" . "s-1")))))
            "the old id is gone")))))

(deftest rpc-close-ignores-a-refused-delete
  (with-loopback (backend (let ((app (%session-app (%busy-server) :allowed-hosts '("mcp.test"))))
                            (lambda (env)
                              (if (eq :delete (getf env :request-method))
                                  '(405 () ("no"))
                                  (funcall app env)))))
    (let* ((client (%connect :era :legacy))
           (transport (mcp-protocol:mcp-client-transport client)))
      (mcp-protocol:mcp-initialize client)
      (ok (eq transport (rpc-protocol:rpc-close transport)))
      (ok (eq :delete (getf (first (loopback-requests backend)) :method))))))

;;; 0.9.0 (#38): the server sends notifications while the request runs.

(defun %waiting-server (go-on)
  "A server whose \"work\" tool sends progress, then says whether GO-ON was
signalled while it still ran, and as whom."
  (let ((server (%plain-server)))
    (mcp-protocol:register-tool
     server (mcp-protocol:make-mcp-tool
             "work" :handler (lambda (args)
                               (declare (ignore args))
                               (mcp-protocol:send-progress server 1 :progress-token "p1")
                               (format nil "~:[late~;in time~] ~a ~a" (%wait go-on 10)
                                       rpc-protocol:*rpc-principal*
                                       mcp-protocol:*mcp-session*))))
    server))

(defun %streaming-server-app (server &rest keys)
  (apply #'%session-app server :stream t
                               :authenticate (constantly "ann") keys))

(deftest server-notifications-are-sent-while-the-tool-runs
  (let ((go-on (concurrency-protocol:make-semaphore)))
    (with-http-app (url (%streaming-server-app (%waiting-server go-on)))
      (let ((client (%legacy-connect url :era :legacy
                                         :progress-handler
                                     (lambda (&rest args)
                                       (declare (ignore args))
                                       (concurrency-protocol:signal-semaphore go-on)))))
        (mcp-protocol:mcp-initialize client)
        (ok (equal "in time ann s-1" (%tool-text (mcp-protocol:call-tool client "work" nil)))
            "the progress came first; the handler has its principal and session")
        (rpc-protocol:rpc-close (mcp-protocol:mcp-client-transport client))))))

(defun %raw-post (url body accept)
  (let ((headers (make-hash-table :test 'equal)))
    (%set-metadata-headers headers body)
    (http:post url :content body
                   :headers (list* '("Content-Type" . "application/json") (cons "Accept" accept)
                                   (loop for k being the hash-keys of headers using (hash-value v)
                                         collect (cons k v))))))

(deftest streamed-answers-have-the-sse-headers
  (let ((go-on (concurrency-protocol:make-semaphore :count 1)))
    (with-http-app (url (%streaming-server-app (%waiting-server go-on)))
      (let ((res (%raw-post url (%versioned-body "tools/call" "2026-07-28" :params '("name" "work"))
                            "application/json, text/event-stream")))
        (ok (eql 200 (http-protocol:response-status res)))
        (ok (equal "no" (http-protocol:response-header res "x-accel-buffering")))
        (ok (search "text/event-stream" (http-protocol:response-header res "content-type")))))))

(deftest a-streaming-app-answers-the-rest-as-before
  (with-http-app (url (%streaming-server-app (%busy-server)))
    (flet ((status (method accept)
             (http-protocol:response-status
              (%raw-post url (%versioned-body method "2026-07-28") accept))))
      (ok (eql 200 (status "tools/list" "text/event-stream")) "no notification")
      (ok (eql 404 (status "nope/nope" "text/event-stream")) "an error keeps its status")
      (ok (eql 200 (status "tools/list" "application/json"))))))

(deftest-parametrize a-client-that-left-does-not-stop-the-tool
    ((head-fails) (t) (nil))
  ;; the server's responder or writer signals, as on a closed connection
  (let* ((ran nil)
         (server (%plain-server))
         (env (%versioned-env "tools/call" "2026-07-28" :params '("name" "work"))))
    (mcp-protocol:register-tool
     server (mcp-protocol:make-mcp-tool
             "work" :handler (lambda (args)
                               (declare (ignore args))
                               (dotimes (i 3)
                                 (mcp-protocol:send-progress server i :progress-token "p1"))
                               (setf ran t)
                               "ok")))
    (setf (gethash "accept" (getf env :headers)) "text/event-stream")
    (let ((answer (funcall (mcp-backend-streamable-http:make-mcp-app server :stream t)
                           (list* :clack.streaming t env)))
          (heads 0))
      (ok (functionp answer))
      (funcall answer (lambda (response)
                        (declare (ignore response))
                        (incf heads)
                        (when head-fails (error "gone"))
                        (lambda (chunk &key close) (declare (ignore chunk close)) (error "gone"))))
      (ok ran)
      (ok (eql 1 heads)))))
