(in-package #:mcp-backend-streamable-http/tests)

;;; 0.5.0: the Host / Origin guard (#16), JSON-RPC bodies that are not a
;;; request object (#17), and mcp-protocol 0.8.0 sessions per Mcp-Session-Id
;;; (#18). The app is called with Clack envs; no socket.

(defun %set-metadata-headers (headers body)
  "0.9.0 (#34): the headers 2026-07-28 requires, when BODY is such a request."
  (let* ((msg (ignore-errors (rpc-protocol:decode-message body)))
         (params (and (hash-table-p msg) (gethash "params" msg)))
         (meta (and (hash-table-p params) (gethash "_meta" params)))
         (version (and (hash-table-p meta)
                       (gethash "io.modelcontextprotocol/protocolVersion" meta))))
    (when version
      (setf (gethash "mcp-protocol-version" headers) version
            (gethash "mcp-method" headers) (gethash "method" msg))
      (let ((name (or (gethash "name" params) (gethash "uri" params))))
        (when name (setf (gethash "mcp-name" headers) name))))))

(defun %env (&key (method :post) (body (%discover-body)) host origin session (port 8080)
               (scheme "http") (content-type "application/json"))
  (let ((h (make-hash-table :test 'equal)))
    (setf (gethash "accept" h) "application/json")
    (when host (setf (gethash "host" h) host))
    (when origin (setf (gethash "origin" h) origin))
    (when session (setf (gethash "mcp-session-id" h) session))
    (%set-metadata-headers h body)
    (list* :request-method method :path-info "/" :url-scheme scheme
           :server-name "127.0.0.1" :server-port port
           :raw-body body :headers h
           (and content-type (list :content-type content-type)))))

(defun %plain-server ()
  (make-instance 'mcp-protocol:mcp-server :name "hardening" :version "0.1.0"))

(defun %error-code (res)
  (let ((msg (rpc-protocol:decode-message (first (third res)))))
    (and (hash-table-p msg)
         (hash-table-p (gethash "error" msg))
         (gethash "code" (gethash "error" msg)))))

;;; #16 Host / Origin

(deftest-parametrize host-origin-guard
    ((host origin port allowed-hosts expected)
     :ids ("rebinding" "rebinding-host-only" "look-alike-127" "look-alike-localhost"
           "no-host" "malformed-host" "origin-other-port" "origin-null"
           "localhost" "loopback-v4" "loopback-v6" "no-origin" "https-origin-443"
           "caller-host" "caller-host-with-port" "caller-host-wrong-port" "host-wrong-port")
     ("attacker.example:8080" "http://attacker.example:8080" 8080 nil 403)
     ("attacker.example:8080" nil 8080 nil 403)
     ("127.0.0.1" "http://127.0.0.1.attacker.example" 80 nil 403)
     ("localhost" "http://localhost.attacker.example" 80 nil 403)
     (nil "http://localhost:8080" 8080 nil 403)
     ("localhost:80:80" nil 8080 nil 403)
     ("127.0.0.1:8080" "http://127.0.0.1:9999" 8080 nil 403)
     ("127.0.0.1:8080" "null" 8080 nil 403)
     ("localhost:8080" "http://localhost:8080" 8080 nil 200)
     ("127.0.0.1:8080" "http://127.0.0.1:8080" 8080 nil 200)
     ("[::1]:8080" "http://[::1]:8080" 8080 nil 200)
     ("LOCALHOST:8080" nil 8080 nil 200)
     ("127.0.0.1:443" "https://127.0.0.1" 443 nil 200)
     ("mcp.example:8080" "http://mcp.example:8080" 8080 '("mcp.example") 200)
     ("mcp.example" "http://mcp.example" 8080 '("mcp.example:80") 200)
     ("mcp.example:9000" nil 8080 '("mcp.example") 403)
     ("localhost:9000" nil 8080 nil 403))
  (let* ((app (mcp-backend-streamable-http:make-mcp-app (%plain-server)
                                                         :allowed-hosts allowed-hosts))
         (res (funcall app (%env :host host :origin origin :port port
                                 :scheme (if (eql port 443) "https" "http")))))
    (ok (eql expected (first res)) (format nil "~a / ~a -> ~a" host origin (first res)))))

(deftest allowed-origins-still-check-host
  (let ((app (mcp-backend-streamable-http:make-mcp-app
              (%plain-server) :allowed-origins '("https://app.example"))))
    (ok (eql 200 (first (funcall app (%env :host "localhost:8080"
                                           :origin "https://app.example")))))
    (ok (eql 403 (first (funcall app (%env :host "evil.example:8080"
                                           :origin "https://app.example")))))
    (ok (eql 403 (first (funcall app (%env :host "localhost:8080"
                                           :origin "https://app.example.evil")))))))

(deftest any-host-keeps-origin-same-as-host
  (let ((app (mcp-backend-streamable-http:make-mcp-app (%plain-server) :allowed-hosts :any)))
    (ok (eql 200 (first (funcall app (%env :host "proxy.example:8080")))))
    (ok (eql 200 (first (funcall app (%env :host "proxy.example:8080"
                                           :origin "http://proxy.example:8080")))))
    (ok (eql 403 (first (funcall app (%env :host "proxy.example:8080"
                                           :origin "http://evil.example:8080")))))))

;;; #17 bodies that are not a request object

(deftest-parametrize malformed-bodies
    ((body code)
     :ids ("truncated" "scalar" "empty-batch" "batch" "string" "method-number"
           "id-object" "params-array")
     ("{\"jsonrpc\"" rpc-protocol:+parse-error+)
     ("42" rpc-protocol:+invalid-request+)
     ("[]" rpc-protocol:+invalid-request+)
     ("[{\"jsonrpc\":\"2.0\",\"method\":\"ping\",\"id\":1},{\"jsonrpc\":\"2.0\",\"method\":\"ping\",\"id\":2}]"
      rpc-protocol:+invalid-request+)
     ("\"ping\"" rpc-protocol:+invalid-request+)
     ("{\"jsonrpc\":\"2.0\",\"method\":42,\"id\":1}" rpc-protocol:+invalid-request+)
     ("{\"jsonrpc\":\"2.0\",\"method\":\"ping\",\"id\":{}}" rpc-protocol:+invalid-request+)
     ("{\"jsonrpc\":\"2.0\",\"method\":\"ping\",\"params\":[1],\"id\":1}"
      rpc-protocol:+invalid-request+))
  (let* ((app (mcp-backend-streamable-http:make-mcp-app (%plain-server)))
         (res (handler-case (funcall app (%env :host "127.0.0.1:8080" :body body))
                (error (c) (list :escaped (princ-to-string c))))))
    (ok (and (integerp (first res)) (< (first res) 500))
        (format nil "answered below 500, got ~s" (first res)))
    (ok (eql code (and (integerp (first res)) (%error-code res))))))

(deftest internal-errors-hide-their-text
  (let* ((server (%plain-server))
         (app (mcp-backend-streamable-http:make-mcp-app server)))
    (mcp-protocol:register-resource
     server
     (mcp-protocol:make-mcp-resource
      "memo://boom" :name "boom"
      :handler (lambda (uri) (declare (ignore uri))
                 (error "secret /etc/passwd detail"))))
    (let ((res (handler-case
                   (funcall app (%env :host "127.0.0.1:8080"
                                      :body (rpc-protocol:encode-request
                                             "resources/read"
                                             (mcp-protocol:json-object "uri" "memo://boom")
                                             :id 3)))
                 (error (c) (list :escaped (princ-to-string c))))))
      (ok (eql 200 (first res)) (format nil "got ~s" (first res)))
      (ok (eql rpc-protocol:+internal-error+ (and (integerp (first res)) (%error-code res))))
      (ok (not (search "passwd" (format nil "~a" (third res))))))))

;;; 0.9.0 (#35): the answers to failures

(defun %versioned-body (method version &key (id 7) (params '()))
  "A request whose _meta names VERSION."
  (let ((object (apply #'mcp-protocol:json-object params)))
    (setf (gethash "_meta" object)
          (mcp-protocol:json-object
           "io.modelcontextprotocol/protocolVersion" version
           "io.modelcontextprotocol/clientCapabilities" (mcp-protocol:json-object)))
    (rpc-protocol:encode-request method object :id id)))

(defun %versioned-env (method version &rest keys)
  "The POST of %VERSIONED-BODY."
  (%env :host "127.0.0.1:8080" :body (apply #'%versioned-body method version keys)))

(deftest-parametrize error-statuses
    ((method version status code) :ids ("unknown-modern" "unknown-legacy" "unsupported-version")
     ("nope/nope" "2026-07-28" 404 -32601)
     ("nope/nope" "2025-11-25" 200 -32601)
     ("tools/list" "1999-01-01" 400 -32022))
  (let ((res (funcall (mcp-backend-streamable-http:make-mcp-app (%plain-server))
                      (%versioned-env method version))))
    (ok (eql status (first res)))
    (ok (eql code (%error-code res)))))

(deftest a-failed-notification-gets-no-response
  (let* ((res (funcall (mcp-backend-streamable-http:make-mcp-app (%plain-server))
                       (%env :host "127.0.0.1:8080"
                             :body (rpc-protocol:encode-notification
                                    "notifications/nope" (mcp-protocol:json-object)))))
         (msg (rpc-protocol:decode-message (first (third res)))))
    (ok (eql 400 (first res)))
    (ok (eql -32601 (gethash "code" (gethash "error" msg))))
    (ng (nth-value 1 (gethash "id" msg)) "no id, not null")))

;;; 0.9.0 (#34): the metadata headers

(defun %named-tool-server ()
  (let ((server (%plain-server)))
    (dolist (name (list "work" "wörk") server)
      (mcp-protocol:register-tool
       server (mcp-protocol:make-mcp-tool
               name :handler (lambda (args) (declare (ignore args)) "ran"))))))

(deftest-parametrize metadata-headers
    ((tool header value expected)
     :ids ("plain" "base64" "base64-of-another" "bad-base64" "empty-base64" "raw-non-ascii"
           "wrong-case-name" "wrong-case-method" "no-name" "no-method" "no-version"
           "other-version")
     ("work" "mcp-name" "work" 200)
     ("wörk" "mcp-name" "=?base64?d8O2cms=?=" 200)
     ("work" "mcp-name" "=?base64?d8O2cms=?=" 400)
     ("work" "mcp-name" "=?base64?!!?=" 400)
     ("work" "mcp-name" "=?base64?=" 400)
     ("wörk" "mcp-name" "wörk" 400)
     ("work" "mcp-name" "WORK" 400)
     ("work" "mcp-method" "Tools/Call" 400)
     ("work" "mcp-name" nil 400)
     ("work" "mcp-method" nil 400)
     ("work" "mcp-protocol-version" nil 400)
     ("work" "mcp-protocol-version" "2025-11-25" 400))
  (let* ((env (%versioned-env "tools/call" "2026-07-28" :params (list "name" tool)))
         (headers (getf env :headers)))
    (if value
        (setf (gethash header headers) value)
        (remhash header headers))
    (let ((res (funcall (mcp-backend-streamable-http:make-mcp-app (%named-tool-server)) env)))
      (ok (eql expected (first res)))
      (when (eql expected 400)
        (ok (eql mcp-protocol:+mcp-error-header-mismatch+ (%error-code res)))))))

(deftest a-modern-header-needs-a-modern-body
  (let ((env (%env :host "127.0.0.1:8080" :body (%whoami-body))))
    (setf (gethash "mcp-protocol-version" (getf env :headers)) "2026-07-28"
          (gethash "mcp-method" (getf env :headers)) "tools/call"
          (gethash "mcp-name" (getf env :headers)) "whoami")
    (ok (eql 400 (first (funcall (mcp-backend-streamable-http:make-mcp-app (%whoami-server))
                                 env))))))

(deftest a-resource-uri-is-what-mcp-name-is-checked-against
  ;; a stray "name" param must not stand in for the URI
  (let ((env (%versioned-env "resources/read" "2026-07-28"
                             :params '("uri" "memo://secret" "name" "memo://open"))))
    (setf (gethash "mcp-name" (getf env :headers)) "memo://open")
    (ok (eql 400 (first (funcall (mcp-backend-streamable-http:make-mcp-app (%plain-server))
                                 env))))))

(deftest older-requests-need-no-metadata-headers
  (let ((env (%env :host "127.0.0.1:8080" :body (%whoami-body))))
    (ok (eql 200 (first (funcall (mcp-backend-streamable-http:make-mcp-app (%whoami-server))
                                 env))))))

(deftest-parametrize progress-before-an-error-is-sent
    ((condition code)
     ((make-condition 'mcp-protocol:mcp-error :code -32050 :message "m") -32050)
     ((make-condition 'rpc-protocol:rpc-error :code -32051 :message "r") -32051)
     ((make-condition 'simple-error :format-control "x") -32603))
  (let ((server (%plain-server))
        (env (%versioned-env "resources/read" "2026-07-28" :id 5 :params '("uri" "memo://x"))))
    ;; A tool's own error is a result (isError); a resource handler's is not.
    (mcp-protocol:register-resource
     server (mcp-protocol:make-mcp-resource
             "memo://x" :name "x"
             :handler (lambda (uri)
                        (declare (ignore uri))
                        (mcp-protocol:send-progress server 1 :progress-token "p1")
                        (error condition))))
    (setf (gethash "accept" (getf env :headers)) "application/json, text/event-stream")
    (let* ((res (funcall (mcp-backend-streamable-http:make-mcp-app server) env))
           (events (mapcar (lambda (chunk)
                             (rpc-protocol:decode-message
                              (sse-protocol:sse-event-data (sse-protocol:decode-sse-block chunk))))
                           (third res))))
      (ok (eql 200 (first res)))
      (ok (equal "notifications/progress" (gethash "method" (first events))))
      (ok (eql code (gethash "code" (gethash "error" (second events)))))
      (ok (eql 5 (gethash "id" (second events)))))))

;;; #24 Content-Type: http-server-protocol :require-type

(deftest-parametrize post-content-type
    ((content-type status)
     :ids ("json" "json-charset" "text" "missing" "json-suffix")
     ("application/json" 200)
     ("application/json; charset=utf-8" 200)
     ("text/plain" 415)
     (nil 415)
     ("application/vnd.api+json" 415))
  (let* ((app (mcp-backend-streamable-http:make-mcp-app (%plain-server)))
         (res (funcall app (%env :host "127.0.0.1:8080" :content-type content-type))))
    (ok (eql status (first res)) (format nil "~s → ~s" content-type (first res)))))

;;; #18 sessions

(defun %initialize-body (id)
  (rpc-protocol:encode-request
   "initialize"
   (mcp-protocol:json-object "protocolVersion" "2025-11-25"
                             "capabilities" (mcp-protocol:json-object)
                             "clientInfo" (mcp-protocol:json-object "name" "t" "version" "0"))
   :id id))

(defun %counter-ids ()
  (let ((n 0)) (lambda () (format nil "s-~d" (incf n)))))

(defun %session-app (server &rest keys)
  (apply #'mcp-backend-streamable-http:make-mcp-app server
         :session-id-function (%counter-ids) keys))

(defun %open-session (app)
  (let ((res (funcall app (%env :host "127.0.0.1:8080" :body (%initialize-body 1)))))
    (getf (second res) :mcp-session-id)))

(defun %post (app session method params &optional (id 7))
  (funcall app (%env :host "127.0.0.1:8080" :session session
                     :body (rpc-protocol:encode-request method params :id id))))

(defun %memo-server ()
  (let ((server (%plain-server)))
    (mcp-protocol:register-resource
     server (mcp-protocol:make-mcp-resource "memo://a" :name "a" :handler (lambda (uri) uri)))
    server))

(deftest initialize-issues-a-session-id
  (let* ((app (%session-app (%plain-server)))
         (res (funcall app (%env :host "127.0.0.1:8080" :body (%initialize-body 1)))))
    (ok (eql 200 (first res)))
    (ok (equal "s-1" (getf (second res) :mcp-session-id)))))

(deftest sessions-are-separate
  (let* ((server (%memo-server))
         (app (%session-app server))
         (a (%open-session app))
         (b (%open-session app)))
    (ok (and a b (not (equal a b))))
    (ok (eql 200 (first (%post app a "resources/subscribe"
                               (mcp-protocol:json-object "uri" "memo://a")))))
    (ok (eql 200 (first (%post app a "logging/setLevel"
                               (mcp-protocol:json-object "level" "error")))))
    (ok (equal '("memo://a") (mcp-protocol:mcp-server-resource-subscriptions server a)))
    (ok (null (mcp-protocol:mcp-server-resource-subscriptions server b)))
    (ok (null (mcp-protocol:mcp-server-resource-subscriptions server nil))
        "the default session is untouched")
    (ok (not (let ((mcp-protocol:*mcp-session* a))
               (mcp-protocol:log-level-enabled-p server "info"))))
    (ok (let ((mcp-protocol:*mcp-session* b))
          (mcp-protocol:log-level-enabled-p server "info")))))

(defun %cancelable-call (cancel-session-of &key (cancel-id 7))
  "Run a waiting tool as request 7 of a first session; meanwhile POST a cancel of
CANCEL-ID from (funcall CANCEL-SESSION-OF first second). → the tool's text and the
cancel's status."
  (let* ((server (%plain-server))
         (app (%session-app server))
         (first (%open-session app))
         (second (%open-session app))
         (started (bt:make-semaphore))
         (response nil))
    (mcp-protocol:register-tool
     server (mcp-protocol:make-mcp-tool
             "wait" :input-schema (mcp-protocol:json-object "type" "object")
             :handler (lambda (arguments)
                        (declare (ignore arguments))
                        (bt:signal-semaphore started)
                        (loop repeat 100
                              when (mcp-protocol:mcp-request-cancelled-p)
                                do (return "cancelled")
                              do (sleep 0.01)
                              finally (return "done")))))
    (let ((thread (bt:make-thread
                   (lambda ()
                     (setf response (%post app first "tools/call"
                                           (mcp-protocol:json-object
                                            "name" "wait" "arguments" (mcp-protocol:json-object)))))
                   :name "mcp http cancel test")))
      (bt:wait-on-semaphore started :timeout 10)
      (let ((status (first (funcall app (%env :host "127.0.0.1:8080"
                                              :session (funcall cancel-session-of first second)
                                              :body (rpc-protocol:encode-notification
                                                     "notifications/cancelled"
                                                     (mcp-protocol:json-object "requestId" cancel-id)))))))
        (bt:join-thread thread)
        (values (gethash "text" (elt (gethash "content"
                                              (gethash "result" (rpc-protocol:decode-message
                                                                 (first (third response)))))
                                     0))
                status)))))

(deftest a-cancel-reaches-the-running-tool
  ;; 0.10.0 (mcp-protocol#25)
  (multiple-value-bind (text status) (%cancelable-call (lambda (a b) (declare (ignore b)) a))
    (ok (equal "cancelled" text))
    (ok (eql 202 status)))
  (ok (equal "done" (%cancelable-call (lambda (a b) (declare (ignore a)) b)))
      "another session cannot cancel it")
  (ok (equal "done" (%cancelable-call (constantly nil))) "nor a request without a session")
  (ok (equal "done" (%cancelable-call (lambda (a b) (declare (ignore b)) a) :cancel-id 8))))

(deftest requests-without-a-session-share-nothing
  (let* ((server (%memo-server))
         (app (%session-app server)))
    (ok (eql 200 (first (%post app nil "logging/setLevel"
                               (mcp-protocol:json-object "level" "error")))))
    (ok (eql 200 (first (%post app nil "resources/subscribe"
                               (mcp-protocol:json-object "uri" "memo://a")))))
    (ok (let ((mcp-protocol:*mcp-session* nil))
          (mcp-protocol:log-level-enabled-p server "info"))
        "one client's setLevel does not reach the others")
    (ok (null (mcp-protocol:mcp-server-resource-subscriptions server nil)))))

(deftest delete-ends-the-session
  (let* ((server (%memo-server))
         (app (%session-app server))
         (a (%open-session app)))
    (%post app a "resources/subscribe" (mcp-protocol:json-object "uri" "memo://a"))
    (ok (mcp-protocol:mcp-server-resource-subscriptions server a))
    (ok (eql 204 (first (funcall app (%env :method :delete :host "127.0.0.1:8080"
                                           :session a)))))
    (ok (null (mcp-protocol:mcp-server-resource-subscriptions server a)))
    (ok (eql 404 (first (%post app a "ping" (mcp-protocol:json-object))))
        "a request on an ended session is 404")
    (ok (eql 404 (first (funcall app (%env :method :delete :host "127.0.0.1:8080"
                                           :session a)))))
    (ok (eql 400 (first (funcall app (%env :method :delete :host "127.0.0.1:8080")))))
    (ok (eql 403 (first (funcall app (%env :method :delete :host "evil.example:8080"
                                           :session a))))
        "DELETE passes the Host guard too")))

(deftest unknown-session-is-404
  (let ((app (%session-app (%plain-server))))
    (ok (eql 404 (first (%post app "nope" "ping" (mcp-protocol:json-object)))))))

(deftest idle-sessions-expire
  (let* ((server (%memo-server))
         (app (%session-app server :session-timeout 0.05))
         (a (%open-session app)))
    (%post app a "resources/subscribe" (mcp-protocol:json-object "uri" "memo://a"))
    (ok (mcp-protocol:mcp-server-resource-subscriptions server a))
    (sleep 0.15)
    (ok (eql 404 (first (%post app a "ping" (mcp-protocol:json-object)))))
    (ok (null (mcp-protocol:mcp-server-resource-subscriptions server a)))))

(deftest no-id-function-means-stateless
  (let* ((app (mcp-backend-streamable-http:make-mcp-app (%plain-server)
                                                         :session-id-function (constantly nil)))
         (res (funcall app (%env :host "127.0.0.1:8080" :body (%initialize-body 1)))))
    (ok (eql 200 (first res)))
    (ok (null (getf (second res) :mcp-session-id)))))

;;; 0.9.0 (#39): log lines and spans

(defun %failing-server ()
  (let ((server (%plain-server)))
    (mcp-protocol:register-resource
     server (mcp-protocol:make-mcp-resource
             "memo://boom" :name "boom"
             :handler (lambda (uri) (declare (ignore uri)) (error "disk is full"))))
    (mcp-protocol:register-tool
     server (mcp-protocol:make-mcp-tool
             "boom" :handler (lambda (args) (declare (ignore args)) (error "no such file"))))
    server))

(deftest a-server-fault-is-logged-once
  (with-log-text (text)
    (let ((res (%post (mcp-backend-streamable-http:make-mcp-app (%failing-server)) nil
                      "resources/read" (mcp-protocol:json-object "uri" "memo://boom"))))
      (ok (search "internal error" (first (third res))))
      (ng (search "disk" (first (third res))))
      (ok (eql 1 (%count-of "method failed" (text))))
      (ok (search "ERROR" (text)))
      (ok (search "resources/read" (text)))
      (ok (search (princ-to-string (type-of (make-condition 'simple-error))) (text))
          "the type of the error")
      (ng (search "disk is full" (text)) "not its text (#43)")
      (ng (search "memo://boom" (text)) "no params"))))

(deftest a-tool-error-and-refusals-are-logged
  (with-log-text (text)
    (%post (mcp-backend-streamable-http:make-mcp-app (%failing-server)) nil
           "tools/call" (mcp-protocol:json-object "name" "boom"))
    (ok (search "tool=boom" (text)))
    (%post (%session-app (%plain-server)) "s-secret" "tools/list" (mcp-protocol:json-object))
    (ok (search "status=404" (text)))
    (ng (search "s-secret" (text)) "a session id is a credential")
    (%post (%auth-app) nil "tools/list" (mcp-protocol:json-object))
    (ok (search "status=401" (text)))
    (let ((app (%session-app (make-instance 'mcp-protocol:mcp-server
                                            :name "n" :version "1" :max-sessions 1))))
      (dotimes (i 2)
        (funcall app (%env :host "127.0.0.1:8080" :body (%initialize-body i))))
      (ok (eql 1 (%count-of "opened no session" (text)))))))

(deftest methods-run-in-a-span
  (let ((telemetry-protocol:*telemetry-backend*
          (telemetry-protocol:make-recording-telemetry-backend))
        (app (mcp-backend-streamable-http:make-mcp-app (%failing-server))))
    (%post app nil "tools/call" (mcp-protocol:json-object "name" "boom"))
    (%post app nil "resources/read" (mcp-protocol:json-object "uri" "memo://boom"))
    (let* ((spans (telemetry-protocol:recorded-spans telemetry-protocol:*telemetry-backend*))
           (tool (find "tools/call boom" spans
                       :key #'telemetry-protocol:telemetry-span-name :test #'equal))
           (read (find "resources/read" spans
                       :key #'telemetry-protocol:telemetry-span-name :test #'equal)))
      (ok (eq :server (telemetry-protocol:telemetry-span-kind tool)))
      (ok (search "tool_error"
                  (prin1-to-string (telemetry-protocol:telemetry-span-attributes tool))))
      (ok (eq :error (telemetry-protocol:telemetry-span-status read))))))

;;; #43: the text of an error can hold an argument or content of the request.

(defun %span-texts (span)
  "The attributes of SPAN and of its events, printed."
  (prin1-to-string
   (cons (telemetry-protocol:telemetry-span-attributes span)
         (mapcar #'telemetry-protocol:telemetry-event-attributes
                 (telemetry-protocol:telemetry-span-events span)))))

(defun %quoting-server ()
  "A prompt whose handler signals an error that quotes its argument."
  (let ((server (%plain-server)))
    (mcp-protocol:register-prompt
     server (mcp-protocol:make-mcp-prompt
             "greet"
             :handler (lambda (args)
                        (error "cannot greet ~a" (mcp-protocol:param args "name")))))
    server))

(deftest an-argument-in-an-error-stays-out-of-spans-and-logs
  (with-log-text (text)
    (let* ((telemetry-protocol:*telemetry-backend*
             (telemetry-protocol:make-recording-telemetry-backend))
           (telemetry-protocol:*record-exception-messages* t)
           (res (%post (mcp-backend-streamable-http:make-mcp-app (%quoting-server)) nil
                       "prompts/get"
                       (mcp-protocol:json-object
                        "name" "greet"
                        "arguments" (mcp-protocol:json-object "name" "s3cr3t-name"))))
           (spans (telemetry-protocol:recorded-spans telemetry-protocol:*telemetry-backend*))
           (span (find :server spans :key #'telemetry-protocol:telemetry-span-kind)))
      (ok (search "internal error" (first (third res))))
      (ok (eq :error (telemetry-protocol:telemetry-span-status span)))
      (ok (search "exception.type" (%span-texts span)) "the span has the error's type")
      (ok (notany (lambda (s) (search "s3cr3t-name" (%span-texts s))) spans) "and no text")
      (ok (eql 1 (%count-of "method failed" (text))))
      (ng (search "s3cr3t-name" (text)) "nor has the log"))))
