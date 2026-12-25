(in-package #:mcp-backend-streamable-http/tests)

;;; 0.7.0 (#26, #15): MCP-SERVE with no HTTP-SERVER-PROTOCOL:*HTTP-SERVER-BACKEND*
;;; runs on http-server-backend-async, a declared dependency; nothing is
;;; loaded at run time. A real socket and the async HTTP client.

(defmacro with-async-client (() &body body)
  "BODY with http-protocol's client on http-backend-async, on a libuv loop of its own."
  (let ((eb (gensym "EB")))
    `(let* ((,eb (event-backend-libuv:make-libuv-backend))
            (http-backend-async:*event-backend-maker* (lambda () ,eb))
            (event-protocol:*event-backend* ,eb))
       (event-protocol:with-event-loop-var ((event-protocol:make-event-loop ,eb))
         (let ((http-protocol:*http-backend* (http-backend-async:make-async-backend)))
           ,@body)))))

(deftest async-server-backend-is-declared
  (let ((deps (asdf:system-depends-on (asdf:find-system "mcp-backend-streamable-http"))))
    (ok (find "http-server-backend-async" deps
              :test (lambda (name dep) (equal name (if (consp dep) (second dep) dep)))))
    (ok (not (find "http-server-backend-hunchentoot" deps :test #'equal)))))

(deftest mcp-serve-round-trip-without-a-backend-set
  (let* ((http-server-protocol:*http-server-backend* nil)
         (http (mcp-protocol:mcp-serve (%busy-server)
                                       :backend (mcp-backend-streamable-http:make-streamable-http-mcp-backend)
                                       :port 0)))
    (unwind-protect
         (with-async-client ()
           (let* ((seen '())
                  (client (mcp-protocol:backend-mcp-connect
                           (mcp-backend-streamable-http:make-streamable-http-mcp-backend)
                           :url (format nil "http://127.0.0.1:~d/" (http-server-protocol:server-port http))
                           :notification-hook (lambda (c method params)
                                                (declare (ignore c params))
                                                (push method seen)))))
             (ok (typep http 'http-server-backend-async:async-server))
             (mcp-protocol:mcp-initialize client)
             (ok (equal '("busy")
                        (mapcar #'mcp-protocol:mcp-tool-name (mcp-protocol:list-tools client))))
             (ok (equal "done" (%tool-text (mcp-protocol:call-tool client "busy" nil))))
             (ok (member "notifications/progress" seen :test #'equal)
                 "an SSE notification arrived before the response")))
      (http-server-protocol:stop http))))

(deftest mcp-serve-passes-authenticate-through
  ;; #27 over a socket: MCP-SERVE's :AUTHENTICATE reaches MAKE-MCP-APP.
  (let ((http (mcp-protocol:mcp-serve (%whoami-server)
                                      :backend (mcp-backend-streamable-http:make-streamable-http-mcp-backend)
                                      :port 0
                                      :authenticate (mcp-backend-streamable-http:bearer-authenticator
                                                     (%tokens)))))
    (unwind-protect
         (with-async-client ()
           (flet ((connect (headers)
                    (mcp-protocol:backend-mcp-connect
                     (mcp-backend-streamable-http:make-streamable-http-mcp-backend)
                     :url (format nil "http://127.0.0.1:~d/" (http-server-protocol:server-port http))
                     :headers headers)))
             (ok (signals (mcp-protocol:mcp-initialize (connect '())) 'error)
                 "no token: refused")
             (let ((client (connect '(("Authorization" . "Bearer tok-bob")))))
               (mcp-protocol:mcp-initialize client)
               (ok (equal "BOB" (%tool-text (mcp-protocol:call-tool client "whoami" nil)))))))
      (http-server-protocol:stop http))))
