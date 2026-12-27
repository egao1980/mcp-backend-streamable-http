(defsystem "mcp-backend-streamable-http"
  :version "0.11.0"
  :description "Streamable HTTP transport backend for mcp-protocol (POST JSON / SSE read as it arrives): caller headers, the server's notifications and requests routed to the client while a stream is open, the GET stream (OPEN-SERVER-STREAM), legacy HTTP+SSE (2024-11-05) servers spoken after a probe"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on (
               ;; 0.9.0 (#34, #35): MODERN-PROTOCOL-VERSION-P.
               (:version "mcp-protocol" "0.12.0")
               ;; 0.8.0 (#11): the reader thread of a GET stream.
               (:version "concurrency-protocol" "0.2.0")
               "secrets-protocol"
               "rpc-backend-http"
               ;; 0.8.0 (#11): RPC-TIMEOUT, RPC-TRANSPORT-ERROR, BACKEND-RPC-CLOSE.
               (:version "rpc-protocol" "0.4.0")
               (:version "http-server-backend-async" "0.5.0")
               ;; 0.5.1 (#20): the shared request checks and reply reading.
               (:version "rpc-protocol-json" "0.2.0")
               ;; 0.5.1 (#20): the shared Host / Origin guard.
               (:version "middleware-cors" "0.4.0")
               ;; 0.8.0 (#11): MAKE-SSE-READER, SKIP-EVENT.
               (:version "sse-protocol" "0.2.0")
               ;; 0.8.0 (#11): :WANT-STREAM bodies, APPLY-CLIENT-BASE-URL!.
               (:version "http-protocol" "0.15.1")
               ;; 0.8.0 (#11): *EVENT-BACKEND* carried into the reader thread.
               "event-protocol"
               (:version "http-server-protocol" "0.16.0") "babel"
               ;; 0.8.1 (#30): the endpoint's origin (http-protocol already loads it).
               "quri"
               ;; 0.9.0 (#34): Mcp-Name in Base64.
               (:version "encoding-protocol" "0.3.0")
               ;; 0.9.0 (#39)
               (:version "log-protocol" "0.3.0")
               (:version "telemetry-protocol" "0.6.0"))
  :properties (:cl-repo (:ci (:with ("dissect"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "headers")
               (:file "backend"))
  :in-order-to ((test-op (test-op "mcp-backend-streamable-http/tests"))))

(defsystem "mcp-backend-streamable-http/tests"
  :depends-on ("mcp-backend-streamable-http" "rpc-protocol-json" "middleware-cors"
               "http-backend-async"
               "event-protocol"
               "event-backend-libuv"
               (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2") "io-socket")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "backend-test")
               ;; 0.4.0
               (:file "client-test")
               ;; 0.5.0
               (:file "hardening-test")
               ;; 0.5.1
               (:file "shared-test")
               (:file "auth-test")
               (:file "serve-test")
               (:file "stream-test")
               ;; 0.9.0 (#41)
               (:file "param-header-test")
               (:file "hangup-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
