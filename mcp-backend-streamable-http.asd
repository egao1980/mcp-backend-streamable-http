(defsystem "mcp-backend-streamable-http"
  :version "0.7.0"
  :description "Streamable HTTP transport backend for mcp-protocol (POST JSON / optional SSE): caller headers, the server's SSE notifications and requests routed to the client, legacy HTTP+SSE servers reported as MCP-TRANSPORT-UNSUPPORTED"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "mcp-protocol" "0.8.0")
               "concurrency-protocol"
               "secrets-protocol"
               "rpc-backend-http"
               (:version "rpc-protocol" "0.3.0")
               ;; 0.5.1 (#20): the shared request checks and reply reading.
               (:version "rpc-protocol-json" "0.2.0")
               ;; 0.5.1 (#20): the shared Host / Origin guard.
               (:version "middleware-cors" "0.4.0")
               "sse-protocol" "http-protocol" (:version "http-server-protocol" "0.10.0") "babel")
  :properties (:cl-repo (:ci (:with ("dissect"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "backend"))
  :in-order-to ((test-op (test-op "mcp-backend-streamable-http/tests"))))

(defsystem "mcp-backend-streamable-http/tests"
  :depends-on ("mcp-backend-streamable-http" "rpc-protocol-json" "middleware-cors"
               (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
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
               (:file "auth-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))

(defsystem "mcp-backend-streamable-http/hunchentoot"
  :description "Streamable HTTP MCP server backend with the Hunchentoot HTTP server backend loaded"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("mcp-backend-streamable-http" "http-server-backend-hunchentoot")
  :in-order-to ((test-op (test-op "mcp-backend-streamable-http/tests"))))
