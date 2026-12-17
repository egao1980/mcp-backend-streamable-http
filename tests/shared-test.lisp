(in-package #:mcp-backend-streamable-http/tests)

;;; 0.5.1 (#20): the guard is middleware-cors's, the body checks are
;;; rpc-protocol-json's CLASSIFY-REQUEST, replies go through RESPONSE-RESULT.

(deftest guard-is-the-shared-one
  (let* ((app (mcp-backend-streamable-http:make-mcp-app (%plain-server)))
         (seen nil)
         (res (handler-bind ((middleware-cors:origin-guard-refused
                               (lambda (c) (setf seen (middleware-cors:origin-guard-refused-decision c)))))
                (funcall app (%env :host "attacker.example:8080"
                                   :origin "http://attacker.example:8080")))))
    (ok (eql 403 (first res)))
    (ok seen "middleware-cors signalled ORIGIN-GUARD-REFUSED")
    (ok (eq :host (and seen (middleware-cors:origin-guard-decision-refusal seen))))))

(deftest request-needs-jsonrpc-2.0
  (let* ((app (mcp-backend-streamable-http:make-mcp-app (%plain-server)))
         (res (funcall app (%env :host "127.0.0.1:8080"
                                 :body "{\"method\":\"ping\",\"id\":1}"))))
    (ok (eql 400 (first res)))
    (ok (eql rpc-protocol:+invalid-request+ (%error-code res)))))

(deftest-parametrize bad-replies-are-rpc-errors
    ((body)
     :ids ("array" "scalar" "error-string" "not-json")
     ("[1]")
     ("42")
     ("{\"jsonrpc\":\"2.0\",\"id\":1,\"error\":\"boom\"}")
     ("{\"jsonrpc\""))
  (with-loopback (backend (lambda (env)
                            (declare (ignore env))
                            (list 200 '(:content-type "application/json") (list body))))
    (declare (ignorable backend))
    (ok (signals (rpc-protocol:backend-rpc-call
                  (mcp-backend-streamable-http:make-streamable-http-rpc-transport
                   :url "http://mcp.test/mcp")
                  "ping" nil)
                 'rpc-protocol:rpc-error))))
