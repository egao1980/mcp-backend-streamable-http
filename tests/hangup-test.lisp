(in-package #:mcp-backend-streamable-http/tests)

;;; 0.11.0 (#46): a client that closes the connection.  2026-07-28 (Streamable
;;; HTTP, Cancellation): the server MUST treat it as cancellation of that request.
;;; 2025-11-25 and older (Transports, Sending Messages 6): it SHOULD NOT be read
;;; as the client cancelling its request.

(defun %patient-server (results &key (seconds 2) progress)
  "A server whose \"work\" tool runs until it is cancelled, SECONDS at most, and
pushes what ended it on (car RESULTS).  PROGRESS: notifications as it goes."
  (let ((server (%plain-server)))
    (mcp-protocol:register-tool
     server (mcp-protocol:make-mcp-tool
             "work" :handler (lambda (args)
                               (declare (ignore args))
                               (push :started (car results))
                               (push (loop repeat (ceiling seconds 0.05)
                                           when progress
                                             do (mcp-protocol:send-progress
                                                 server 1 :progress-token "p1")
                                           when (mcp-protocol:mcp-request-cancelled-p)
                                             return :cancelled
                                           do (sleep 0.05)
                                           finally (return :finished))
                                     (car results))
                               "ok")))
    server))

(defun %raw-call (version accept port)
  "The octets of a tools/call POST of VERSION to PORT."
  (let* ((crlf (coerce '(#\Return #\Linefeed) 'string))
         (body (%versioned-body "tools/call" version :params '("name" "work")))
         (lines (list "POST / HTTP/1.1" (format nil "Host: localhost:~d" port)
                      "Content-Type: application/json"
                      (format nil "Accept: ~a" accept)
                      (format nil "MCP-Protocol-Version: ~a" version)
                      "Mcp-Method: tools/call" "Mcp-Name: work"
                      (format nil "Content-Length: ~d" (length body)))))
    (babel:string-to-octets (format nil "~{~a~a~}~a~a"
                                    (loop for line in lines collect line collect crlf)
                                    crlf body)
                            :encoding :utf-8)))

(defun %wait-until (seconds test)
  (loop repeat (ceiling seconds 0.02)
        thereis (funcall test) do (sleep 0.02)))

(defun %serve (server)
  (mcp-protocol:mcp-serve
   server :port 0
   :backend (mcp-backend-streamable-http:make-streamable-http-mcp-backend)))

(defun %call-and-hang-up (server results version accept)
  "tools/call over a socket that closes once the tool runs.  → what ended it."
  (let* ((http (%serve server))
         (port (http-server-protocol:server-port http)))
    (unwind-protect
         (let ((socket (io-socket:socket-connect "127.0.0.1" port :connect-timeout 5)))
           (unwind-protect
                (progn (write-sequence (%raw-call version accept port) socket)
                  (force-output socket)
                  (%wait-until 5 (lambda () (car results))))
             (close socket))
           (%wait-until 6 (lambda () (rest (car results))))
           (first (car results)))
      (http-server-protocol:stop http))))

(deftest-parametrize a-hang-up-cancels-as-the-version-says
    ((version accept progress ended)
     ("2026-07-28" "application/json, text/event-stream" nil :cancelled)
     ("2026-07-28" "application/json, text/event-stream" t :cancelled)
     ("2026-07-28" "application/json" nil :cancelled)
     ("2025-11-25" "application/json, text/event-stream" nil :finished)
     ("2025-11-25" "application/json, text/event-stream" t :finished))
  (let ((results (list nil)))
    (ok (eq ended (%call-and-hang-up (%patient-server results :progress progress)
                                     results version accept)))))

(deftest a-client-that-stays-is-not-cancelled
  (let* ((results (list nil))
         (http (%serve (%patient-server results :seconds 1))))
    (unwind-protect
         (with-async-client ()
           (%raw-post (format nil "http://127.0.0.1:~d/"
                              (http-server-protocol:server-port http))
                      (%versioned-body "tools/call" "2026-07-28" :params '("name" "work"))
                      "application/json, text/event-stream")
           (ok (equal '(:finished :started) (car results))))
      (http-server-protocol:stop http))))

(deftest a-client-timeout-cancels-a-modern-request
  ;; our own client: a timed-out call closes its connection
  (let* ((results (list nil))
         (http (%serve (%patient-server results))))
    (unwind-protect
         (with-async-client ()
           (let ((client (mcp-protocol:backend-mcp-connect
                          (mcp-backend-streamable-http:make-streamable-http-mcp-backend)
                          :url (format nil "http://127.0.0.1:~d/"
                                       (http-server-protocol:server-port http))
                          :era :modern)))
             (ok (signals (mcp-protocol:call-tool client "work" nil :timeout 0.4)
                          'mcp-protocol:mcp-timeout)
                 "0.12.0 (mcp-protocol#44)")
             (%wait-until 4 (lambda () (rest (car results))))
             (ok (eq :cancelled (first (car results))))))
      (http-server-protocol:stop http))))

(deftest a-refused-connection-is-a-transport-error
  ;; 0.12.0: the era stays open, so the next try asks for both (mcp-protocol#49)
  (with-async-client ()
    (let ((client (%connect :url "http://127.0.0.1:1/" :log-level "info" :trace-context t)))
      (let ((c (handler-case (mcp-protocol:mcp-initialize client)
                 (mcp-protocol:mcp-error (c) c))))
        (ok (typep c 'mcp-protocol:mcp-error)))
      (ok (signals (rpc-protocol:rpc-call "ping" (%obj) :transport
                                          (mcp-protocol:mcp-client-transport client))
                   'rpc-protocol:rpc-transport-error))
      (ok (eq :unknown (mcp-protocol:mcp-client-era client)))
      (ok (equal "info" (mcp-protocol:mcp-client-log-level client)))
      (ok (eq t (mcp-protocol:mcp-client-trace-context client))))))

(deftest one-span-on-each-side-of-a-call
  ;; 0.12.0: mcp-protocol opens them
  (let ((backend (telemetry-protocol:make-recording-telemetry-backend)))
    (with-http-app (url (mcp-backend-streamable-http:make-mcp-app (%busy-server)))
      (let ((client (%connect :url url :era :modern))
            (telemetry-protocol:*telemetry-backend* backend))
        (mcp-protocol:call-tool client "busy" nil)))
    (ok (eql 1 (count-if (lambda (span)
                           (and (eq :client (telemetry-protocol:telemetry-span-kind span))
                                (equal "tools/call busy"
                                       (telemetry-protocol:telemetry-span-name span))))
                         (telemetry-protocol:recorded-spans backend))))))

(deftest a-failed-notification-cancels-a-modern-request
  ;; a server that cannot say whether the client is there: the write tells
  (flet ((ended (version)
           (let* ((results (list nil))
                  (env (%versioned-env "tools/call" version :params '("name" "work"))))
             (setf (gethash "accept" (getf env :headers)) "text/event-stream")
             (funcall (funcall (mcp-backend-streamable-http:make-mcp-app
                                (%patient-server results :seconds 0.3 :progress t) :stream t)
                               (list* :clack.streaming t env))
                      (lambda (response) (declare (ignore response)) (error "gone")))
             (first (car results)))))
    (ok (eq :cancelled (ended "2026-07-28")))
    (ok (eq :finished (ended "2025-11-25")))))
