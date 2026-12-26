(in-package #:mcp-backend-streamable-http/tests)

;;; 0.9.0 (#41): tool parameters marked with x-mcp-header, both directions. The
;;; spec's example is the tool execute_sql with the parameter region → Region.

(defun %schema (&rest properties)
  "An object schema; PROPERTIES: name, type, header name or NIL, …"
  (let ((table (%obj)))
    (loop for (name type header) on properties by #'cdddr
          do (setf (gethash name table)
                   (if header
                       (%obj "type" type "x-mcp-header" header)
                       (%obj "type" type))))
    (%obj "type" "object" "properties" table)))

(defun %sql-schema ()
  (let ((schema (%schema "region" "string" "Region" "query" "string" nil
                         "limit" "integer" "Limit" "dry" "boolean" "Dry"
                         "tag" (vector "string" "null") "Tag")))
    (setf (gethash "at" (gethash "properties" schema))
          (%schema "zone" "string" "Zone"))
    schema))

(defun %tool-server (&rest names-and-schemas)
  "A server whose tools answer \"ran\"."
  (let ((server (%plain-server)))
    (loop for (name schema) on names-and-schemas by #'cddr
          do (mcp-protocol:register-tool
              server (mcp-protocol:make-mcp-tool
                      name :input-schema schema
                           :handler (lambda (args) (declare (ignore args)) "ran"))))
    server))

(defun %app-of (server)
  (mcp-backend-streamable-http:make-mcp-app
   server :path "/mcp" :allowed-hosts '("mcp.test")))

;;; Client

(defun %param-headers-sent (arguments)
  "The Mcp-Param-* headers the client sends with ARGUMENTS, and the tool's answer."
  (with-loopback (backend (%app-of (%tool-server "execute_sql" (%sql-schema))))
    (let ((client (%connect :era :modern)))
      (mcp-protocol:list-tools client)
      (let ((text (%tool-text (mcp-protocol:call-tool client "execute_sql" arguments)))
            (headers (getf (first (loopback-requests backend)) :headers)))
        (values (loop for (name . value) in headers
                      when (eql 0 (search "mcp-param-" name))
                        collect (cons (subseq name (length "mcp-param-")) value))
                text)))))

(deftest-parametrize marked-arguments-become-headers
    ((arguments expected)
     ((%obj "region" "us-west1" "query" "SELECT 1") '(("region" . "us-west1")))
     ((%obj "region" "Hello, 世界") '(("region" . "=?base64?SGVsbG8sIOS4lueVjA==?=")))
     ((%obj "region" " padded ") '(("region" . "=?base64?IHBhZGRlZCA=?=")))
     ((%obj "region" (format nil "line1~%line2"))
      '(("region" . "=?base64?bGluZTEKbGluZTI=?=")))
     ((%obj "region" "=?base64?literal?=")
      '(("region" . "=?base64?PT9iYXNlNjQ/bGl0ZXJhbD89?=")))
     ((%obj "limit" -7 "dry" t) '(("limit" . "-7") ("dry" . "true")))
     ((%obj "dry" nil) '(("dry" . "false")))
     ((%obj "tag" :null) '())
     ((%obj "at" (%obj "zone" "b")) '(("zone" . "b")))
     ((%obj) '()))
  (multiple-value-bind (headers text) (%param-headers-sent arguments)
    (ok (equal (sort (copy-list expected) #'string< :key #'car)
               (sort headers #'string< :key #'car)))
    (ok (equal "ran" text) "the server agrees with the headers")))

(deftest an-integer-no-header-can-carry-is-refused
  (ok (signals (%param-headers-sent (%obj "limit" (expt 2 53))) 'mcp-protocol:mcp-error)))

(deftest a-call-before-tools-list-reads-the-definition
  (with-loopback (backend (%app-of (%tool-server "execute_sql" (%sql-schema))))
    (let ((client (%connect :era :modern)))
      (ok (equal "ran" (%tool-text (mcp-protocol:call-tool client "execute_sql"
                                                           (%obj "region" "eu")))))
      (ok (equal '("tools/call" "tools/list" "tools/call")
                 (mapcar (lambda (request) (%request-header request "mcp-method"))
                         (reverse (loopback-requests backend))))
          "refused, looked up, sent again"))))

(deftest a-refusal-that-stays-is-signalled
  ;; the definition did not change: no third call
  (let ((calls 0)
        (app (%app-of (%tool-server "execute_sql" (%sql-schema)))))
    (with-loopback (backend (lambda (env)
                              (if (equal "tools/call" (gethash "mcp-method" (getf env :headers)))
                                  (progn
                                    (incf calls)
                                    (list 400 '(:content-type "application/json")
                                          (list (rpc-protocol:encode-error-response
                                                 -32020 "Header mismatch" :id 1))))
                                  (funcall app env))))
      (declare (ignorable backend))
      (let ((client (%connect :era :modern)))
        (mcp-protocol:list-tools client)
        (ok (signals (mcp-protocol:call-tool client "execute_sql" (%obj "region" "eu"))
                     'mcp-protocol:mcp-error))
        (ok (eql 1 calls))))))

(deftest older-servers-get-no-parameter-headers
  (with-loopback (backend (%app-of (%tool-server "execute_sql" (%sql-schema))))
    (let ((client (%connect :era :legacy)))
      (mcp-protocol:list-tools client)
      (ok (equal "ran" (%tool-text (mcp-protocol:call-tool client "execute_sql"
                                                           (%obj "region" "eu")))))
      (ng (%request-header (first (loopback-requests backend)) "mcp-param-region")))))

;;; Invalid marks

(defun %in-keyword (keyword)
  "A schema with a mark below KEYWORD of a property."
  (%obj "type" "object"
        "properties" (%obj "a" (%obj keyword (%obj "type" "string" "x-mcp-header" "A")))))

(deftest-parametrize a-tool-with-an-invalid-mark-is-left-out
    ((schema)
     :ids ("empty" "space" "newline" "not-a-string" "number" "object" "twice"
           "in-items" "in-not" "in-if" "in-one-of" "in-defs")
     ((%schema "a" "string" ""))
     ((%schema "a" "string" "a b"))
     ((%schema "a" "string" (format nil "a~%b")))
     ((%schema "a" "string" 1))
     ((%schema "a" "number" "A"))
     ((%schema "a" "object" "A"))
     ((%schema "a" "string" "Tag" "b" "string" "tAG"))
     ((%in-keyword "items"))
     ((%in-keyword "not"))
     ((%in-keyword "if"))
     ((%obj "type" "object" "oneOf" (vector (%schema "a" "string" "A"))))
     ((%obj "type" "object"
            "$defs" (%obj "a" (%obj "type" "string" "x-mcp-header" "A")))))
  (with-log-text (text)
    (with-loopback (backend (%app-of (%tool-server "bad" schema "good" (%sql-schema))))
      (declare (ignorable backend))
      (ok (equal '("good") (mapcar #'mcp-protocol:mcp-tool-name
                                   (mcp-protocol:list-tools (%connect :era :modern)))))
      (ok (search "tool=bad" (text))))))

(deftest what-only-looks-like-a-mark-is-kept
  ;; a parameter of that name, and data
  (let ((schema (%obj "type" "object"
                      "properties"
                      (%obj "x-mcp-header" (%obj "type" "string")
                            "b" (%obj "type" "object"
                                      "default" (%obj "x-mcp-header" "B"))))))
    (with-loopback (backend (%app-of (%tool-server "t" schema)))
      (declare (ignorable backend))
      (ok (eql 1 (length (mcp-protocol:list-tools (%connect :era :modern))))))))

;;; Server

(deftest-parametrize the-server-compares-parameter-headers
    ((status arguments headers)
     (200 (%obj "region" "us-west1") '(("mcp-param-region" . "us-west1")))
     (200 (%obj "region" "a") '(("mcp-param-region" . "=?base64?YQ==?=")))
     (200 (%obj "limit" 42) '(("mcp-param-limit" . "42.0")))
     (200 (%obj "limit" 42d0) '(("mcp-param-limit" . "42")))
     (200 (%obj "tag" :null) '())
     (200 (%obj "query" "q") '(("mcp-param-other" . "not marked")))
     (400 (%obj "region" "us-west1") '())
     (400 (%obj "region" "us-west1") '(("mcp-param-region" . "eu")))
     (400 (%obj "region" "us-west1") '(("mcp-param-region" . "US-WEST1")))
     (400 (%obj "region" "a") '(("mcp-param-region" . "=?base64?%%?=")))
     (400 (%obj "limit" 42) '(("mcp-param-limit" . "42x")))
     (400 (%obj "limit" 42) '(("mcp-param-limit" . "42.5")))
     (400 (%obj "dry" t) '(("mcp-param-dry" . "True")))
     (400 (%obj "query" "q") '(("mcp-param-region" . "eu")))
     (400 (%obj "at" (%obj "zone" "b")) '()))
  (let ((env (%versioned-env "tools/call" "2026-07-28"
                             :params (list "name" "execute_sql" "arguments" arguments))))
    (loop for (name . value) in headers
          do (setf (gethash name (getf env :headers)) value))
    (let ((res (funcall (mcp-backend-streamable-http:make-mcp-app
                         (%tool-server "execute_sql" (%sql-schema)))
                        env)))
      (ok (eql status (first res)))
      (when (eql status 400)
        (ok (search "-32020" (first (third res))))))))

(deftest older-requests-need-no-parameter-headers
  (let ((env (%versioned-env "tools/call" "2025-11-25"
                             :params (list "name" "execute_sql"
                                           "arguments" (%obj "region" "eu")))))
    (ok (eql 200 (first (funcall (mcp-backend-streamable-http:make-mcp-app
                                  (%tool-server "execute_sql" (%sql-schema)))
                                 env))))))
