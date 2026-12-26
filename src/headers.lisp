(in-package #:mcp-backend-streamable-http)

;;; 0.9.0: header values of 2026-07-28 (#34) and tool parameters mirrored into
;;; Mcp-Param-* headers (#41). Used by the server and the client.

(defun %param-string (params key)
  (when (hash-table-p params)
    (let ((v (gethash key params)))
      (and (stringp v) v))))

(defun %header-text-p (string)
  "True when STRING has only visible ASCII, spaces and tabs."
  (every (lambda (char) (or (char<= #\Space char #\~) (char= char #\Tab))) string))

(defun %base64-sentinel-p (string)
  (and (uiop:string-prefix-p "=?base64?" string)
       (uiop:string-suffix-p string "?=")))

(defun %encode-header-value (string)
  "STRING as a header value: itself, or the Base64 sentinel when it is not safe."
  (if (and (%header-text-p string)
           (string= string (string-trim '(#\Space #\Tab) string))
           (not (%base64-sentinel-p string)))
      string
      (format nil "=?base64?~a?="
              (encoding-protocol:encode (encoding-protocol:encode-utf-8 string)
                                        :encoding :base64))))

(defun %decode-header-value (value)
  "The string VALUE stands for, or NIL when it is malformed."
  (cond
    ((not (%header-text-p value)) nil)
    ((%base64-sentinel-p value)
     (let ((start (length "=?base64?")) (end (- (length value) (length "?="))))
       (and (<= start end)
            (handler-case
                (encoding-protocol:decode-utf-8-strict
                 (encoding-protocol:decode (subseq value start end) :encoding :base64))
              (encoding-protocol:encoding-error () nil)))))
    (t value)))

;;; Parameters marked with x-mcp-header in a tool's inputSchema (#41)

(defparameter +data-keywords+ '("default" "const" "enum" "examples")
  "JSON Schema keywords whose value is data, not a schema.")

(defparameter +schema-map-keywords+
  '("properties" "patternProperties" "$defs" "definitions" "dependentSchemas")
  "JSON Schema keywords whose value maps names to schemas.")

(defun %markable-type-p (type)
  "True for the schema type integer, string or boolean, alone or with null."
  (flet ((primitive-p (type)
           (member type '("integer" "string" "boolean") :test #'equal)))
    (if (typep type '(and sequence (not string) (not null)))
        (let ((types (remove "null" type :test #'equal)))
          (and (= 1 (length types)) (primitive-p (elt types 0))))
        (primitive-p type))))

(defun %marked-params (schema)
  "The parameters SCHEMA, a tool's inputSchema, marks with x-mcp-header: a list of
(header-name . property-path). When a mark breaks the spec's rules → (values NIL
PROBLEM), PROBLEM a string."
  (let ((marks '()))
    (labels ((problem (control &rest args)
               (return-from %marked-params
                 (values '() (apply #'format nil control args))))
             (note (node path)
               (let ((name (gethash "x-mcp-header" node)))
                 (cond ((not (and (stringp name) (http-protocol:http-token-p name)))
                        (problem "x-mcp-header ~s is not a header name" name))
                       ((find name marks :key #'car :test #'string-equal)
                        (problem "x-mcp-header ~s is there twice" name))
                       ((not (%markable-type-p (gethash "type" node)))
                        (problem "x-mcp-header ~s is on ~{~a~^.~}, not an integer, string or boolean"
                                 name path))
                       (t (push (cons name path) marks)))))
             ;; REACHABLE: only `properties` keys lead from the root to NODE.
             (walk (node path reachable)
               (cond ((hash-table-p node)
                      (when (nth-value 1 (gethash "x-mcp-header" node))
                        (if (and reachable path)
                            (note node path)
                            (problem "x-mcp-header ~s is not on a property reached through properties alone"
                                     (gethash "x-mcp-header" node))))
                      (loop for key being the hash-keys of node using (hash-value value)
                            do (walk-keyword key value path reachable)))
                     ((typep node '(and sequence (not string)))
                      (map nil (lambda (item) (walk item nil nil)) node))))
             (walk-keyword (key value path reachable)
               (cond ((member key +data-keywords+ :test #'equal))
                     ((and (hash-table-p value)
                           (member key +schema-map-keywords+ :test #'equal))
                      (loop for name being the hash-keys of value using (hash-value node)
                            do (walk node (append path (list name))
                                     (and reachable (equal key "properties")))))
                     (t (walk value nil nil)))))
      (walk schema '() t))
    (nreverse marks)))

(defun %param-value (arguments path)
  "The value at PATH in the call's ARGUMENTS → (values VALUE PRESENT); a JSON null
counts as absent."
  (let ((value arguments))
    (dolist (key path)
      (multiple-value-bind (inner present)
          (and (hash-table-p value) (gethash key value))
        (unless present
          (return-from %param-value (values nil nil)))
        (setf value inner)))
    (if (eq value :null)
        (values nil nil)
        (values value t))))

(defun %param-integer (value)
  "VALUE as an integer when it is one in JSON (42 or 42.0), else NIL."
  (typecase value
    (integer value)
    (float (multiple-value-bind (integer rest) (truncate value)
             (and (zerop rest) integer)))))

(defun %param-text (value)
  "The header text of the JSON primitive VALUE before encoding; NIL for a value no
header stands for."
  (cond ((stringp value) value)
        ((eq value t) "true")
        ((null value) "false")
        (t (let ((integer (%param-integer value)))
             (and integer (format nil "~d" integer))))))

(defun %param-headers (marks arguments)
  "The Mcp-Param-* headers, an alist, for a call with ARGUMENTS of a tool with MARKS."
  (loop for (name . path) in marks
        for (value present) = (multiple-value-list (%param-value arguments path))
        for text = (and present (%param-text value))
        when text
          do (when (and (numberp value) (>= (abs value) (expt 2 53)))
               (error 'rpc-protocol:rpc-error
                      :message (format nil "~{~a~^.~} is outside the range of integers a header may carry (2^53)"
                                       path)
                      :code rpc-protocol:+invalid-params+))
          and collect (cons (concatenate 'string "Mcp-Param-" name)
                            (%encode-header-value text))))

(defun %integer-text-value (text)
  "The integer TEXT names, also as 42.0; else NIL."
  (let* ((dot (position #\. text))
         (end (or dot (length text))))
    (multiple-value-bind (integer stop) (parse-integer text :end end :junk-allowed t)
      (and integer
           (= stop end)
           (every (lambda (char) (char= char #\0)) (subseq text (if dot (1+ dot) end)))
           integer))))

(defun %param-header-problem (header value present)
  "What is wrong with HEADER (NIL: not sent) for a marked parameter's VALUE in the
body, or NIL."
  (let ((expected (and present (%param-text value)))
        (text (and header (%decode-header-value header))))
    (cond ((null header) (and expected "is missing"))
          ((null text) "is malformed")
          ((not present) "names a value the request body does not have")
          ((if (numberp value)
               (eql (%param-integer value) (%integer-text-value text))
               (equal text expected))
           nil)
          (t "does not match the request body"))))
