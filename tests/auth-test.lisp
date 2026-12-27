(in-package #:mcp-backend-streamable-http/tests)

;;; 0.7.0 (#27): :AUTHENTICATE (Clack env → principal or NIL) and
;;; BEARER-AUTHENTICATOR. NIL → 401 with WWW-Authenticate: Bearer, before the
;;; body is read; the principal is RPC-PROTOCOL:*RPC-PRINCIPAL* in handlers.

(defun %auth-env (authorization &rest keys)
  (let ((env (apply #'%env :host "127.0.0.1:8080" keys)))
    (when authorization
      (setf (gethash "authorization" (getf env :headers)) authorization))
    env))

(defun %whoami-server ()
  (let ((server (%plain-server)))
    (mcp-protocol:register-tool
     server
     (mcp-protocol:make-mcp-tool
      "whoami"
      :handler (lambda (args)
                 (declare (ignore args))
                 (format nil "~a" rpc-protocol:*rpc-principal*))))
    server))

(defun %whoami-body (&optional (id 5))
  (rpc-protocol:encode-request "tools/call"
                               (mcp-protocol:json-object "name" "whoami"
                                                         "arguments" (mcp-protocol:json-object))
                               :id id))

(defun %answer-text (res)
  (let* ((msg (rpc-protocol:decode-message (first (third res))))
         (result (and (hash-table-p msg) (gethash "result" msg)))
         (content (and (hash-table-p result) (gethash "content" result))))
    (and content (gethash "text" (elt content 0)))))

(defun %tokens ()
  '(("tok-alice" . :alice) ("tok-bob" . :bob)))

(defun %auth-app (&rest keys)
  (apply #'mcp-backend-streamable-http:make-mcp-app (%whoami-server)
         :authenticate (mcp-backend-streamable-http:bearer-authenticator (%tokens))
         keys))

(deftest-parametrize refused-callers
    ((authorization)
     :ids ("no-header" "wrong-token" "prefix-of-token" "token-and-more" "no-scheme"
           "basic-scheme" "empty-token")
     (nil)
     ("Bearer nope")
     ("Bearer tok-ali")
     ("Bearer tok-alice2")
     ("tok-alice")
     ("Basic tok-alice")
     ("Bearer "))
  (let ((res (funcall (%auth-app) (%auth-env authorization :body (%whoami-body)))))
    (ok (eql 401 (first res)) (format nil "~s → ~s" authorization (first res)))
    (ok (equal "Bearer" (getf (second res) :www-authenticate)))))

(deftest right-token-reaches-the-handler-as-principal
  (let* ((app (%auth-app))
         (res (funcall app (%auth-env "Bearer tok-alice" :body (%whoami-body)))))
    (ok (eql 200 (first res)))
    (ok (equal "ALICE" (%answer-text res)))))

(deftest two-tokens-two-principals
  (let ((app (%auth-app)))
    (ok (equal "ALICE" (%answer-text (funcall app (%auth-env "Bearer tok-alice"
                                                           :body (%whoami-body))))))
    (ok (equal "BOB" (%answer-text (funcall app (%auth-env "Bearer tok-bob"
                                                         :body (%whoami-body))))))
    (ok (equal "BOB" (%answer-text (funcall app (%auth-env "bearer tok-bob"
                                                         :body (%whoami-body)))))
        "the scheme is case-insensitive")))

(deftest refused-before-the-body-is-read
  (let ((res (funcall (%auth-app) (%auth-env "Bearer nope" :body "{\"jsonrpc\""
                                                          :content-type "text/plain"))))
    (ok (eql 401 (first res)) "not 415 or 400: the body is never looked at")))

(deftest host-guard-comes-first
  (let ((res (funcall (%auth-app)
                      (let ((env (%auth-env "Bearer tok-alice" :body (%whoami-body))))
                        (setf (gethash "host" (getf env :headers)) "evil.example:8080")
                        env))))
    (ok (eql 403 (first res)))))

(deftest delete-needs-a-principal-too
  (let ((app (%auth-app)))
    (ok (eql 401 (first (funcall app (%auth-env nil :method :delete :session "s-1")))))))

(deftest custom-authenticate-sees-the-env
  (let* ((app (mcp-backend-streamable-http:make-mcp-app
               (%whoami-server)
               :authenticate (lambda (env)
                               (let ((key (gethash "x-api-key" (getf env :headers))))
                                 (and (equal key "k1") "svc-1")))))
         (env (%auth-env nil :body (%whoami-body))))
    (ok (eql 401 (first (funcall app env))))
    (setf (gethash "x-api-key" (getf env :headers)) "k1")
    (ok (equal "svc-1" (%answer-text (funcall app env))))))

(deftest no-authenticate-is-anonymous
  (let ((res (funcall (mcp-backend-streamable-http:make-mcp-app (%whoami-server))
                      (%auth-env nil :body (%whoami-body)))))
    (ok (eql 200 (first res)))
    (ok (equal "NIL" (%answer-text res)))))

(deftest sessions-belong-to-their-principal
  (let* ((app (%auth-app :session-id-function (%counter-ids)))
         (open (funcall app (%auth-env "Bearer tok-alice" :body (%initialize-body 1))))
         (sid (getf (second open) :mcp-session-id)))
    (ok (equal "s-1" sid))
    (ok (equal "ALICE" (%answer-text (funcall app (%auth-env "Bearer tok-alice" :session sid
                                                           :body (%whoami-body))))))
    (ok (eql 404 (first (funcall app (%auth-env "Bearer tok-bob" :session sid
                                               :body (%whoami-body)))))
        "another principal cannot use the session")
    (ok (eql 404 (first (funcall app (%auth-env "Bearer tok-bob" :method :delete :session sid))))
        "nor end it")
    (ok (eql 204 (first (funcall app (%auth-env "Bearer tok-alice" :method :delete
                                                                   :session sid)))))))

;;; 0.9.0 (#32): :PRINCIPAL-TEST compares the caller with the session's opener.

(defstruct %claims subject)

(defun %claims-app (&rest keys)
  "An app whose :AUTHENTICATE builds a fresh %CLAIMS per request; KEYS win."
  (apply #'mcp-backend-streamable-http:make-mcp-app (%whoami-server)
         (append keys
                 (list :authenticate (lambda (env)
                                       (let ((user (gethash "authorization" (getf env :headers))))
                                         (and user (make-%claims :subject user))))
                       :session-id-function (%counter-ids)))))

(defun %claims-statuses (app)
  "Statuses of: ann opens; ann, then bob, call and DELETE in ann's session."
  (flet ((status (&rest keys) (first (funcall app (apply #'%auth-env keys)))))
    (list (status "ann" :body (%initialize-body 1))
          (status "ann" :session "s-1" :body (%whoami-body))
          (status "bob" :session "s-1" :body (%whoami-body))
          (status "bob" :session "s-1" :method :delete)
          (status "ann" :session "s-1" :method :delete))))

(deftest principal-test-matches-fresh-principals
  (ok (equal '(200 200 404 404 204)
             (%claims-statuses
              (%claims-app :principal-test (lambda (opener caller)
                                             (equal (%claims-subject opener)
                                                    (%claims-subject caller)))))))
  (ok (equal '(200 404 404 404 404) (%claims-statuses (%claims-app)))
      "the default is EQUAL: fresh objects never match"))

;;; #48: the README's recipe for a claims table. A claim that is missing for
;;; both callers must not make them the same.

(defun %same-subject-p (opener caller)
  "SAME-SUBJECT-P of the README, word for word."
  (flet ((same (claim)
           (let ((value (gethash claim opener)))
             (and (stringp value)
                  (string/= value "")
                  (equal value (gethash claim caller))))))
    (and (same "iss") (same "sub"))))

(deftest-parametrize readme-recipe-needs-issuer-and-subject
    ((subject-claim issuer statuses)
     :ids ("both" "no-subject" "no-issuer" "empty-issuer")
     ("sub" "https://issuer.example" '(200 200 404 404 204))
     ("client_id" "https://issuer.example" '(200 404 404 404 404))
     ("sub" nil '(200 404 404 404 404))
     ("sub" "" '(200 404 404 404 404)))
  (ok (equal statuses
             (%claims-statuses
              (%claims-app
               :principal-test #'%same-subject-p
               :authenticate (lambda (env)
                               (mcp-protocol:json-object
                                "iss" issuer
                                subject-claim (gethash "authorization"
                                                       (getf env :headers)))))))))

(deftest principal-test-that-signals-refuses
  (ok (equal '(200 404 404 404 404)
             (%claims-statuses
              (%claims-app :principal-test (lambda (opener caller)
                                             (declare (ignore opener caller))
                                             (error "cannot compare")))))))

;;; #49: a session that exists but has another principal is warned of, once per app.

(defparameter +mismatch+ "principal does not match")

(deftest a-principal-mismatch-is-warned-of-once-per-app
  (with-log-text (text)
    (let* ((app (%claims-app :session-id-function (constantly "s-secret")))
           (refused (flet ((call (user session)
                             (funcall app (%auth-env user :session session
                                                          :body (%whoami-body)))))
                      (funcall app (%auth-env "tok-ann" :body (%initialize-body 1)))
                      (ok (equal '(404 (:content-type "text/plain")
                                   ("unknown or expired session"))
                                 (call "tok-ann" "s-other")))
                      (ng (search +mismatch+ (text)) "not for an unknown id")
                      (list (call "tok-ann" "s-secret") (call "tok-bob" "s-secret")))))
      (dolist (answer refused)
        (ok (equal '(404 (:content-type "text/plain") ("unknown or expired session")) answer)
            "the same answer as for an unknown id"))
      (let ((log (text)))
        (ok (eql 1 (%count-of +mismatch+ log)) log)
        (dolist (part '("WARN" ":PRINCIPAL-TEST" "EQUAL" "may"))
          (ok (search part log) part))
        (dolist (secret '("tok-ann" "tok-bob" "s-secret" "CLAIMS"))
          (ng (search secret log) secret))))
    (%claims-statuses (%claims-app))
    (ok (eql 2 (%count-of +mismatch+ (text))) "another app warns for itself")))

(deftest no-mismatch-warning-without-a-mismatch
  (with-log-text (text)
    (let ((app (%claims-app :principal-test (lambda (a b)
                                              (equal (%claims-subject a) (%claims-subject b))))))
      (funcall app (%auth-env "ann" :body (%initialize-body 1)))
      (funcall app (%auth-env "ann" :session "s-1" :body (%whoami-body))))
    (%claims-statuses (%claims-app :principal-test (lambda (a b)
                                                     (declare (ignore a b))
                                                     (error "cannot compare"))))
    (ng (search +mismatch+ (text)) "a test that fails has its own line")))

(deftest a-principal-mismatch-in-many-threads-is-warned-of-once
  (with-log-text (text)
    (let ((app (%claims-app))
          (backend log-protocol:*log-backend*)
          (gate (concurrency-protocol:make-semaphore)))
      (funcall app (%auth-env "ann" :body (%initialize-body 1)))
      (flet ((call ()
               (let ((log-protocol:*log-backend* backend)
                     (log-protocol:*log-level* :warn)
                     (log-protocol:*log-async* nil))
                 (concurrency-protocol:wait-on-semaphore gate)
                 (loop repeat 20
                       collect (first (funcall app (%auth-env "ann" :session "s-1"
                                                                    :body (%whoami-body))))))))
        (let ((threads (loop repeat 16 collect (concurrency-protocol:make-thread #'call))))
          (concurrency-protocol:signal-semaphore gate :count 16)
          (ok (every (lambda (status) (eql 404 status))
                     (mapcan #'concurrency-protocol:join-thread threads)))))
      (ok (eql 1 (%count-of +mismatch+ (text)))))))

(deftest principal-test-never-sees-an-anonymous-caller
  (let ((app (mcp-backend-streamable-http:make-mcp-app
              (%whoami-server)
              :session-id-function (%counter-ids)
              :principal-test (lambda (opener caller)
                                (declare (ignore opener caller))
                                (error "called without a principal")))))
    (ok (eql 200 (first (funcall app (%auth-env nil :body (%initialize-body 1))))))
    (ok (eql 200 (first (funcall app (%auth-env nil :session "s-1" :body (%whoami-body))))))))

(deftest principal-test-is-checked
  (ok (signals (%claims-app :principal-test nil) 'type-error))
  (ok (signals (%claims-app :principal-test "equal") 'type-error)))

(deftest bearer-authenticator-takes-a-hash-table
  (let ((table (make-hash-table :test 'equal)))
    (setf (gethash "t1" table) "p1")
    (let ((auth (mcp-backend-streamable-http:bearer-authenticator table)))
      (ok (equal "p1" (funcall auth (%auth-env "Bearer t1"))))
      (ok (null (funcall auth (%auth-env "Bearer t2")))))))

(deftest bearer-authenticator-checks-its-tokens
  (ok (signals (mcp-backend-streamable-http:bearer-authenticator '(("" . :p)))
               'type-error)
      "an empty token")
  (ok (signals (mcp-backend-streamable-http:bearer-authenticator '(("t" . nil)))
               'type-error)
      "a NIL principal"))
