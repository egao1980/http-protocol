(in-package #:http-protocol)

;;; Client protocol generics. Backends specialize SEND / MAKE-HTTP-CLIENT.

(defgeneric make-http-client (backend &key base-url headers cookie-jar auth timeout
                                      retry max-redirects proxy pool verify
                                      http-version
                                      &allow-other-keys)
  (:documentation "Create an HTTP-CLIENT for BACKEND (urllib3/httpx Session shape).
   COOKIE-JAR defaults to a fresh empty jar when omitted.
   TIMEOUT / RETRY / PROXY / POOL are protocol CLOS values (see timeout/retry/proxy/pool).
   AUTH defaults to NIL — (:basic u p) | (:bearer tok) | Authorization string.
   HTTP-VERSION — :auto (prefer HTTP/2) | :http/1.1 | :http/2.")
  (:method ((backend http-backend) &rest keys
            &key (cookie-jar nil cookie-jar-p) &allow-other-keys)
    (let ((keys* (loop for (k v) on keys by #'cddr
                       unless (eq k :cookie-jar)
                         collect k and collect v)))
      (apply #'make-instance 'http-client
             :backend backend
             :cookie-jar (if cookie-jar-p
                             cookie-jar
                             (cl-cookie:make-cookie-jar))
             keys*))))

(defgeneric backend-keeps-secrets-p (backend)
  (:documentation
   "T when BACKEND keeps SECRET header values (and :auth parts) wrapped until
    it writes them to the wire, so that its frames and conditions never hold
    the plain credential. For any other backend the SEND / SEND-ASYNC :BEFORE
    method unwraps them first (REVEAL), so old backends keep working.")
  (:method ((backend t)) nil))

(defun reveal-request-secrets! (client request)
  "Unwrap SECRET values in REQUEST (and CLIENT) headers and :auth, in place.
   Called for backends that do not KEEP-SECRETS."
  (flet ((fix-headers (h) (if h (reveal-headers h) h)))
    (setf (http-request-headers request) (fix-headers (http-request-headers request)))
    (when (%auth-has-secret-p (http-request-auth request))
      (setf (http-request-auth request) (%reveal-auth (http-request-auth request))))
    (when client
      (setf (http-client-headers client) (fix-headers (http-client-headers client)))
      (when (%auth-has-secret-p (http-client-auth client))
        (setf (http-client-auth client) (%reveal-auth (http-client-auth client)))))
    request))

(defvar *default-user-agent*
  (format nil "http-protocol/~A"
          #.(or (asdf:component-version (asdf:find-system "http-protocol" nil))
                "0"))
  "User-Agent value sent when neither the client nor the request names one.
   NIL sends none. A client or request header overrides it; a User-Agent
   header with a NIL value removes it (requests' headers={'User-Agent': None}).")

(defun %user-agent-named-p (headers)
  (some (lambda (pair)
          (and (consp pair)
               (string-equal (string (car pair)) "user-agent")))
        headers))

(defun apply-default-user-agent! (client request)
  "Add *DEFAULT-USER-AGENT* to REQUEST's headers unless CLIENT or REQUEST
   already names User-Agent (with any value, NIL included). Called by the
   SEND / SEND-ASYNC :BEFORE methods; the caller's header list is not changed.
   With *DEFAULT-USER-AGENT* NIL it adds (\"User-Agent\" . NIL), so the choice
   travels with REQUEST to a backend thread that does not see the binding (#83)."
  (unless (or (%user-agent-named-p (http-request-headers request))
              (and client (%user-agent-named-p (http-client-headers client))))
    (setf (http-request-headers request)
          (append (http-request-headers request)
                  (list (cons "User-Agent" *default-user-agent*)))))
  request)

(defgeneric send (backend client request &key)
  (:documentation
   "Perform REQUEST on CLIENT via BACKEND. Blocking → HTTP-RESPONSE.

    HTTP version (RFC 9113 / 9112): CLIENT/REQUEST :http-version is a
    preference (:auto|:http/1.1|:http/2). Backends negotiate (ALPN RFC 7301
    or OS), enforce via ENSURE-HTTP-VERSION-AVAILABLE, and set
    RESPONSE-HTTP-VERSION. Framing/HPACK stay in the backend.")
  (:method :before ((backend http-backend) client request &key)
    (apply-client-base-url! client request)
    (finalize-request-url! request)
    (apply-default-user-agent! client request)
    (unless (backend-keeps-secrets-p backend)
      (reveal-request-secrets! client request))
    (let ((pref (effective-http-version client request)))
      (unless (backend-supports-http-version-p backend pref)
        (error 'http-version-not-available
               :requested pref
               :negotiated nil
               :message (format nil "backend ~A does not support ~A"
                                (backend-name backend) pref)))))
  (:method ((backend http-backend) client request &key)
    (declare (ignore client request))
    (error 'unsupported-operation :operation 'send
           :message (format nil "backend ~A does not implement SEND" (backend-name backend)))))

(defgeneric send-async (backend client request &key callback error-callback)
  (:documentation
   "Start REQUEST asynchronously on CLIENT.

    Protocol primitive (callback + cancel token). CALLBACK is called with an
    HTTP-RESPONSE on success; ERROR-CALLBACK with a condition on failure.
    Returns an opaque handle for CANCEL-REQUEST.

    Facade layers wrap this as a Blackbird-shaped promise — backends must not
    hard-depend on Blackbird.

    :BEFORE joins CLIENT :base-url (relative URL) then merges REQUEST :params.")
  (:method :before ((backend http-backend) client request &key callback error-callback)
    (declare (ignore callback error-callback))
    (apply-client-base-url! client request)
    (finalize-request-url! request)
    (apply-default-user-agent! client request)
    (unless (backend-keeps-secrets-p backend)
      (reveal-request-secrets! client request))
    (let ((pref (effective-http-version client request)))
      (unless (backend-supports-http-version-p backend pref)
        (error 'http-version-not-available
               :requested pref
               :negotiated nil
               :message (format nil "backend ~A does not support ~A"
                                (backend-name backend) pref)))))
  (:method ((backend http-backend) client request &key callback error-callback)
    (declare (ignore client request callback error-callback))
    (error 'unsupported-operation :operation 'send-async
           :message (format nil "backend ~A does not implement SEND-ASYNC" (backend-name backend)))))

(defgeneric cancel-request (backend handle)
  (:documentation "Cancel an in-flight SEND-ASYNC handle.")
  (:method ((backend http-backend) handle)
    (declare (ignore handle))
    (error 'unsupported-operation :operation 'cancel-request
           :message (format nil "backend ~A does not implement CANCEL-REQUEST"
                            (backend-name backend)))))

(defun raise-for-status (response)
  "Signal http-client-error / http-server-error when status is 4xx/5xx."
  (check-type response http-response)
  (let ((status (response-status response)))
    (cond ((<= 400 status 499)
           (error 'http-client-error :status status :response response
                  :message (format nil "HTTP ~D" status)))
          ((<= 500 status 599)
           (error 'http-server-error :status status :response response
                  :message (format nil "HTTP ~D" status)))
          (t response))))
