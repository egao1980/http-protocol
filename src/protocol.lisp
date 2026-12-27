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

(defun %header-pair (entry)
  "(name . value) for a header ENTRY: a cons, or a bare name (value NIL).
   The name is downcased; a value that is not a string or SECRET is printed."
  (let ((name (string-downcase (string (if (consp entry) (car entry) entry))))
        (value (if (consp entry) (cdr entry) nil)))
    (cons name (if (or (null value) (stringp value) (secret-p value))
                   value
                   (princ-to-string value)))))

(defun merge-headers (client-headers request-headers &key keep-removed)
  "One header alist from CLIENT-HEADERS (the session's) and REQUEST-HEADERS,
   as requests merges session and request headers:
   - names downcased; client headers first, then request headers;
   - a request header replaces every client header of the same name;
   - a NIL value removes the name (requests' None).
   SECRET values are kept, other non-strings printed. Repeated names within
   one list are all kept. The arguments are not changed.
   KEEP-REMOVED: a removed name stays as one (name . NIL) entry, for a
   backend whose library adds its own value when the name is missing."
  (let* ((client (mapcar #'%header-pair client-headers))
         (request (mapcar #'%header-pair request-headers))
         (names (mapcar #'car request))
         (merged (append (remove-if (lambda (pair)
                                      (member (car pair) names :test #'string=))
                                    client)
                         request)))
    (if keep-removed
        (let ((seen '()))
          (loop for pair in merged
                when (cdr pair)
                  collect pair
                else unless (member (car pair) seen :test #'string=)
                       do (push (car pair) seen)
                       and collect (list (car pair))))
        (remove nil merged :key #'cdr))))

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

(defgeneric backend-supports-cancel-token-p (backend)
  (:documentation "T when BACKEND honours a request's cancel token
(HTTP-REQUEST-TOKEN). SEND and SEND-ASYNC refuse a request with a token on
any other backend (UNSUPPORTED-OPERATION), so a token is never silently
ignored. Default: NIL.")
  (:method ((backend http-backend)) nil))

(defun %check-request-token (backend request)
  (when (and (http-request-token request)
             (not (backend-supports-cancel-token-p backend)))
    (error 'unsupported-operation :operation :cancel-token
                                  :message (format nil "backend ~A does not take a cancel token"
                                                   (backend-name backend)))))

(defun %one-shot-body-p (request)
  "T when REQUEST's body is read from a stream, so it can be sent once."
  (flet ((one-shot-p (content)
           (streamp (if (http-file-p content) (http-file-content content) content))))
    (or (one-shot-p (http-request-content request))
        (and (http-request-files request)
             (some (lambda (part) (one-shot-p (getf part :content)))
                   (build-multipart-parts nil (http-request-files request)))))))

(defun call-with-retry (request client thunk &key (sleep #'sleep))
  "Call THUNK, one attempt at REQUEST → an HTTP-RESPONSE (further values are
   passed through), under the retry policy of REQUEST or CLIENT
   (EFFECTIVE-RETRY). What every backend's SEND uses.

   RETRY-SHOULD-RETRY-P decides on a response's status and on an HTTP-ERROR
   THUNK signals. For another attempt a streamed response body is closed, and
   SLEEP is called with RETRY-DELAY-SECONDS (Retry-After when the policy
   respects it). Otherwise the response is returned, or the condition goes on
   to the caller's handlers with THUNK's restarts still there.

   A request whose body is a stream is tried once: the first attempt read it."
  (let ((retry (effective-retry request client))
        (method (http-request-method request))
        (one-shot-p (%one-shot-body-p request)))
    (loop for attempt from 1
          do (let ((response nil) (failure nil))
               (block attempt
                 (handler-bind
                     ((http-error
                        (lambda (c)
                          (when (and (not one-shot-p)
                                     (retry-should-retry-p retry attempt method
                                                           :condition c))
                            (setf failure c)
                            (return-from attempt)))))
                   (let ((values (multiple-value-list (funcall thunk))))
                     (setf response (first values))
                     (when (or one-shot-p
                               (not (retry-should-retry-p
                                     retry attempt method
                                     :status (response-status response)
                                     :response response)))
                       (return-from call-with-retry (values-list values))))))
               (%note-retry request attempt response failure)
               (when (and response (streamp (response-body response)))
                 (ignore-errors (close (response-body response) :abort t)))
               (funcall sleep (retry-delay-seconds retry attempt
                                                   :response response))))))

(defgeneric send (backend client request &key)
  (:documentation
   "Perform REQUEST on CLIENT via BACKEND. Blocking → HTTP-RESPONSE.

    HTTP version (RFC 9113 / 9112): CLIENT/REQUEST :http-version is a
    preference (:auto|:http/1.1|:http/2). Backends negotiate (ALPN RFC 7301
    or OS), enforce via ENSURE-HTTP-VERSION-AVAILABLE, and set
    RESPONSE-HTTP-VERSION. Framing/HPACK stay in the backend.")
  (:method :before ((backend http-backend) client request &key)
    (%check-request-token backend request)
    (apply-client-base-url! client request)
    (apply-url-userinfo! client request)
    (finalize-request-url! request)
    (apply-default-user-agent! client request)
    (%apply-trace-context backend client request)
    (check-request-head (http-request-method request) (http-request-url request)
                        (merge-headers (and client (http-client-headers client))
                                       (http-request-headers request)))
    (unless (backend-keeps-secrets-p backend)
      (reveal-request-secrets! client request))
    (let ((pref (effective-http-version client request)))
      (unless (backend-supports-http-version-p backend pref)
        (error 'http-version-not-available
               :requested pref
               :negotiated nil
               :message (format nil "backend ~A does not support ~A"
                                (backend-name backend) pref))))
    (%note-request-start request))
  (:method ((backend http-backend) client request &key)
    (declare (ignore client request))
    (error 'unsupported-operation :operation 'send
           :message (format nil "backend ~A does not implement SEND" (backend-name backend)))))

(defmethod send :around ((backend http-backend) client request &key)
  (declare (ignore client))
  (let* ((exchange (%open-exchange request))
         (span (and exchange (%exchange-span exchange)))
         (stack-telemetry:*current-span* (or span stack-telemetry:*current-span*))
         (stack-telemetry:*current-trace-id*
           (if span
               (stack-telemetry:telemetry-span-trace-id span)
               stack-telemetry:*current-trace-id*)))
    (%call-in-exchange request exchange #'call-next-method
                       (lambda (response)
                         (when exchange
                           (%end-exchange exchange response nil))))))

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
    (%check-request-token backend request)
    (apply-client-base-url! client request)
    (apply-url-userinfo! client request)
    (finalize-request-url! request)
    (apply-default-user-agent! client request)
    (%apply-trace-context backend client request)
    (check-request-head (http-request-method request) (http-request-url request)
                        (merge-headers (and client (http-client-headers client))
                                       (http-request-headers request)))
    (unless (backend-keeps-secrets-p backend)
      (reveal-request-secrets! client request))
    (let ((pref (effective-http-version client request)))
      (unless (backend-supports-http-version-p backend pref)
        (error 'http-version-not-available
               :requested pref
               :negotiated nil
               :message (format nil "backend ~A does not support ~A"
                                (backend-name backend) pref))))
    (%note-request-start request))
  (:method ((backend http-backend) client request &key callback error-callback)
    (declare (ignore client request callback error-callback))
    (error 'unsupported-operation :operation 'send-async
           :message (format nil "backend ~A does not implement SEND-ASYNC" (backend-name backend)))))

(defmethod send-async :around ((backend http-backend) client request
                               &rest args &key callback error-callback)
  ;; The callbacks end the exchange.
  (let ((exchange (%open-exchange request)))
    (%call-in-exchange
     request exchange
     (if exchange
         (lambda ()
           (apply #'call-next-method backend client request
                  :callback (lambda (response)
                              (%end-exchange exchange response nil)
                              (when callback (funcall callback response)))
                  :error-callback (lambda (condition)
                                    (%end-exchange exchange nil condition)
                                    (if error-callback
                                        (funcall error-callback condition)
                                        (error condition)))
                  args))
         #'call-next-method)
     #'identity)))

(defgeneric cancel-request (backend handle)
  (:documentation "Cancel an in-flight SEND-ASYNC handle.")
  (:method ((backend http-backend) handle)
    (declare (ignore handle))
    (error 'unsupported-operation :operation 'cancel-request
           :message (format nil "backend ~A does not implement CANCEL-REQUEST"
                            (backend-name backend)))))

(defgeneric backend-close-client (backend client)
  (:documentation "Release what BACKEND holds for CLIENT: an own I/O thread,
its pooled connections. Called by CLOSE-HTTP-CLIENT; may run more than
once for the same client. Default: nothing to release.")
  (:method ((backend http-backend) client)
    (declare (ignore client))
    nil))

(defgeneric close-http-client (client)
  (:documentation "Close CLIENT whatever its backend (httpx Client.close(),
Java HttpClient.close()): the backend releases what it holds for it
(BACKEND-CLOSE-CLIENT). Safe to call twice. Returns CLIENT.")
  (:method ((client http-client))
    (backend-close-client (http-client-backend client) client)
    client))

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
