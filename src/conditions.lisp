(in-package #:http-protocol)

(define-condition http-error (error)
  ((message :initarg :message :reader http-error-message :initform nil))
  (:report (lambda (c s)
             (format s "~@[~A~]" (http-error-message c)))))

(define-condition http-protocol-error (http-error) ())

(define-condition unsupported-content-coding (http-protocol-error)
  ((coding :initarg :coding :reader unsupported-content-coding-coding))
  (:report (lambda (c s)
             (format s "Unsupported Content-Encoding: ~S~@[ — ~A~]"
                     (unsupported-content-coding-coding c)
                     (http-error-message c)))))

(define-condition unsupported-operation (http-protocol-error)
  ((operation :initarg :operation :reader unsupported-operation-operation :initform nil))
  (:report (lambda (c s)
             (format s "Unsupported HTTP operation~@[ ~S~]~@[ — ~A~]"
                     (unsupported-operation-operation c)
                     (http-error-message c)))))

(define-condition http-version-not-available (unsupported-operation)
  ((requested :initarg :requested :reader http-version-not-available-requested
              :initform :http/2)
   (negotiated :initarg :negotiated :reader http-version-not-available-negotiated
               :initform nil))
  (:default-initargs :operation 'http-version)
  (:report (lambda (c s)
             (format s "HTTP version ~S not available~@[ (negotiated ~S)~]~@[ — ~A~]"
                     (http-version-not-available-requested c)
                     (http-version-not-available-negotiated c)
                     (http-error-message c)))))

(define-condition proxy-tls-unsupported (unsupported-operation)
  ((proxy :initarg :proxy :initform nil :reader proxy-tls-unsupported-proxy
          :documentation "The https:// proxy URL, without userinfo
           (REDACT-PROXY-URL). The report redacts it again.")
   (backend :initarg :backend :initform nil :reader proxy-tls-unsupported-backend
            :documentation "Name of the backend that refused, or NIL."))
  (:default-initargs :operation :https-proxy)
  (:documentation
   "The backend cannot speak TLS to an https:// proxy (PROXY-KIND :HTTPS), so
    it refuses the request instead of sending the request line and
    Proxy-Authorization to the proxy in cleartext (#53). Signalled before any
    octet goes to the proxy. Backends establish USE-VALUE (another proxy URL,
    or NIL for a direct connection) where they can take one.")
  (:report (lambda (c s)
             (format s "~@[~A: ~]cannot speak TLS to the https:// proxy~@[ ~A~]; ~
                        refusing to send the request and its proxy credentials ~
                        in cleartext~@[ — ~A~]"
                     (proxy-tls-unsupported-backend c)
                     (redact-proxy-url (proxy-tls-unsupported-proxy c))
                     (http-error-message c)))))

(define-condition system-proxy-unavailable (warning) ()
  (:documentation
   "The Windows system proxy settings were not read, because reading the
    registry needs a process backend and PROCESS-PROTOCOL:*PROCESS-BACKEND* is
    NIL (#137). The proxy environment variables still count. MUFFLE-WARNING
    goes on without the registry settings.")
  (:report "The Windows system proxy settings were not read: no process backend is loaded. Load one (such as the system process-backend-uiop), or give :PROXY or :USE-SYSTEM-PROXY NIL."))

(define-condition http-connection-error (http-error) ())

(define-condition http-incomplete-response (http-protocol-error http-connection-error)
  ((octets :initarg :octets :initform nil
           :reader http-incomplete-response-octets
           :documentation "Response octets received before the connection
ended (0: none at all), or NIL when the backend does not count them."))
  (:default-initargs :message "incomplete HTTP response")
  (:documentation
   "The connection ended before the response was complete: no status line,
    cut-off headers, or a body shorter than its framing (Content-Length,
    chunked) promised. A transport failure, so HTTP-RETRY retries it, on the
    READ budget, like a dropped connection. It is also an HTTP-PROTOCOL-ERROR,
    which is what backends signalled before it had a type: existing handlers
    still match.")
  (:report (lambda (c s)
             (format s "~A~@[ after ~D response octet~:P~]"
                     (or (http-error-message c) "incomplete HTTP response")
                     (http-incomplete-response-octets c)))))

;;; Response size limits (#96). Each is a client option: a key of
;;; MAKE-HTTP-CLIENT's :DEFAULTS (NIL there: no limit), else the special
;;; (CLIENT-RESPONSE-LIMIT). Past one: HTTP-RESPONSE-TOO-LARGE.

(defvar *max-response-header-octets* (* 1024 1024)
  "Default for :MAX-RESPONSE-HEADER-OCTETS: the most octets a response header
   block (interim 1xx responses included, and a proxy's CONNECT reply) may
   take. NIL: no limit.")

(defvar *max-interim-responses* 16
  "Default for :MAX-INTERIM-RESPONSES: the most 1xx responses (100
   Continue, 103 Early Hints) before the final one. NIL: no limit.")

(defvar *max-response-body-octets* (* 1024 1024 1024)
  "Default for :MAX-RESPONSE-BODY-OCTETS: the most octets a body read whole
   (not :WANT-STREAM) may hold, on the wire and again once its content
   codings are decoded. A backend refuses a larger Content-Length before it
   reads (or allocates) the body. NIL: no limit. A streamed body has no
   limit: the caller reads what it wants.")

(defvar *max-content-codings* 5
  "Default for :MAX-CONTENT-CODINGS: the most codings Content-Encoding and
   Transfer-Encoding together may stack on a body (curl and urllib3 allow
   5). NIL: no limit.")

(define-condition http-response-too-large (http-protocol-error)
  ((limit-name :initarg :limit-name :initform nil
               :reader http-response-too-large-limit-name
               :documentation "Which limit: :MAX-RESPONSE-HEADER-OCTETS,
:MAX-INTERIM-RESPONSES, :MAX-RESPONSE-BODY-OCTETS or :MAX-CONTENT-CODINGS,
the client :DEFAULTS key that sets it.")
   (limit :initarg :limit :initform nil :reader http-response-too-large-limit
          :documentation "The limit's value.")
   (detail :initarg :detail :initform nil :reader http-response-too-large-detail
           :documentation "What went over it, in words."))
  (:report (lambda (c s)
             (format s "HTTP response over the limit ~S ~D~@[: ~A~]"
                     (http-response-too-large-limit-name c)
                     (http-response-too-large-limit c)
                     (http-response-too-large-detail c))))
  (:documentation
   "A response went over one of the client's size limits (header block, 1xx
    count, body read whole, decoded body, stacked codings). Signalled before
    the octets past the limit are kept; the connection is closed, not pooled.
    Raise the limit with the client's :DEFAULTS key named by
    HTTP-RESPONSE-TOO-LARGE-LIMIT-NAME (NIL: no limit), or its special
    variable, or ask for :WANT-STREAM T."))

(defun %response-too-large (limit-name limit detail)
  (error 'http-response-too-large :limit-name limit-name :limit limit
                                  :detail detail :message detail))

(define-condition http-timeout-error (http-error) ())
(define-condition http-tls-error (http-error) ())
(define-condition http-redirect-error (http-error) ())
(define-condition http-canceled (http-error) ())

(define-condition http-status-error (http-error)
  ((response :initarg :response :reader http-status-error-response)
   (status :initarg :status :reader http-status-error-status)))

(define-condition http-client-error (http-status-error) ())
(define-condition http-server-error (http-status-error) ())
