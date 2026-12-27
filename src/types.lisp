(in-package #:http-protocol)

;;; Value types for the HTTP client protocol (brief § Protocol surface).

(defclass http-backend ()
  ((name :initarg :name :reader backend-name :initform "unknown")))

(defun http-backend-p (x) (typep x 'http-backend))

(defclass http-client ()
  ((backend :initarg :backend :reader http-client-backend)
   (base-url :initarg :base-url :accessor http-client-base-url :initform nil)
   (headers :initarg :headers :accessor http-client-headers :initform nil)
   (cookie-jar :initarg :cookie-jar :accessor http-client-cookie-jar
               :initform nil
               :documentation "cl-cookie:cookie-jar (requests Session jar). Lazy-created by backends.")
   (auth :initarg :auth :accessor http-client-auth :initform nil
         :documentation "Default :auth — (:basic u p) | (:bearer tok) | string.")
   (timeout :initarg :timeout :accessor http-client-timeout :initform nil
            :documentation "HTTP-TIMEOUT | number (total) | plist | NIL.")
   (retry :initarg :retry :accessor http-client-retry :initform nil
          :documentation "HTTP-RETRY | integer total | T | NIL (no retry).")
   (max-redirects :initarg :max-redirects :accessor http-client-max-redirects :initform 5)
   (proxy :initarg :proxy :accessor http-client-proxy :initform nil
          :documentation "HTTP-PROXY-CONFIG | URL string | scheme/host alist | NIL → *default-proxy-config*.")
   (pool :initarg :pool :accessor http-client-pool :initform t
         :documentation
         "HTTP-CONNECTION-POOL | T (shared *default-connection-pool*) | NIL.
          Concrete pools are backend subclasses of HTTP-CONNECTION-POOL.")
   (verify :initarg :verify :accessor http-client-verify :initform t)
   (trace-context :initarg :trace-context :accessor http-client-trace-context :initform nil
                  :documentation "Whether requests carry the headers of their span
        (W3C traceparent, tracestate): NIL no, T to every host, or a list of host
        names: to those only.")
   (trace-baggage :initarg :trace-baggage :accessor http-client-trace-baggage :initform nil
                  :documentation "What goes along as W3C baggage where TRACE-CONTEXT
        allows: keys and entries as STACK-TELEMETRY:INJECT-TRACE-CONTEXT takes them.")
   (http-version :initarg :http-version :accessor http-client-http-version
                 :initform :auto
                 :documentation
                 "Preferred HTTP version: :auto (prefer 2) | :http/1.1 | :http/2.
                  Actual negotiated version is on RESPONSE-HTTP-VERSION.")
   (defaults :initarg :defaults :accessor http-client-defaults :initform nil
     :documentation "Plist of extra defaults. A backend reads its own keys
           (http-backend-async: :STRICT-TLS-EOF) and ignores the rest. Every
           backend reads the response size limits (#96):
           :MAX-RESPONSE-HEADER-OCTETS, :MAX-INTERIM-RESPONSES,
           :MAX-RESPONSE-BODY-OCTETS, :MAX-CONTENT-CODINGS (NIL: no limit;
           missing: the special of the same name; CLIENT-RESPONSE-LIMIT).")))

(defun http-client-p (x) (typep x 'http-client))

(defparameter +response-limit-specials+
  '((:max-response-header-octets . *max-response-header-octets*)
    (:max-interim-responses . *max-interim-responses*)
    (:max-response-body-octets . *max-response-body-octets*)
    (:max-content-codings . *max-content-codings*))
  "Each response size limit key (#96) and the special that is its default.")

(defun client-response-limit (client key)
  "CLIENT's response size limit KEY (:MAX-RESPONSE-HEADER-OCTETS,
   :MAX-INTERIM-RESPONSES, :MAX-RESPONSE-BODY-OCTETS, :MAX-CONTENT-CODINGS):
   its value in CLIENT's :DEFAULTS when there (NIL: no limit), else the
   special of the same name, read now. CLIENT may be NIL. A backend calls it
   for each request and signals HTTP-RESPONSE-TOO-LARGE past the limit."
  (let ((special (cdr (assoc key +response-limit-specials+))))
    (unless special
      (error 'http-protocol-error
             :message (format nil "no response size limit ~S (one of ~{~S~^, ~})"
                              key (mapcar #'car +response-limit-specials+))))
    (getf (and client (http-client-defaults client)) key (symbol-value special))))

;;; Upload / download file value — stream + metadata. No filesystem here
;;; (urllib3/httpx layer). Path open/save + MIME guess → requests-like lib later.

(defclass http-file ()
  ((filename :initarg :filename :accessor http-file-filename :initform nil
             :documentation "Suggested filename for Content-Disposition (string or NIL).")
   (content-type :initarg :content-type :accessor http-file-content-type
                 :initform "application/octet-stream")
   (content-length :initarg :content-length :accessor http-file-content-length
                   :initform nil
                   :documentation "Octet length when known (enables Content-Length); else NIL.")
   (content :initarg :content :accessor http-file-content
            :documentation "Binary input stream, octet vector, or UTF-8 string.")
   (field-name :initarg :field-name :accessor http-file-field-name :initform nil
               :documentation "Optional multipart field name when not supplied by alist key.")))

(defun http-file-p (x) (typep x 'http-file))

(defun %check-body-content (content what &key (allow-null t))
  "CONTENT of an HTTP-FILE or a multipart part, when it is a stream, a string
   (sent as UTF-8), a vector of (UNSIGNED-BYTE 8), or NIL with ALLOW-NULL.
   Anything else → HTTP-PROTOCOL-ERROR naming WHAT and CONTENT's type (never
   CONTENT itself: it may be large or secret)."
  (unless (or (streamp content)
              (stringp content)
              (typep content '(vector (unsigned-byte 8)))
              (and allow-null (null content)))
    (error 'http-protocol-error
           :message (format nil "~A must be a stream, a string or a vector of ~
                                 (unsigned-byte 8), not ~S"
                            what (type-of content))))
  content)

(defun make-http-file (content &key filename content-type content-length field-name)
  "Build an HTTP-FILE. CONTENT is a binary input stream, a string (sent as
   UTF-8) or a vector of (UNSIGNED-BYTE 8). Anything else, a vector of other
   elements included, → HTTP-PROTOCOL-ERROR here (http-protocol#57)."
  (%check-body-content content "HTTP-FILE content" :allow-null nil)
  (make-instance 'http-file
                 :content content
                 :filename filename
                 :content-type (or content-type "application/octet-stream")
                 :content-length content-length
                 :field-name field-name))

(defclass http-request ()
  ((method :initarg :method :accessor http-request-method :initform :get)
   (url :initarg :url :accessor http-request-url)
   (headers :initarg :headers :accessor http-request-headers :initform nil)
   (content :initarg :content :accessor http-request-content :initform nil
            :documentation "Raw body: octets / string / binary input stream / http-file.")
   (data :initarg :data :accessor http-request-data :initform nil
         :documentation "Typed application payload; serialized by ENCODE-HTTP-DATA.")
   (data-type :initarg :data-type :accessor http-request-data-type :initform :auto
              :documentation "Encode type for :data — :auto|:text|:octets|:urlencoded|:json|media-type.")
   (form-data :initarg :form-data :accessor http-request-form-data :initform nil
              :documentation "HTML form fields alist. Alone → urlencoded; with :files → multipart.")
   (files :initarg :files :accessor http-request-files :initform nil
          :documentation "Multipart files: alist ((name . http-file|stream|octets)…) or list of http-file.")
   (params :initarg :params :accessor http-request-params :initform nil
           :documentation "Query alist merged into URL via quri before SEND.")
   (timeout :initarg :timeout :accessor http-request-timeout :initform nil
            :documentation "Overrides client; HTTP-TIMEOUT | number | plist.")
   (retry :initarg :retry :accessor http-request-retry :initform nil
          :documentation "Overrides client; HTTP-RETRY | integer | T | NIL.")
   (max-redirects :initarg :max-redirects :accessor http-request-max-redirects :initform nil)
   (proxy :initarg :proxy :accessor http-request-proxy :initform nil
          :documentation "Overrides client proxy config for this request.")
   (cookies :initarg :cookies :accessor http-request-cookies :initform nil
            :documentation "Per-request cookies: alist ((name . value)…) merged into jar, or a cookie-jar.")
   (auth :initarg :auth :accessor http-request-auth :initform nil
         :documentation "(:basic u p) | (:bearer tok) | string; overrides client auth.")
   (range :initarg :range :accessor http-request-range :initform nil
          :documentation "(start end) | (start) | string → Range header.")
   (accept-encoding :initarg :accept-encoding :accessor http-request-accept-encoding
                    :initform :default
                    :documentation "T/:default → available-content-codings; NIL → omit; list/string → use.")
   (content-encoding :initarg :content-encoding :accessor http-request-content-encoding
                     :initform nil
                     :documentation "Opt-in request body coding (:gzip/:deflate/:br/:zstd).")
   (decompress :initarg :decompress :accessor http-request-decompress :initform t)
   (force-binary :initarg :force-binary :accessor http-request-force-binary :initform t)
   (want-stream :initarg :want-stream :accessor http-request-want-stream :initform nil)
   (http-version :initarg :http-version :accessor http-request-http-version
                 :initform nil
                 :documentation
                 "Override client preference: :auto | :http/1.1 | :http/2 | NIL (inherit).")
   (raise-for-status :initarg :raise-for-status :accessor http-request-raise-for-status
                     :initform nil)
   (token :initarg :token :accessor http-request-token :initform nil
          :documentation "An event-protocol cancel token, or NIL. Canceling it aborts
        the request: connect, write or read stop, the connection is not pooled,
        and the request fails with the token's reason. Only a backend with
        BACKEND-SUPPORTS-CANCEL-TOKEN-P takes one.")
   (trace-context :initarg :trace-context :accessor http-request-trace-context
                  :initform :client
                  :documentation "As HTTP-CLIENT-TRACE-CONTEXT; :CLIENT: the client's.")
   (trace-baggage :initarg :trace-baggage :accessor http-request-trace-baggage
                  :initform :client
                  :documentation "As HTTP-CLIENT-TRACE-BAGGAGE; :CLIENT: the client's.")
   (extras :initarg :extras :accessor http-request-extras :initform nil
           :documentation "Plist of backend-specific overrides.")
   (exchange :initform nil :accessor %request-exchange
             :documentation "Internal: the open telemetry exchange, or :OFF.")
   (trace-headers :initform nil :accessor %request-trace-headers
                  :documentation "Internal: the trace headers the last SEND added.")))

(defun http-request-p (x) (typep x 'http-request))

(defun make-http-request (&rest args &key &allow-other-keys)
  (apply #'make-instance 'http-request args))

(defclass http-response ()
  ((status :initarg :status :reader response-status)
   (headers :initarg :headers :reader response-headers
            :documentation "EQUAL hash-table, lowercase string keys (dexador shape).")
   (body :initarg :body :reader response-body
         :documentation "Octets, string, stream, or http-file when wrapped.")
   (url :initarg :url :reader response-url :initform nil)
   (http-version :initarg :http-version :reader response-http-version :initform nil
                 :documentation
                 "Negotiated version keyword :http/1.1 | :http/2 (or legacy string).
                  Use NORMALIZE-HTTP-VERSION to coerce.")
   (cookies :initarg :cookies :reader response-cookies :initform nil
            :documentation "cl-cookie:cookie list set by this response (Set-Cookie).")
   (history :initarg :history :reader response-history :initform nil
            :documentation "Prior HTTP-RESPONSE objects in a redirect chain.")
   (request :initarg :request :reader response-request :initform nil)
   (elapsed :initarg :elapsed :accessor response-elapsed :initform nil
            :documentation
            "Wall seconds for the transfer (requests r.elapsed / httpx).
             Filled by cl-stack-http send hooks; backends may set earlier.")
   (bytes-downloaded :initarg :bytes-downloaded :accessor response-bytes-downloaded
                     :initform 0
                     :documentation
                     "Decoded body octets observed (httpx num_bytes_downloaded).
                      Eager bodies: full size after send. Streams: updated as
                      chunks are read (e.g. map-response-bytes).")
   (trailers :initarg :trailers :accessor response-trailers :initform nil
             :documentation
             "EQUAL hash-table of HTTP trailers (lowercase keys), or NIL.
              H2: set when END_STREAM arrives (after the last DATA). For
              :want-stream, readable once the body stream is at EOF.")))

(defun response-as-http-file (response &key filename content-type)
  "Wrap RESPONSE body as an HTTP-FILE (stream when :want-stream was used).

   FILENAME defaults to Content-Disposition (RFC 6266 §4.3 / RFC 8187)."
  (make-http-file (or (response-body response)
                      (make-array 0 :element-type '(unsigned-byte 8)))
                  :filename (or filename
                                (content-disposition-filename
                                 (response-header response "content-disposition")))
                  :content-type (or content-type
                                    (response-header response "content-type")
                                    "application/octet-stream")
                  :content-length
                  (let ((cl (response-header response "content-length")))
                    (when cl (ignore-errors (parse-integer cl :junk-allowed t))))))

(defun http-response-p (x) (typep x 'http-response))

(defun response-header (response name)
  "Lookup header NAME (string or keyword) in RESPONSE."
  (let* ((key (string-downcase (string name)))
         (ht (response-headers response)))
    (gethash key ht)))

(defvar *http-backend* nil
  "Current HTTP-BACKEND. Required for facade one-shots.")

(defvar *http-client* nil
  "Optional default HTTP-CLIENT for facade one-shots.")

(defmacro with-http-backend ((backend) &body body)
  `(let ((*http-backend* ,backend))
     ,@body))

(defmacro with-http-client ((client) &body body)
  `(let ((*http-client* ,client))
     ,@body))

;;; Printing: requests and clients show method / URL only. Headers and :auth
;;; can hold credentials, so they never appear in a printed object (backtrace
;;; frames, condition reports). Inspect them with REDACT-HEADERS.

(defmethod print-object ((r http-request) stream)
  (print-unreadable-object (r stream :type t :identity t)
    (format stream "~A ~A"
            (http-request-method r)
            (if (slot-boundp r 'url) (http-request-url r) "<no url>"))))

(defmethod print-object ((c http-client) stream)
  (print-unreadable-object (c stream :type t :identity t)
    (format stream "~@[~A~]" (http-client-base-url c))))
