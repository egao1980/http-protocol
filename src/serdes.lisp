(in-package #:http-protocol)

;;; Typed request/response :data (de)serialization.
;;; FORM-DATA = HTML form (urlencoded / multipart); :DATA = application payload.

(defvar *data-serializers* nil
  "Alist (type . fn). FN: (data) → string|octets. Dynamic; see WITH-DATA-SERIALIZER.")

(defvar *data-deserializers* nil
  "Alist (type . fn). FN: (octets) → value. Dynamic; see WITH-DATA-DESERIALIZER.")

(defvar *json-encoder* nil
  "Fallback encoder for :json when no codec supplies this direction.
   (fn data) → string|octets.")

(defvar *json-decoder* nil
  "Fallback decoder for :json when no codec supplies this direction.
   (fn octets|string) → value.")

(defun %media-type (content-type)
  "Lowercase type/subtype without parameters, or NIL."
  (when (and content-type (plusp (length content-type)))
    (let* ((s (string-downcase (string-trim '(#\Space #\Tab) content-type)))
           (semi (position #\; s)))
      (if semi (string-trim '(#\Space #\Tab) (subseq s 0 semi)) s))))

;;; Publish complete entries together. Readers never mutate a published
;;; list or hold the lock while calling a codec.
(defstruct data-codec type encoder decoder aliases content-type)

(defvar *data-codecs* nil)
(defvar *data-codec-lock* (stack-concurrency:make-lock :name "HTTP data codecs"))

;; :AUTO binds one snapshot across inference and generic redispatch.
;; NIL is a valid snapshot of the empty registry.
(defvar *data-codec-view* :live)

(defun %data-codec-snapshot ()
  (if (eq *data-codec-view* :live)
      (stack-concurrency:with-lock (*data-codec-lock*) *data-codecs*)
      *data-codec-view*))

(defun %replace-data-codec (type entry)
  (stack-concurrency:with-lock (*data-codec-lock*)
    (let ((old (find type *data-codecs* :key #'data-codec-type)))
      (when (or old entry)
        (let ((rest (remove old *data-codecs*)))
          (setf *data-codecs* (if entry (cons entry rest) rest)))
        (if entry type t)))))

(defun %codec-media-types-p (names)
  (and (listp names)
       (handler-case (list-length names) (type-error () nil))
       (every (lambda (name)
                (and (stringp name)
                     (not (find #\Return name))
                     (not (find #\Newline name))
                     (handler-case (mime-protocol:parse-media-type name)
                       (mime-protocol:mime-parse-error () nil))))
              names)))

(defun register-data-codec (type &key encoder decoder media-types)
  "Replace the persistent codec for keyword TYPE. Return TYPE.
ENCODER maps data to a string or octets. DECODER accepts octets.
Supply at least one function. The first media type is the outgoing default.
For shared names, the newest codec supporting the requested direction wins."
  (unless (keywordp type)
    (error 'type-error :datum type :expected-type 'keyword))
  (unless (or encoder decoder)
    (error 'type-error :datum nil :expected-type 'function))
  (dolist (fn (list encoder decoder))
    (unless (or (null fn) (functionp fn))
      (error 'type-error :datum fn :expected-type '(or null function))))
  (unless (%codec-media-types-p media-types)
    (error 'type-error :datum media-types :expected-type '(satisfies %codec-media-types-p)))
  (%replace-data-codec
   type (make-data-codec :type type :encoder encoder :decoder decoder
                         :aliases (mapcar #'%media-type media-types)
                         :content-type (copy-seq (first media-types)))))

(defun unregister-data-codec (type)
  "Remove the persistent codec for keyword TYPE. Return true if it existed."
  (unless (keywordp type)
    (error 'type-error :datum type :expected-type 'keyword))
  (%replace-data-codec type nil))

(defun %find-data-codec (type)
  (find type (%data-codec-snapshot) :key #'data-codec-type))

(defun lookup-data-serializer (type &optional (codec (%find-data-codec type)))
  (or (cdr (assoc type *data-serializers* :test #'equal))
      (and codec (data-codec-encoder codec))
      (when (eq type :json) *json-encoder*)))

(defun lookup-data-deserializer (type &optional (codec (%find-data-codec type)))
  (or (cdr (assoc type *data-deserializers* :test #'equal))
      (and codec (data-codec-decoder codec))
      (when (eq type :json) *json-decoder*)))

(defmacro with-data-serializer ((type function) &body body)
  "Bind FUNCTION as the serializer for TYPE around BODY.
   Example: (with-data-serializer (:json #'my-encode) (http:post url :data obj :data-type :json))"
  `(let ((*data-serializers*
          (acons ,type ,function *data-serializers*)))
     ,@body))

(defmacro with-data-deserializer ((type function) &body body)
  "Bind FUNCTION as the deserializer for TYPE around BODY.
   Example:
     (with-data-deserializer (:json #'my-parse)
       (response-data (http:get url) :json))"
  `(let ((*data-deserializers*
          (acons ,type ,function *data-deserializers*)))
     ,@body))

(defmacro with-data-codec ((type &key encoder decoder) &body body)
  "Bind both serializer and deserializer for TYPE.
   (with-data-codec (:json :encoder #'enc :decoder #'dec) …)"
  (let ((format-var (gensym "TYPE"))
        (forms body))
    (when encoder
      (setf forms `((with-data-serializer (,format-var ,encoder) ,@forms))))
    (when decoder
      (setf forms `((with-data-deserializer (,format-var ,decoder) ,@forms))))
    `(let ((,format-var ,type))
       (declare (ignorable ,format-var))
       ,@forms)))

(defun %body-as-octets (body)
  (cond
    ((null body) #())
    ((typep body '(vector (unsigned-byte 8))) body)
    ((stringp body) (encoding-protocol:encode-to-octets body :encoding :utf-8))
    ((streamp body)
     ;; Read whole, nothing is left in it: close it, or its connection stays out.
     (unwind-protect (slurp-octets body)
       (close body)))
    ((http-file-p body) (%body-as-octets (http-file-content body)))
    (t (error 'http-protocol-error
              :message (format nil "cannot decode body of type ~S" (type-of body))))))

(defun %body-as-string (body)
  (encoding-protocol:decode-octets (%body-as-octets body) :encoding :utf-8))

(defun %content-type-charset (content-type)
  "The charset parameter of CONTENT-TYPE, or NIL when missing or unreadable."
  (when content-type
    (handler-case (mime-protocol:media-type-parameter
                   (mime-protocol:parse-media-type content-type) "charset")
      (mime-protocol:mime-error () nil))))

(defun %encoded-to-octets (encoded)
  (etypecase encoded
    (string (encoding-protocol:encode-to-octets encoded :encoding :utf-8))
    ((vector (unsigned-byte 8)) encoded)))

(defun %well-known-payload-format (mt)
  (cond
    ((equal mt "application/cbor") :cbor)
    ((or (equal mt "application/msgpack") (equal mt "application/x-msgpack"))
     :messagepack)
    ((or (equal mt "application/avro") (equal mt "avro/binary")) :avro)
    ((equal mt "message/rfc822") :mime)
    ((or (equal mt "multipart/form-data") (equal mt "multipart/mixed"))
     :multipart)
    ((or (equal mt "application/yaml") (equal mt "text/yaml")
         (equal mt "application/x-yaml"))
     :yaml)
    (t nil)))

(defun %inferred-payload-type (mt lookup)
  "Infer a built-in type or a format supported in LOOKUP's direction."
  (when mt
    (let ((*data-codec-view* (%data-codec-snapshot)))
      (flet ((supported (type &optional (codec (%find-data-codec type)))
               (and type (not (eq type :auto)) (funcall lookup type codec) type)))
        (cond
          ((or (equal mt "application/json") (equal mt "text/json")) :json)
          ((equal mt "application/x-www-form-urlencoded") :urlencoded)
          ((loop for codec in *data-codec-view*
                 thereis (and (member mt (data-codec-aliases codec) :test #'equal)
                              (supported (data-codec-type codec) codec))))
          ((supported (serdes-protocol:find-format-for-media-type mt)))
          ((supported (%well-known-payload-format mt)))
          ((or (eql (mismatch mt "text/") 5)
               (equal mt "application/xml")
               (equal mt "application/javascript"))
           :text))))))

(defun infer-encode-data-type (data content-type)
  "Pick a :data-type keyword from DATA and/or Content-Type."
  (or (%inferred-payload-type (%media-type content-type) #'lookup-data-serializer)
      (cond
        ((typep data '(vector (unsigned-byte 8))) :octets)
        ((stringp data) :text)
        ((hash-table-p data) :json)
        ((and (listp data) (every #'consp data)) :urlencoded)
        ((or (listp data) (vectorp data)) :json)
        (t :octets))))

(defun infer-decode-data-type (content-type)
  (or (%inferred-payload-type (%media-type content-type) #'lookup-data-deserializer)
      :octets))

(defgeneric encode-http-data (data type content-type)
  (:documentation
   "Serialize DATA as TYPE for an HTTP request body.

    TYPE — keyword (:auto :text :octets :urlencoded :json …) or media-type string.
    CONTENT-TYPE — request Content-Type header, or NIL (encoder may supply one).

    Returns (values wire content-type content-length).
    Extension types: REGISTER-DATA-CODEC or WITH-DATA-SERIALIZER / *DATA-SERIALIZERS*."))

(defgeneric decode-http-data (body type content-type &key headers)
  (:documentation
   "Deserialize response BODY as TYPE.

    TYPE — keyword (:auto :text :octets :urlencoded :json …) or media-type string.
    CONTENT-TYPE — response Content-Type (may be NIL).
    :TEXT decodes with the charset of CONTENT-TYPE; UTF-8 when it has none or
    names one that is not known.
    Extension types: REGISTER-DATA-CODEC or WITH-DATA-DESERIALIZER / *DATA-DESERIALIZERS*."))

(defmethod encode-http-data (data (type (eql :auto)) content-type)
  (let ((*data-codec-view* (%data-codec-snapshot)))
    (encode-http-data data (infer-encode-data-type data content-type) content-type)))

(defmethod encode-http-data ((data string) (type (eql :text)) content-type)
  (let* ((octets (encoding-protocol:encode-to-octets data :encoding :utf-8))
         (ct (or content-type "text/plain; charset=utf-8")))
    (values octets ct (length octets))))

(defmethod encode-http-data (data (type (eql :octets)) content-type)
  (let* ((octets (etypecase data
                   (null #())
                   ((vector (unsigned-byte 8)) data)
                   (string (encoding-protocol:encode-to-octets data :encoding :utf-8))
                   (stream (slurp-octets data))))
         (ct (or content-type "application/octet-stream")))
    (values octets ct (length octets))))

(defmethod encode-http-data ((data list) (type (eql :urlencoded)) content-type)
  (let* ((octets (encode-urlencoded data))
         (ct (or content-type "application/x-www-form-urlencoded")))
    (values octets ct (length octets))))

(defun %encode-via-registry (data type content-type default-ct)
  (let* ((codec (%find-data-codec type))
         (fn (lookup-data-serializer type codec))
         (*data-codec-view* :live))
    (unless fn
      (error 'unsupported-operation
             :operation (list :encode type)
             :message
             (format nil "no serializer for ~S — use REGISTER-DATA-CODEC or WITH-DATA-SERIALIZER"
                     type)))
    (let* ((octets (%encoded-to-octets (funcall fn data)))
           (ct (or content-type
                   (and codec (copy-seq (or (data-codec-content-type codec)
                                            (serdes-protocol:format-media-type type))))
                   default-ct)))
      (values octets ct (length octets)))))

(defmethod encode-http-data (data (type (eql :json)) content-type)
  (%encode-via-registry data :json content-type "application/json"))

(defmethod encode-http-data (data (type symbol) content-type)
  "Extension / registered types (not covered by more specific eql methods)."
  (%encode-via-registry data type content-type "application/octet-stream"))

(defmethod encode-http-data (data (type string) content-type)
  (encode-http-data data :auto (or content-type type)))

(defmethod decode-http-data (body (type (eql :auto)) content-type &key headers)
  (let ((*data-codec-view* (%data-codec-snapshot)))
    (decode-http-data body (infer-decode-data-type content-type) content-type :headers headers)))

(defmethod decode-http-data (body (type (eql :octets)) content-type &key headers)
  (declare (ignore content-type headers))
  (%body-as-octets body))

(defmethod decode-http-data (body (type (eql :text)) content-type &key headers)
  (declare (ignore headers))
  (if (stringp body)
      body
      (let ((octets (%body-as-octets body)))
        (handler-case
            (encoding-protocol:decode-octets
             octets :encoding (or (%content-type-charset content-type) :utf-8))
          (encoding-protocol:encoding-unknown-encoding ()
            (encoding-protocol:decode-octets octets :encoding :utf-8))))))

(defmethod decode-http-data (body (type (eql :urlencoded)) content-type &key headers)
  (declare (ignore content-type headers))
  (quri:url-decode-params (%body-as-string body) :lenient t))

(defun %decode-via-registry (body type)
  (let ((fn (lookup-data-deserializer type))
        (*data-codec-view* :live))
    (unless fn
      (error 'unsupported-operation
             :operation (list :decode type)
             :message
             (format nil "no deserializer for ~S — use REGISTER-DATA-CODEC or WITH-DATA-DESERIALIZER"
                     type)))
    (funcall fn (%body-as-octets body))))

(defmethod decode-http-data (body (type (eql :json)) content-type &key headers)
  (declare (ignore content-type headers))
  (%decode-via-registry body :json))

(defmethod decode-http-data (body (type symbol) content-type &key headers)
  (declare (ignore content-type headers))
  (%decode-via-registry body type))

(defmethod decode-http-data (body (type string) content-type &key headers)
  (decode-http-data body :auto (or content-type type) :headers headers))

(defun request-header-content-type (request)
  (cdr (assoc "content-type" (http-request-headers request) :test #'string-equal)))

(defun response-data (response &optional (type :auto) &rest keys)
  "Deserialize RESPONSE body via DECODE-HTTP-DATA.
   TYPE defaults to :auto (from Content-Type). KEYS are keyword arguments
   :CONTENT-TYPE and :HEADERS. A streamed body is read to its end and closed."
  (check-type response http-response)
  (destructuring-bind (&key content-type headers) keys
    (decode-http-data (response-body response)
                      type
                      (or content-type (response-header response "content-type"))
                      :headers (or headers (response-headers response)))))
