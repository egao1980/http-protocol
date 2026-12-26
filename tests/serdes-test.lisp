(in-package #:http-protocol/tests)

(deftest encode-data-text
  (multiple-value-bind (wire ct clen)
      (encode-http-data "hi" :text nil)
    (ok (equalp (coerce-to-octets "hi") wire))
    (ok (search "text/plain" ct))
    (ok (= 2 clen))))

(deftest encode-data-auto-string
  (multiple-value-bind (wire ct clen)
      (encode-http-data "x" :auto nil)
    (declare (ignore clen))
    (ok (equalp (coerce-to-octets "x") wire))
    (ok (search "text/plain" ct))))

(deftest prepare-body-typed-data
  (let ((req (make-http-request :url "http://x" :data "payload" :data-type :text)))
    (multiple-value-bind (wire extra clen)
        (prepare-request-body req)
      (ok (equalp (coerce-to-octets "payload") wire))
      (ok (search "text/plain"
                  (cdr (assoc "content-type" extra :test #'string-equal))))
      (ok (= 7 clen)))))

(deftest prepare-body-rejects-content-and-data
  (ok (signals
          (prepare-request-body
           (make-http-request :url "http://x" :content "a" :data "b"))
          'http-protocol-error)))

(deftest decode-urlencoded-response-data
  (let* ((ht (make-hash-table :test #'equal))
         (_ (setf (gethash "content-type" ht)
                  "application/x-www-form-urlencoded"))
         (res (make-instance 'http-response
                             :status 200
                             :headers ht
                             :body (coerce-to-octets "a=1&b=x+y"))))
    (declare (ignore _))
    (let ((data (response-data res)))
      (ok (equal "1" (cdr (assoc "a" data :test #'string=))))
      (ok (equal "x y" (cdr (assoc "b" data :test #'string=)))))))

(defun %text-of (content-type body &optional (type :auto))
  (let ((headers (make-hash-table :test #'equal)))
    (setf (gethash "content-type" headers) content-type)
    (response-data (make-instance 'http-response
                                  :status 200 :body body :headers headers)
                   type)))

(deftest text-response-data-uses-the-charset
  ;; #129
  (flet ((octets (&rest octets)
           (coerce octets '(vector (unsigned-byte 8)))))
    (let ((cafe (format nil "caf~C" (code-char 233)))
          (latin1 (octets 99 97 102 233))
          (utf-8 (octets 99 97 102 #xc3 #xa9)))
      (ok (equal cafe (%text-of "text/plain; charset=iso-8859-1" latin1)))
      (ok (equal cafe (%text-of "Text/Plain;Charset=\"ISO-8859-1\"" latin1 :text)))
      (dolist (content-type '("text/plain; charset=utf-8"
                              "text/plain; charset=\"utf-8\""
                              "text/plain"
                              ;; unknown or unreadable: UTF-8
                              "text/plain; charset=x-nope"
                              "text/plain; charset="
                              "text/plain; charset"))
        (ok (equal cafe (%text-of content-type utf-8 :text)) content-type))
      (ok (equal cafe (%text-of nil utf-8 :text)))
      ;; a string is text already
      (ok (equal cafe (%text-of "text/plain; charset=iso-8859-1" cafe)))
      ;; never replaced in silence
      (ok (signals (%text-of "text/plain; charset=x-nope" latin1)
                   'encoding-protocol:encoding-transcode-error)))))

(deftest response-data-closes-a-streamed-body
  (dolist (type '(:text :octets))
    (let ((body (make-octet-input-stream
                 (encoding-protocol:encode-to-octets "wörk" :encoding :utf-8))))
      (ok (= (if (eq type :text) 4 5)
             (length (%text-of "application/json" body type))))
      (ng (open-stream-p body) "closed after it was read"))))

(deftest response-data-keeps-positional-type-and-keywords
  (let ((res (make-instance 'http-response
                            :status 200
                            :headers (make-hash-table :test #'equal)
                            :body (coerce-to-octets "a=1"))))
    (ok (equalp (coerce-to-octets "a=1") (response-data res :octets)))
    (let ((data (response-data res :auto
                               :content-type "application/x-www-form-urlencoded"
                               :headers (make-hash-table :test #'equal))))
      (ok (equal "1" (cdr (assoc "a" data :test #'string=)))))))

(deftest with-data-deserializer-json
  (let* ((ht (make-hash-table :test #'equal))
         (_ (setf (gethash "content-type" ht) "application/json"))
         (res (make-instance 'http-response
                             :status 200
                             :headers ht
                             :body (coerce-to-octets "{\"ok\":true}")))
         (seen nil))
    (declare (ignore _))
    (with-data-deserializer (:json (lambda (octets)
                                     (setf seen octets)
                                     :parsed))
      (ok (eq :parsed (response-data res :json))))
    (ok (equalp (coerce-to-octets "{\"ok\":true}") seen))
    (ok (signals (response-data res :json) 'unsupported-operation))))

(deftest with-data-serializer-json
  (with-data-serializer (:json (lambda (data)
                                 (declare (ignore data))
                                 "{\"n\":1}"))
    (multiple-value-bind (wire ct clen)
        (encode-http-data '(:n 1) :json nil)
      (ok (equalp (coerce-to-octets "{\"n\":1}") wire))
      (ok (string-equal "application/json" ct))
      (ok (= clen (length wire)))))
  (ok (signals (encode-http-data '(:n 1) :json nil) 'unsupported-operation)))

(deftest with-data-codec-roundtrip
  (with-data-codec (:json
                    :encoder (lambda (d) (format nil "~A" d))
                    :decoder (lambda (o) (babel:octets-to-string o)))
    (multiple-value-bind (wire ct clen)
        (encode-http-data 'hello :json nil)
      (declare (ignore ct clen))
      (ok (string= "HELLO" (string-upcase
                            (decode-http-data wire :json "application/json")))))))

(deftest data-codec-evaluates-type-once
  (let ((calls 0))
    (with-data-codec ((progn (incf calls) :example)
                      :encoder #'identity :decoder #'identity)
      (ok (= calls 1)))))

(deftest registered-data-codec-known-type
  (unwind-protect
       (progn
         (http-protocol:register-data-codec :cbor :encoder #'identity :decoder #'identity)
         (ok (eq :cbor (infer-decode-data-type "application/cbor")))
         (ok (eq :cbor (infer-encode-data-type nil "application/cbor")))
         (ok (signals (http-protocol:register-data-codec :cbor :decoder 42) 'type-error))
         (ok (eq :cbor (infer-decode-data-type "application/cbor"))))
    (http-protocol:unregister-data-codec :cbor))
  (ok (eq :octets (infer-decode-data-type "application/cbor"))))

(deftest registered-data-codec-roundtrip
  (let ((media "application/x-stack-test")
        (alias "Application/X-Stack-Alias; version=1")
        (bytes (make-array 2 :element-type '(unsigned-byte 8) :initial-contents '(10 20))))
    (unwind-protect
         (progn
           (ok (eq :stack-test
                   (http-protocol:register-data-codec
                    :stack-test :encoder #'identity :decoder #'reverse
                    :media-types (list media "application/x-stack-alias"))))
           (ok (eq :stack-test (infer-encode-data-type bytes alias)))
           (ok (eq :stack-test (infer-decode-data-type media)))
           (multiple-value-bind (wire content-type length)
               (encode-http-data bytes :stack-test nil)
             (ok (equalp bytes wire))
             (ok (equal media content-type))
             (ok (= 2 length))
             (ok (equalp #(20 10) (decode-http-data wire :auto alias))))
           (with-data-codec (:stack-test :encoder #'reverse :decoder #'identity)
             (ok (equalp #(20 10) (encode-http-data bytes :auto media)))
             (ok (equalp bytes (decode-http-data bytes :auto media))))
           (ok (equalp #(20 10) (decode-http-data bytes :auto media)))
           (http-protocol:register-data-codec :stack-test :decoder #'identity
                                              :media-types (list media))
           (ok (eq :octets (infer-decode-data-type alias)))
           (ok (eq :stack-test (infer-decode-data-type media)))
           (ok (eq :octets (infer-encode-data-type bytes media)))
           (ok (equalp bytes (decode-http-data bytes :auto media)))
           (ok (signals (encode-http-data bytes :stack-test nil)
                        'http-protocol:unsupported-operation))
           (ok (http-protocol:unregister-data-codec :stack-test))
           (ok (not (http-protocol:unregister-data-codec :stack-test)))
           (ok (eq :octets (infer-decode-data-type media))))
      (http-protocol:unregister-data-codec :stack-test))))

(deftest with-data-deserializer-custom-type
  (with-data-deserializer (:csv (lambda (o)
                                  (babel:octets-to-string o)))
    (ok (string= "a,b"
                 (decode-http-data (coerce-to-octets "a,b") :csv nil)))))

(deftest infer-keeps-octets-without-codec
  (ok (eq :octets (infer-decode-data-type "application/cbor")))
  (ok (eq :octets (infer-decode-data-type "application/msgpack")))
  (ok (eq :octets (infer-decode-data-type "avro/binary"))))

(deftest infer-uses-registered-payload-codec
  (with-data-codec (:cbor
                    :encoder (lambda (d) d)
                    :decoder (lambda (o) o))
    (ok (eq :cbor (infer-decode-data-type "application/cbor")))
    (ok (eq :cbor (infer-encode-data-type #(1 2) "application/cbor"))))
  (ok (eq :octets (infer-decode-data-type "application/cbor"))))
