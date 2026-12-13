(in-package #:http-protocol/tests)

(defclass mock-backend (http-backend)
  ()
  (:default-initargs :name "mock"))

(defmethod send ((backend mock-backend) client request &key)
  (declare (ignore client))
  (make-instance 'http-response
                 :status 200
                 :headers (let ((ht (make-hash-table :test #'equal)))
                            (setf (gethash "content-type" ht) "text/plain")
                            ht)
                 :body (coerce-to-octets "ok")
                 :url (http-request-url request)
                 :request request))

(deftest facade-get
  (let ((*http-backend* (make-instance 'mock-backend)))
    (let ((res (get "https://example.com/x")))
      (ok (= 200 (response-status res)))
      (ok (equalp (coerce-to-octets "ok") (response-body res)))
      (ok (string= "text/plain" (response-header res :content-type))))))

(deftest response-trailers-slot
  (let* ((ht (make-hash-table :test #'equal))
         (res (make-instance 'http-response
                             :status 200
                             :headers (make-hash-table :test #'equal)
                             :body #()
                             :trailers ht)))
    (setf (gethash "grpc-status" ht) "0")
    (ok (eq ht (response-trailers res)))
    (ok (equal "0" (gethash "grpc-status" (response-trailers res))))
    (ok (null (response-trailers
               (make-instance 'http-response
                              :status 200
                              :headers (make-hash-table :test #'equal)
                              :body #()))))))

(deftest raise-for-status-opt-in
  (let ((res (make-instance 'http-response
                            :status 404
                            :headers (make-hash-table :test #'equal)
                            :body #())))
    (ok (signals (raise-for-status res) 'http-client-error))))

(defclass mock-async-backend (http-backend)
  ()
  (:default-initargs :name "mock-async"))

(defmethod send-async ((backend mock-async-backend) client request
                       &key callback error-callback)
  (declare (ignore client error-callback))
  (when callback
    (funcall callback
             (make-instance 'http-response
                            :status 200
                            :headers (make-hash-table :test #'equal)
                            :body (coerce-to-octets "async-ok")
                            :url (http-request-url request)
                            :request request)))
  :mock-handle)

(deftest facade-get-async
  (let ((*http-backend* (make-instance 'mock-async-backend))
        (seen nil))
    (blackbird:attach
     (get-async "https://example.com/a")
     (lambda (res) (setf seen res)))
    (ok (not (null seen)))
    (ok (= 200 (response-status seen)))
    (ok (equalp (coerce-to-octets "async-ok") (response-body seen)))))

(defclass client-capture-backend (mock-backend)
  ((seen-client :initform nil :accessor seen-client)))

(defmethod send :before ((backend client-capture-backend) client request &key)
  (declare (ignore request))
  (setf (seen-client backend) client))

(deftest facade-backend-from-client
  ;; #74: :client alone is enough; its backend is used.
  (let* ((*http-backend* nil)
         (*http-client* nil)
         (backend (make-instance 'client-capture-backend))
         (client (make-http-client backend))
         (res (get "https://example.com/c" :client client)))
    (ok (= 200 (response-status res)))
    (ok (eq client (seen-client backend)))))

(deftest facade-backend-from-bound-client
  (let* ((*http-backend* nil)
         (*http-client* (make-http-client (make-instance 'mock-backend)))
         (res (get "https://example.com/d")))
    (ok (= 200 (response-status res)))))

(deftest facade-backend-explicit-wins
  (let* ((*http-backend* nil)
         (*http-client* nil)
         (seen nil)
         (client (make-http-client (make-instance 'mock-async-backend))))
    (let ((res (get "https://example.com/e" :client client
                                            :backend (make-instance 'mock-backend))))
      (setf seen res))
    (ok (= 200 (response-status seen)))
    (ok (equalp (coerce-to-octets "ok") (response-body seen)))))

(deftest facade-async-backend-from-client
  (let* ((*http-backend* nil)
         (*http-client* nil)
         (client (make-http-client (make-instance 'mock-async-backend)))
         (seen nil))
    (blackbird:attach
     (get-async "https://example.com/f" :client client)
     (lambda (res) (setf seen res)))
    (ok (not (null seen)))
    (ok (equalp (coerce-to-octets "async-ok") (response-body seen)))))

(deftest facade-no-backend-signals
  (let ((*http-backend* nil)
        (*http-client* nil))
    (ok (signals (get "https://example.com/g") 'http-error))
    (ok (signals (get-async "https://example.com/g") 'http-error))))
