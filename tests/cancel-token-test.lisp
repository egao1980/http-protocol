(in-package #:http-protocol/tests)

;;; Cancel tokens (#73): a request carries an event-protocol cancel token
;;; to the backend; a backend that cannot honour one refuses the request
;;; rather than ignore the token.

(defclass %token-backend (mock-async-backend)
  ((seen :initform nil :accessor %seen-token))
  (:default-initargs :name "token"))

(defmethod backend-supports-cancel-token-p ((backend %token-backend)) t)

(defmethod send-async :before ((backend %token-backend) client request
                               &key callback error-callback)
  (declare (ignore client callback error-callback))
  (setf (%seen-token backend) (http-request-token request)))

(defmethod send ((backend %token-backend) client request &key)
  (declare (ignore client))
  (setf (%seen-token backend) (http-request-token request))
  (make-instance 'http-response :status 200 :headers (make-hash-table :test #'equal)
                                :body #()))

(deftest request-token-slot
  (let ((token (list :token)))
    (ok (eq token (http-request-token (make-http-request :url "http://h/" :token token)))))
  (ok (null (http-request-token (make-http-request :url "http://h/")))))

(deftest backend-supports-cancel-token-default
  (ok (not (backend-supports-cancel-token-p (make-instance '%form-probe-backend))))
  (ok (backend-supports-cancel-token-p (make-instance '%token-backend))))

(deftest token-refused-by-backend-without-support
  (let ((backend (make-instance '%form-probe-backend)))
    (ok (signals (send backend (make-http-client backend)
                       (make-http-request :url "http://h/" :token (list :token)))
                 'unsupported-operation))
    (ok (null (%probe-url backend)))
    ;; No token: as before.
    (send backend (make-http-client backend) (make-http-request :url "http://h/"))
    (ok (string= "http://h/" (%probe-url backend))))
  (let ((backend (make-instance 'mock-async-backend)))
    (ok (signals (send-async backend (make-http-client backend)
                             (make-http-request :url "http://h/" :token (list :token))
                             :callback (lambda (r) r))
                 'unsupported-operation))))

(deftest token-reaches-backend
  (let* ((backend (make-instance '%token-backend))
         (token (list :token)))
    (send backend (make-http-client backend)
          (make-http-request :url "http://h/" :token token))
    (ok (eq token (%seen-token backend))))
  ;; Through the facade too.
  (let* ((backend (make-instance '%token-backend))
         (token (list :token))
         (*http-backend* backend))
    (get-async "http://h/a" :token token)
    (ok (eq token (%seen-token backend)))))
