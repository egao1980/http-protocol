(in-package #:http-protocol/tests)

;;; CLOSE-HTTP-CLIENT (#71): one call closes a client of any backend.

(defclass %closing-backend (http-backend)
  ((closed :initform '() :accessor %closed-clients))
  (:default-initargs :name "closing"))

(defmethod backend-close-client ((backend %closing-backend) client)
  (push client (%closed-clients backend)))

(deftest close-http-client-default-is-a-no-op
  ;; A backend with nothing to release: closing returns the client, twice.
  (let ((client (make-http-client (make-instance '%form-probe-backend))))
    (ok (eq client (close-http-client client)))
    (ok (eq client (close-http-client client)))))

(deftest close-http-client-reaches-the-backend
  (let* ((backend (make-instance '%closing-backend))
         (client (make-http-client backend)))
    (ok (eq client (close-http-client client)))
    (ok (equal (list client) (%closed-clients backend)))))

(deftest with-client-closes-on-exit
  ;; http:with-client makes the client, so it closes it, also on a non-local exit.
  (let ((backend (make-instance '%closing-backend)))
    (let ((*http-backend* backend)
          (seen nil))
      (with-client (c)
        (setf seen c))
      (ok (equal (list seen) (%closed-clients backend)))
      (catch 'out
        (with-client (c)
          (setf seen c)
          (throw 'out nil)))
      (ok (eq seen (first (%closed-clients backend))))
      (ok (= 2 (length (%closed-clients backend)))))))
