(in-package #:http-protocol/tests)

;;; Default User-Agent (#54). Python reference: fixtures/user-agent-python.sexp,
;;; from fixtures/user-agent-python.py (requests).

(defun %ua-fixture ()
  (with-open-file (in (asdf:system-relative-pathname
                       "http-protocol" "tests/fixtures/user-agent-python.sexp"))
    (let ((*read-eval* nil)
          (*package* (find-package '#:http-protocol/tests)))
      (read in))))

(defun %ua-headers (ua)
  "Header alist for a fixture UA cell: :ABSENT → none, NIL → NIL value."
  (if (eq ua :absent) nil (list (cons "User-Agent" ua))))

(defun %ua-values (headers)
  (loop for (name . value) in headers
        when (string-equal (string name) "user-agent")
          collect value))

(defun %sent-request (client-ua request-ua)
  "The request SEND hands to the backend, for the fixture cells."
  (let* ((backend (make-instance 'mock-backend))
         (client (make-http-client backend :headers (%ua-headers client-ua))))
    (response-request
     (get "https://example.com/ua" :client client
                                   :headers (%ua-headers request-ua)))))

(deftest default-user-agent-shape
  (testing "name/version, the shape of python-requests/<version>"
    (ok (stringp *default-user-agent*))
    (ok (string= *default-user-agent*
                 (format nil "http-protocol/~A"
                         (asdf:component-version
                          (asdf:find-system "http-protocol")))))
    (ok (string= "python-requests/<version>"
                 (getf (%ua-fixture) :default-shape)))))

(deftest default-user-agent-python-parity
  (testing "protocol adds the default exactly where requests sends its own"
    (let ((agree 0)
          (cases (getf (%ua-fixture) :cases)))
      (loop for (name client-ua request-ua sent) in cases
            for req = (%sent-request client-ua request-ua)
            for added = (equal (list *default-user-agent*)
                               (%ua-values (http-request-headers req)))
            for want = (equal sent '(:default))
            do (ok (eq want added) (format nil "~(~A~)" name))
               (when (eq want added) (incf agree)))
      (ok (= 7 (length cases)))
      (ok (= agree (length cases))))))

(deftest default-user-agent-keeps-caller-headers
  (let ((req (%sent-request :absent "req/2")))
    (ok (equal '("req/2") (%ua-values (http-request-headers req)))))
  (let ((req (%sent-request "mine/1" :absent)))
    (ok (null (%ua-values (http-request-headers req)))))
  (let ((req (%sent-request :absent nil)))
    (ok (equal '(nil) (%ua-values (http-request-headers req))))))

(deftest default-user-agent-off
  (let ((*default-user-agent* nil))
    (ok (notany #'identity (%ua-values (http-request-headers
                                        (%sent-request :absent :absent))))))
  (let ((*default-user-agent* "app/9"))
    (ok (equal '("app/9") (%ua-values (http-request-headers
                                       (%sent-request :absent :absent)))))))

(defclass thread-hop-backend (mock-async-backend) ()
  (:documentation "SEND runs SEND-ASYNC on a new thread, as http-backend-async
   does on its I/O thread: the caller's dynamic bindings are not seen there."))

(defmethod send ((backend thread-hop-backend) client request &key)
  (let ((res nil))
    (stack-concurrency:join-thread
     (stack-concurrency:make-thread
      (lambda ()
        (send-async backend client request
                    :callback (lambda (r) (setf res r))))))
    res))

(deftest default-user-agent-off-across-threads
  (testing "#83: a NIL binding holds when the backend hops threads"
    (let* ((*default-user-agent* nil)
           (res (get "https://example.com/hop"
                     :backend (make-instance 'thread-hop-backend))))
      (ok (notany #'identity
                  (%ua-values (http-request-headers (response-request res))))))))

(deftest default-user-agent-async
  (let ((*http-backend* (make-instance 'mock-async-backend))
        (seen nil))
    (blackbird:attach (get-async "https://example.com/a")
                      (lambda (res) (setf seen res)))
    (ok (equal (list *default-user-agent*)
               (%ua-values (http-request-headers (response-request seen)))))))

(deftest default-user-agent-does-not-touch-caller-list
  (let* ((mine (list (cons "accept" "text/plain")))
         (copy (copy-alist mine))
         (req (response-request
               (get "https://example.com/x"
                    :backend (make-instance 'mock-backend)
                    :headers mine))))
    (ok (equal copy mine))
    (ok (equal (list *default-user-agent*)
               (%ua-values (http-request-headers req))))))
