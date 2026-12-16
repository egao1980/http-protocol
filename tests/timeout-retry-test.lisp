(in-package #:http-protocol/tests)

(deftest coerce-timeout-shapes
  (let ((t1 (coerce-timeout 5)))
    (ok (http-timeout-p t1))
    (ok (= 5.0d0 (timeout-total t1))))
  (let ((t2 (coerce-timeout '(:connect 1 :read 2 :total 3))))
    (ok (= 1 (timeout-connect t2)))
    (ok (= 2 (timeout-read t2)))
    (ok (= 3 (timeout-total t2))))
  (ok (= 30.0d0 (timeout-total-seconds (coerce-timeout nil)))))

(deftest effective-timeout-request-wins
  (let* ((client (make-instance 'http-client
                                :backend (make-instance 'http-backend)
                                :timeout 9))
         (req (make-http-request :url "http://x" :timeout '(:total 2 :connect 1))))
    (let ((t* (effective-timeout req client)))
      (ok (= 2 (timeout-total t*)))
      (ok (= 1 (timeout-connect-seconds t*))))))

(deftest coerce-retry-and-policy
  (ok (zerop (retry-total (coerce-retry nil))))
  (ok (= 3 (retry-total (coerce-retry 3))))
  (let ((r (make-http-retry :total 2 :backoff-factor 1 :backoff-max 10)))
    (ok (retry-should-retry-p r 1 :get :condition
                              (make-condition 'http-connection-error :message "x")))
    (ok (not (retry-should-retry-p r 3 :get :condition
                                   (make-condition 'http-connection-error :message "x"))))
    (ok (not (retry-should-retry-p r 1 :post :condition
                                   (make-condition 'http-connection-error :message "x"))))
    (ok (retry-should-retry-p r 1 :get :status 503))
    (ok (= 1.0d0 (retry-delay-seconds r 1)))
    (ok (= 2.0d0 (retry-delay-seconds r 2)))))

(defun retry-after-delay (value &key (respect t) (now "Sun, 06 Nov 1994 08:48:37 GMT"))
  (let* ((retry (make-http-retry :backoff-factor 0.5 :respect-retry-after respect))
         (headers (make-hash-table :test #'equal))
         (response (make-instance 'http-response :status 503 :headers headers :body #())))
    (setf (gethash "retry-after" headers) value)
    (datetime-protocol:with-fixed-clock
        ((datetime-protocol:parse-http-date now))
      (retry-delay-seconds retry 1 :response response))))

(deftest-parametrize retry-after-header
    ((value expected)
     ("7" 7d0)
     (" 0007 " 7d0)
     ("0" 0d0)
     ("Sun, 06 Nov 1994 08:49:37 GMT" 60d0)
     ("Sun, 06 Nov 1994 08:48:37 GMT" 0d0)
     ("Sun, 06 Nov 1994 08:47:37 GMT" 0d0)
     ("Sunday, 06-Nov-94 08:49:37 GMT" 60d0)
     ("Sun Nov  6 08:49:37 1994" 60d0)
     ("Sunday, 06-Nov-44 08:48:37 GMT" 1577923200d0)
     ;; One second past the 50-year boundary means 1944, not 2044.
     ("Monday, 06-Nov-44 08:48:38 GMT" 0d0)
     ("" 0.5d0)
     ("7s" 0.5d0)
     ("7.5" 0.5d0)
     ("-7" 0.5d0)
     ("+7" 0.5d0)
     ("7, 8" 0.5d0)
     ("later" 0.5d0)
     ("Thu Nov 1  08:49:37 1994" 0.5d0)
     ("Sun, 06 Nov 1994 08:49:37" 0.5d0)
     ("Sun, 06 Nov 1994 08:49:37 UTC" 0.5d0)
     ("Sun, 06 Nov 1994 08:49:37 GMT junk" 0.5d0)
     ("Sun, 31 Feb 1994 08:49:37 GMT" 0.5d0))
  (ok (eql expected (retry-after-delay value))))

(deftest retry-after-policy
  (ok (eql 7d0 (retry-after-delay (format nil "~C7~C" #\Tab #\Tab))))
  (ok (eql 0.5d0 (retry-after-delay (make-string 500 :initial-element #\9))))
  (ok (eql 0.5d0 (retry-after-delay "7" :respect nil)))
  (ok (eql 0.5d0 (retry-after-delay "Sun, 06 Nov 1994 08:49:37 GMT" :respect nil))))

(deftest retry-after-on-leap-day
  (ok (eql 60d0 (retry-after-delay "Friday, 01-Mar-24 00:00:00 GMT"
                                   :now "Thu, 29 Feb 2024 23:59:00 GMT"))))

(deftest incomplete-response-is-a-retried-read-failure
  "http-backend-async#64: a response cut off by EOF is HTTP-INCOMPLETE-RESPONSE,
   both a connection error (retried) and the protocol error it used to be."
  (let ((c (make-condition 'http-incomplete-response :octets 12)))
    (ok (typep c 'http-connection-error))
    (ok (typep c 'http-protocol-error))
    (ok (eql 12 (http-incomplete-response-octets c)))
    (ok (search "incomplete HTTP response after 12 response octets"
                (princ-to-string c))))
  (ok (string= "incomplete HTTP response"
               (princ-to-string (make-condition 'http-incomplete-response))))
  (let ((c (make-condition 'http-incomplete-response :octets 0))
        (r (make-http-retry :total 3 :read 1 :connect 3)))
    (ok (retry-should-retry-p r 1 :get :condition c))
    (ok (not (retry-should-retry-p r 2 :get :condition c))
        "counted on the READ budget, not CONNECT")
    (ok (not (retry-should-retry-p r 1 :post :condition c))
        "a POST is not resent")
    (ok (not (retry-should-retry-p (coerce-retry nil) 1 :get :condition c)))))
