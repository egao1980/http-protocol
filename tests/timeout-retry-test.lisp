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

;;; CALL-WITH-RETRY (#120): scripted attempts, recorded pauses.

(defun %scripted-response (status &key retry-after (body ""))
  (let ((headers (make-hash-table :test #'equal)))
    (when retry-after
      (setf (gethash "retry-after" headers) retry-after))
    (make-instance 'http-response :status status :headers headers :body body)))

(defun %retried (steps &rest request-args)
  "Run STEPS (a response to return or a condition to signal, one per attempt)
   under CALL-WITH-RETRY. → (outcome attempts pauses), the outcome being the
   response's status, or the condition signalled."
  (let* ((request (apply #'make-http-request :url "http://x/" request-args))
         (client (make-http-client (make-instance 'http-backend :name "x")))
         (attempts 0)
         (pauses '())
         (outcome (handler-case
                      (response-status
                       (call-with-retry request client
                                        (lambda ()
                                          (incf attempts)
                                          (let ((step (pop steps)))
                                            (if (typep step 'condition)
                                                (error step)
                                                step)))
                                        :sleep (lambda (s) (push s pauses))))
                    (http-error (c) c))))
    (list outcome attempts (nreverse pauses))))

(deftest call-with-retry-statuses
  (flet ((r (status &rest args) (apply #'%scripted-response status args)))
    (ok (equal '(200 1 ()) (%retried (list (r 200)) :retry 3)))
    (ok (equal '(200 2 (0.5d0)) (%retried (list (r 503) (r 200)) :retry 3)))
    (ok (equal '(200 3 (0.5d0 1d0)) (%retried (list (r 503) (r 502) (r 200)) :retry 3)))
    (ok (equal '(200 2 (7d0))
               (%retried (list (r 429 :retry-after "7") (r 200)) :retry 3)))
    ;; tries used up: the last response
    (ok (equal '(503 3 (0.5d0 1d0)) (%retried (list (r 500) (r 500) (r 503)) :retry 2)))
    ;; not asked for, not a retryable status, not an idempotent method
    (ok (equal '(503 1 ()) (%retried (list (r 503)))))
    (ok (equal '(404 1 ()) (%retried (list (r 404)) :retry 3)))
    (ok (equal '(503 1 ()) (%retried (list (r 503)) :retry 3 :method :post)))))

(deftest call-with-retry-conditions
  (let ((timeout (make-condition 'http-timeout-error :message "t"))
        (refused (make-condition 'http-connection-error :message "c"))
        (protocol (make-condition 'http-protocol-error :message "p")))
    (ok (equal '(200 3 (0.5d0 1d0))
               (%retried (list timeout refused (%scripted-response 200)) :retry 3)))
    ;; refused or used up: the same condition
    (ok (equal (list timeout 1 '()) (%retried (list timeout) :retry 3 :method :post)))
    (ok (equal (list protocol 1 '()) (%retried (list protocol) :retry 3)))
    (ok (equal (list refused 2 '(0.5d0)) (%retried (list timeout refused) :retry 1)))))

(deftest call-with-retry-refused-condition-keeps-its-restarts
  (let ((request (make-http-request :url "http://x/" :method :post :retry 3))
        (response (%scripted-response 200)))
    (ok (eq response
            (handler-bind ((http-timeout-error
                             (lambda (c) (declare (ignore c)) (use-value response))))
              (call-with-retry request nil
                               (lambda ()
                                 (restart-case (error 'http-timeout-error)
                                   (use-value (v) v)))))))))

(deftest call-with-retry-passes-further-values
  (let ((response (%scripted-response 200)))
    (ok (equal (list response :failed)
               (multiple-value-list
                (call-with-retry (make-http-request :url "http://x/") nil
                                 (lambda () (values response :failed))))))))

(deftest call-with-retry-closes-a-streamed-body-before-the-pause
  (let* ((body (make-octet-input-stream (coerce-to-octets "busy")))
         (steps (list (%scripted-response 503 :body body) (%scripted-response 200)))
         (open-at-pause :none))
    (call-with-retry (make-http-request :url "http://x/" :retry 1) nil
                     (lambda () (pop steps))
                     :sleep (lambda (s)
                              (declare (ignore s))
                              (setf open-at-pause (open-stream-p body))))
    (ok (null open-at-pause))))

(deftest call-with-retry-sends-a-stream-body-once
  ;; the first attempt read it: a second one would send what is left
  (flet ((attempts (&rest request-args)
           (second (apply #'%retried (list (%scripted-response 503) (%scripted-response 200))
                          :method :put :retry 3 request-args)))
         (in () (make-octet-input-stream (coerce-to-octets "abc"))))
    (ok (= 2 (attempts :content "abc")))
    (ok (= 2 (attempts :files (list (cons "f" (make-http-file "abc" :filename "f"))))))
    (ok (= 1 (attempts :content (in))))
    (ok (= 1 (attempts :content (make-http-file (in)))))
    (ok (= 1 (attempts :files (list (cons "f" (make-http-file (in) :filename "f"))))))))
