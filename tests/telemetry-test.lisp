(in-package #:http-protocol/tests)

;;; Spans and log lines of SEND and SEND-ASYNC (#122).

(defclass %traced-backend (http-backend)
  ((answers :initarg :answers :accessor %answers
            :documentation "Per attempt: a status, or the type of the condition.")
   (over-async-p :initarg :over-async-p :initform nil :reader %over-async-p
                 :documentation "SEND awaits SEND-ASYNC on another thread.")))

(defun %answer (backend request)
  "→ a response or a condition."
  (let ((answer (pop (%answers backend))))
    (if (integerp answer)
        (make-instance 'http-response :status answer :request request :body #()
                                      :headers (make-hash-table :test 'equal))
        (make-condition answer :message "GET https://bob:pw@example.com/p?key=s3cret"))))

(defmethod send-async ((backend %traced-backend) client request
                       &key callback error-callback)
  (declare (ignore client))
  (let ((answer (%answer backend request)))
    (funcall (if (typep answer 'http-response) callback error-callback) answer)
    :handle))

(defmethod send ((backend %traced-backend) client request &key)
  (call-with-retry
   request client
   (lambda ()
     (let ((answer nil))
       (if (%over-async-p backend)
           (bordeaux-threads:join-thread
            (bordeaux-threads:make-thread
             (lambda ()
               (flet ((take (x) (setf answer x)))
                 (send-async backend client request
                             :callback #'take :error-callback #'take)))))
           (setf answer (%answer backend request)))
       (if (typep answer 'http-response) answer (error answer))))))

(defun %traced (function answers &key over-async-p (telemetry t) (retry 0))
  "FUNCTION is SEND or SEND-ASYNC. → the recorded spans, oldest first, and the
   log text."
  (let* ((backend (make-instance '%traced-backend :answers answers
                                                  :over-async-p over-async-p))
         (client (make-http-client backend :base-url "https://example.com:8443"))
         (request (make-http-request
                   :url "/private/path" :params '(("key" . "s3cret"))
                   :headers '(("authorization" . "Bearer s3cret"))
                   :retry (make-http-retry :total retry :backoff-factor 0)))
         (recorder (stack-telemetry:make-recording-telemetry-backend))
         (log (with-output-to-string (out)
                (let ((stack-telemetry:*telemetry-backend* recorder)
                      (stack-log:*log-backend* (stack-log:make-stream-log-backend
                                                :stream out))
                      (stack-log:*log-level* :debug)
                      (*http-telemetry* telemetry))
                  (handler-case
                      (if (eq function 'send-async)
                          (send-async backend client request
                                      :callback #'identity :error-callback #'identity)
                          (send backend client request))
                    (http-error ()))))))
    (values (sort (copy-list (stack-telemetry:recorded-spans recorder)) #'<
                  :key #'stack-telemetry:telemetry-span-start-internal)
            log)))

(defun %span-attribute (span key)
  (loop for (k v) on (stack-telemetry:telemetry-span-attributes span) by #'cddr
        when (string-equal k key) return v))

;;; Trace context to the server (#135)

(defclass %dropping-backend (%traced-backend) ())

(defmethod backend-drops-trace-context-p ((backend %dropping-backend)) t)

(defun %sent-trace-headers (function request-keys client-keys
                            &key (backend '%dropping-backend) (sends 1))
  "The trace headers of the last of SENDS sends of one request, and its span."
  (let* ((backend (make-instance backend :answers (make-list sends :initial-element 200)))
         (client (apply #'make-http-client backend client-keys))
         (request (apply #'make-http-request :url "https://api.example.com/x" request-keys))
         (recorder (stack-telemetry:make-recording-telemetry-backend)))
    (let ((stack-telemetry:*telemetry-backend* recorder))
      (stack-telemetry:with-telemetry-attributes ("tenant" "7" "user" "ann")
        (loop repeat sends
              do (if (eq function 'send-async)
                     (send-async backend client request :callback #'identity)
                     (send backend client request)))))
    (values (remove-if-not (lambda (header)
                             (member (car header) +trace-header-names+ :test #'string-equal))
                           (http-request-headers request))
            (first (sort (copy-list (stack-telemetry:recorded-spans recorder)) #'>
                         :key #'stack-telemetry:telemetry-span-start-internal)))))

(deftest-parametrize trace-context-only-where-allowed
    ((request client sent-p)
     ('() '() nil)
     ('() '(:trace-context t) t)
     ('(:trace-context t) '() t)
     ('(:trace-context nil) '(:trace-context t) nil)
     ('() '(:trace-context ("API.example.com")) t)
     ('() '(:trace-context ("example.com")) nil)
     ('() '(:trace-baggage ("tenant")) nil))
  (dolist (function '(send send-async))
    (multiple-value-bind (headers span) (%sent-trace-headers function request client)
      (ok (equal (and sent-p
                      (list (cons "traceparent"
                                  (format nil "00-~A-~A-01"
                                          (stack-telemetry:telemetry-span-trace-id span)
                                          (stack-telemetry:telemetry-span-id span)))))
                 headers)
          (format nil "~A: ~S" function headers)))))

(deftest-parametrize trace-baggage-only-by-name
    ((request client baggage)
     ('() '(:trace-context t) nil)
     ('() '(:trace-context t :trace-baggage ("tenant")) "tenant=7")
     ('(:trace-baggage nil) '(:trace-context t :trace-baggage ("tenant")) nil)
     ('(:trace-baggage ("user")) '(:trace-context t :trace-baggage ("tenant")) "user=ann"))
  (ok (equal baggage (cdr (assoc "baggage" (%sent-trace-headers 'send request client)
                                 :test #'equal)))))

(deftest trace-context-keeps-the-callers-header
  (ok (equal '(("Traceparent" . "mine"))
             (%sent-trace-headers 'send '(:headers (("Traceparent" . "mine")))
                                  '(:trace-context t)))))

(deftest a-request-sent-again-has-the-new-span
  (multiple-value-bind (headers span)
      (%sent-trace-headers 'send '() '(:trace-context t) :sends 2)
    (ok (= 1 (length headers)))
    (ok (search (stack-telemetry:telemetry-span-id span) (cdr (first headers))))))

(deftest trace-context-and-redirects
  ;; a backend that does not say it drops the headers may not follow redirects
  (ok (signals (%sent-trace-headers 'send '() '(:trace-context t) :backend '%traced-backend)
               'unsupported-operation))
  (ok (%sent-trace-headers 'send '(:max-redirects 0) '(:trace-context t)
                           :backend '%traced-backend))
  (ok (null (%sent-trace-headers 'send '() '() :backend '%traced-backend))))

(deftest trace-context-wrong-value
  (ok (signals (%sent-trace-headers 'send '(:trace-context "api.example.com") '())
               'http-error)))

(deftest trace-context-wrong-value
  (ok (signals (%sent-trace-headers 'send '(:trace-context "api.example.com") '())
               'http-error)))

(deftest-parametrize one-span-per-request ((function answer status code error-type)
                                           ('send 200 :ok 200 nil)
                                           ('send 404 :error 404 "404")
                                           ('send 'http-connection-error :error nil "http-connection-error")
                                           ('send-async 200 :ok 200 nil)
                                           ('send-async 404 :error 404 "404")
                                           ('send-async 'http-timeout-error :error nil "http-timeout-error"))
    (let* ((spans (%traced function (list answer)))
         (span (first spans)))
    (ok (= 1 (length spans)))
    (ok (stack-telemetry:telemetry-span-ended-p span))
    (ok (eq :client (stack-telemetry:telemetry-span-kind span)))
    (ok (equal "GET" (stack-telemetry:telemetry-span-name span)))
    (ok (eq status (stack-telemetry:telemetry-span-status span)))
    (ok (equal (list "GET" "https" "example.com" 8443 code error-type)
               (loop for key in '("http.request.method" "url.scheme" "server.address"
                                  "server.port" "http.response.status_code"
                                  "error.type")
                     collect (%span-attribute span key))))))

(deftest attempts-on-another-thread-are-children
  (let* ((spans (%traced 'send '(503 200) :over-async-p t :retry 1))
         (request (find nil spans :key #'stack-telemetry:telemetry-span-parent-id))
         (attempts (remove request spans)))
    (ok (= 3 (length spans)))
    (ok (eq :ok (stack-telemetry:telemetry-span-status request)))
    (ok (every (lambda (span)
                 (equal (stack-telemetry:telemetry-span-id request)
                        (stack-telemetry:telemetry-span-parent-id span)))
               attempts))
    (ok (equal '(200 503)
               (sort (mapcar (lambda (span)
                               (%span-attribute span "http.response.status_code"))
                             attempts)
                     #'<)))
    (ok (equal '("http.retry")
               (mapcar #'stack-telemetry:telemetry-event-name
                       (stack-telemetry:telemetry-span-events request))))))

(deftest send-span-belongs-to-the-callers-span
  (let ((recorder (stack-telemetry:make-recording-telemetry-backend))
        (backend (make-instance '%traced-backend :answers '(200)))
        (outer nil))
    (let ((stack-telemetry:*telemetry-backend* recorder))
      (stack-telemetry:with-span ("caller")
        (setf outer stack-telemetry:*current-span*)
        (send backend (make-http-client backend)
              (make-http-request :url "https://example.com/"))))
    (ok (find (stack-telemetry:telemetry-span-id outer)
              (stack-telemetry:recorded-spans recorder)
              :key #'stack-telemetry:telemetry-span-parent-id :test #'equal))))

(deftest http-telemetry-off
  (dolist (function '(send send-async))
    (multiple-value-bind (spans log)
        (%traced function '(http-connection-error) :telemetry nil)
      (ok (null spans))
      (ok (string= "" log))))
  (testing "also for the attempts on another thread"
    (multiple-value-bind (spans log)
        (%traced 'send '(503 200) :over-async-p t :retry 1 :telemetry nil)
      (ok (null spans))
      (ok (string= "" log)))))

(deftest log-lines-name-the-request-and-no-secret
  (dolist (answers '((200) (http-connection-error)))
    (multiple-value-bind (spans log) (%traced 'send answers)
      (ok (search "host=example.com" log))
      (ok (search (if (eql 200 (first answers))
                      "status=200"
                      "error=http-connection-error")
                  log))
      (dolist (secret '("s3cret" "private" "bob"))
        (ng (search secret log))
        (ng (search secret (prin1-to-string
                            (loop for span in spans
                                  append (stack-telemetry:telemetry-span-attributes span)
                                  append (stack-telemetry:telemetry-span-events span)))))))))

(deftest only-a-failed-request-warns
  (flet ((warnings (answers &rest options)
           (let ((log (nth-value 1 (apply #'%traced 'send answers options))))
             (loop with start = 0
                   for hit = (search "WARN" log :start2 start :test #'char-equal)
                   while hit do (setf start (1+ hit)) count t))))
    (ok (= 0 (warnings '(200))))
    (ok (= 0 (warnings '(http-connection-error 200) :retry 1 :over-async-p t)))
    (ok (= 1 (warnings '(http-connection-error) :over-async-p t)))))
