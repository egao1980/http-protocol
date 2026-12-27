(in-package #:http-protocol)

;;; One span and two log lines per request (#122): SEND and SEND-ASYNC run the
;;; backend's method inside an exchange.
;;;
;;; Never recorded: headers, userinfo, the path, the query string and the text
;;; of a condition (it may quote the URL).

(defvar *http-telemetry* t
  "NIL: requests sent in this dynamic extent leave no span and no log line.
   For an exporter that sends its data over http-protocol.")

(defstruct (%exchange (:constructor %make-exchange (request backend span nested-p)))
  "One SEND or SEND-ASYNC. SPAN is NIL when nothing records spans. NESTED-P: an
   attempt inside another exchange of the same request."
  request backend span nested-p
  (start (get-internal-real-time))
  (started-p nil)
  (done-p nil))

(defun %condition-name (condition)
  (let ((type (type-of condition)))
    (string-downcase (if (symbolp type) type (princ-to-string type)))))

(defun %request-address (request)
  "→ scheme, host and port of REQUEST's URL, NIL where unknown."
  (let ((uri (ignore-errors (quri:uri (http-request-url request)))))
    (if uri
        (values (quri:uri-scheme uri) (quri:uri-host uri) (quri:uri-port uri))
        (values nil nil nil))))

(defun %log-exchange (level message exchange &rest fields)
  (when (stack-log:level-enabled-p level)
    (let ((request (%exchange-request exchange)))
      (multiple-value-bind (scheme host port) (%request-address request)
        (apply (ecase level
                 (:debug #'stack-log:log-debug)
                 (:warn #'stack-log:log-warn))
               message
               :method (string-upcase (http-request-method request))
               :scheme scheme :host host :port port
               fields)))))

(defun %start-exchange (exchange)
  "The URL is final. Once per EXCHANGE."
  (unless (shiftf (%exchange-started-p exchange) t)
    (let ((span (%exchange-span exchange)))
      (when span
        (multiple-value-bind (scheme host port)
            (%request-address (%exchange-request exchange))
          (loop for (key value) on (list "url.scheme" scheme
                                         "server.address" host
                                         "server.port" port)
                  by #'cddr
                when value
                  do (stack-telemetry:set-span-attribute
                      (%exchange-backend exchange) span key value)))))
    (%log-exchange :debug "http request" exchange)))

(defun %open-exchange (request)
  "→ a new exchange, or NIL when *HTTP-TELEMETRY* is off. An exchange already open
   on REQUEST is its parent, also when the backend runs SEND-ASYNC on another
   thread for its SEND: REQUEST carries it there, special bindings do not."
  (let ((outer (%request-exchange request)))
    (unless (or (eq outer :off) (not *http-telemetry*))
      (let* ((backend (if outer
                          (%exchange-backend outer)
                          stack-telemetry:*telemetry-backend*))
             (method (string-upcase (http-request-method request)))
             (exchange
               (%make-exchange
                request backend
                (unless (typep backend '(or null stack-telemetry:noop-telemetry-backend))
                  (stack-telemetry:start-span
                   backend method
                   :kind :client
                   :parent (and outer (%exchange-span outer))
                   :attributes (list "http.request.method" method)))
                (and outer t))))
        (when outer (%start-exchange exchange))
        exchange))))

(defun %note-request-start (request)
  "Called when the :BEFORE methods have made REQUEST's URL final."
  (let ((exchange (%request-exchange request)))
    (when (%exchange-p exchange)
      (%start-exchange exchange))))

;;; Trace context to the server (#135): only where the caller allows it.

(defparameter +trace-header-names+ '("traceparent" "tracestate" "baggage")
  "The headers :TRACE-CONTEXT adds. A backend drops them on a redirect to another
origin.")

(defgeneric backend-drops-trace-context-p (backend)
  (:documentation
   "T when BACKEND leaves the headers of +TRACE-HEADER-NAMES+ out of a redirect to
    another origin, as it does with Authorization. With any other backend a request
    that carries them must not follow redirects.")
  (:method ((backend t)) nil))

(defun %trace-option (client request request-reader client-reader)
  (let ((value (funcall request-reader request)))
    (if (eq value :client)
        (and client (funcall client-reader client))
        value)))

(defun %trace-context-wanted-p (client request)
  "May REQUEST, whose URL is final, carry its trace context?"
  (let ((hosts (%trace-option client request
                              #'http-request-trace-context #'http-client-trace-context)))
    (unless (or (member hosts '(nil t))
                (and (listp hosts) (every #'stringp hosts)))
      (error 'http-error
             :message (format nil "trace-context is T, NIL or a list of host names, not ~S"
                              hosts)))
    (or (eq hosts t)
        (and hosts
             (let ((host (nth-value 1 (%request-address request))))
               (and host (member host hosts :test #'string-equal) t))))))

(defun %drop-old-trace-headers (request)
  "Take out what an earlier SEND of the same REQUEST added."
  (let ((old (shiftf (%request-trace-headers request) nil)))
    (when old
      (setf (http-request-headers request)
            (remove-if (lambda (entry) (member entry old :test #'equal))
                       (http-request-headers request))))))

(defun %apply-trace-context (backend client request)
  "Give REQUEST the W3C headers of its span where :TRACE-CONTEXT allows, else none.
   Called by the SEND / SEND-ASYNC :BEFORE methods. A header the caller wrote stays
   as it is."
  (%drop-old-trace-headers request)
  (when (%trace-context-wanted-p client request)
    (unless (or (backend-drops-trace-context-p backend)
                (eql 0 (or (http-request-max-redirects request)
                           (and client (http-client-max-redirects client)))))
      (error 'unsupported-operation
             :operation :trace-context
             :message (format nil "backend ~A would send the trace context on to the target of a redirect; use :max-redirects 0"
                              (backend-name backend))))
    (let* ((exchange (%request-exchange request))
           (named (mapcar #'car (merge-headers (and client (http-client-headers client))
                                               (http-request-headers request)
                                               :keep-removed t)))
           (new (remove-if (lambda (header) (member (car header) named :test #'string-equal))
                           (stack-telemetry:inject-trace-context
                            :span (or (and (%exchange-p exchange) (%exchange-span exchange))
                                      stack-telemetry:*current-span*)
                            :baggage (%trace-option client request
                                                    #'http-request-trace-baggage
                                                    #'http-client-trace-baggage)))))
      (setf (%request-trace-headers request) new
            (http-request-headers request) (append (http-request-headers request) new)))))

(defun %note-retry (request attempt response condition)
  "ATTEMPT at REQUEST ended with RESPONSE or CONDITION; another one follows."
  (let ((exchange (%request-exchange request))
        (reason (if response
                    (princ-to-string (response-status response))
                    (%condition-name condition))))
    (when (%exchange-p exchange)
      (when (%exchange-span exchange)
        (stack-telemetry:add-span-event
         (%exchange-backend exchange) (%exchange-span exchange) "http.retry"
         :attributes (list "attempt" attempt "error.type" reason)))
      (%log-exchange :debug "http retry" exchange :attempt attempt :error reason))))

(defun %end-exchange (exchange response failure)
  "End EXCHANGE, once, with RESPONSE or with FAILURE: a condition, or NIL when the
   request was unwound without one."
  (unless (shiftf (%exchange-done-p exchange) t)
    (let* ((status (cond (response (response-status response))
                         ((typep failure 'http-status-error)
                          (http-status-error-status failure))))
           (error-type (cond ((and response (< status 400)) nil)
                             (response (princ-to-string status))
                             (failure (%condition-name failure))
                             (t "aborted"))))
      (when (%exchange-span exchange)
        (stack-telemetry:end-span
         (%exchange-backend exchange) (%exchange-span exchange)
         :status (if error-type :error :ok)
         :attributes (append (and status (list "http.response.status_code" status))
                             (and error-type (list "error.type" error-type)))))
      ;; the outer exchange warns; an attempt that fails may be retried
      (apply #'%log-exchange
             (if (or response (%exchange-nested-p exchange)) :debug :warn)
             (if response "http response" "http request failed")
             exchange
             :duration-ms (round (* 1000 (- (get-internal-real-time)
                                            (%exchange-start exchange)))
                                 internal-time-units-per-second)
             (append (and status (list :status status))
                     (and (not response) (list :error error-type)))))))

(defun %call-in-exchange (request exchange function on-return)
  "Call FUNCTION with EXCHANGE (NIL: telemetry is off) open on REQUEST. ON-RETURN
   gets its first value. A non-local exit ends EXCHANGE as failed."
  (let ((outer (%request-exchange request))
        (failure nil)
        (returned nil))
    ;; An inner exchange stays off REQUEST: on another thread it could put OUTER
    ;; back after the outer SEND has returned.
    (unless outer
      (setf (%request-exchange request) (or exchange :off)))
    (unwind-protect
         ;; The last error seen is the one that unwinds: after one that is handled
         ;; further in comes another, or a return.
         (handler-bind ((error (lambda (c) (setf failure c))))
           (let ((values (multiple-value-list (funcall function))))
             (setf returned t)
             (funcall on-return (first values))
             (values-list values)))
      (unless outer
        (setf (%request-exchange request) nil))
      (when (and exchange (not returned))
        (%end-exchange exchange nil failure)))))
