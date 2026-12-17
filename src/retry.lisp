(in-package #:http-protocol)

;;; Retry / backoff policy (urllib3 Retry shape). Protocol-level CLOS;
;;; backends consult RETRY-SHOULD-RETRY-P / RETRY-DELAY-SECONDS between attempts.

(defclass http-retry ()
  ((total :initarg :total :accessor retry-total :initform 3
          :documentation "Max retries after the first attempt (0 = no retry).")
   (connect :initarg :connect :accessor retry-connect :initform nil
            :documentation "Max connect-failure retries (NIL → TOTAL).")
   (read :initarg :read :accessor retry-read :initform nil
         :documentation "Max read/timeout retries (NIL → TOTAL).")
   (status :initarg :status :accessor retry-status
           :initform '(429 500 502 503 504)
           :documentation "Retry these response statuses (list) or NIL to disable.")
   (allowed-methods :initarg :allowed-methods :accessor retry-allowed-methods
                    :initform '(:head :get :put :delete :options :trace)
                    :documentation "Methods safe/idempotent enough to retry.")
   (backoff-factor :initarg :backoff-factor :accessor retry-backoff-factor
                   :initform 0.5
                   :documentation "{factor} * (2 ** (attempt - 1)) seconds.")
   (backoff-max :initarg :backoff-max :accessor retry-backoff-max :initform 120.0)
   (respect-retry-after :initarg :respect-retry-after
                        :accessor retry-respect-retry-after :initform t))
  (:documentation "Retry policy. NIL / 0 / integer coerce via COERCE-RETRY."))

(defun http-retry-p (x) (typep x 'http-retry))

(defun make-http-retry (&rest args &key &allow-other-keys)
  (apply #'make-instance 'http-retry args))

(defun coerce-retry (x)
  "NIL → no retries; integer N → TOTAL N; HTTP-RETRY → itself; T → defaults."
  (cond
    ((http-retry-p x) x)
    ((null x) (make-http-retry :total 0))
    ((eq x t) (make-http-retry))
    ((and (integerp x) (>= x 0)) (make-http-retry :total x))
    (t (error 'http-protocol-error
              :message (format nil "cannot coerce retry: ~S" x)))))

(defun effective-retry (request client)
  (coerce-retry (or (and request (http-request-retry request))
                    (and client (http-client-retry client))
                    0)))

(defun %normalize-method (method)
  (intern (string-upcase (string method)) :keyword))

(defun %retry-delay-digits (value)
  ;; RFC 9110 delay-seconds is 1*DIGIT. Bound the integer conversion to
  ;; values that can fit the double-float result, ignoring leading zeros.
  (when (and (plusp (length value))
             (every (lambda (c) (char<= #\0 c #\9)) value))
    (let ((start (position-if-not (lambda (c) (char= c #\0)) value)))
      (cond ((null start) 0)
            ((<= (- (length value) start) 309)
             (let ((n (parse-integer value :start start)))
               (and (<= n most-positive-double-float) n)))))))

(defun %retry-asctime-date (value)
  ;; "Sun Nov  6 08:49:37 1994" -> IMF-fixdate. A single digit day
  ;; has a space in place of the leading zero.
  (when (and (every (lambda (i) (char= #\Space (char value i))) '(3 7 10 19))
             (char/= #\0 (char value 8))
             (char<= #\0 (char value 9) #\9))
    (format nil "~A, ~A ~A ~A ~A GMT"
            (subseq value 0 3) (substitute #\0 #\Space (subseq value 8 10))
            (subseq value 4 7) (subseq value 20) (subseq value 11 19))))

(defun %retry-rfc850-date (value now)
  ;; "Sunday, 06-Nov-94 08:49:37 GMT" -> IMF-fixdate. RFC 9110 section
  ;; 5.6.7 puts the end of the two-digit year window 50 years from now.
  (let* ((split (- (length value) 24))
         (weekday (subseq value 0 split))
         (tail (subseq value split)))
    (when (and (member weekday '("Monday" "Tuesday" "Wednesday" "Thursday"
                                 "Friday" "Saturday" "Sunday") :test #'string=)
               (string= tail ", " :end1 2)
               (char= (char tail 4) #\-)
               (char= (char tail 8) #\-)
               (char<= #\0 (char tail 9) #\9)
               (char<= #\0 (char tail 10) #\9))
      (let* ((utc (datetime-protocol:instant-in-zone now datetime-protocol:+utc+))
             ;; Feb 29 has no counterpart 50 years later.
             (limit-date (datetime-protocol:date-add (datetime-protocol:zoned-moment-date utc)
                                                     :years 50 :overflow :clamp))
             (limit-year (datetime-protocol:date-year limit-date))
             (yy (parse-integer tail :start 9 :end 11))
             (year (- limit-year (mod (- limit-year yy) 100))))
        (flet ((expand (year)
                 (format nil "~A, ~A ~A ~4,'0D~A"
                         (subseq weekday 0 3) (subseq tail 2 4)
                         (subseq tail 5 8) year (subseq tail 11)))
               (past-limit-p ()
                 ;; Compare without the weekday: it names the final year,
                 ;; so it need not match this candidate.
                 (let ((month (position (subseq tail 5 8)
                                        '("Jan" "Feb" "Mar" "Apr" "May" "Jun"
                                          "Jul" "Aug" "Sep" "Oct" "Nov" "Dec")
                                        :test #'string=)))
                   (and month
                        (char<= #\0 (char tail 2) #\9)
                        (char<= #\0 (char tail 3) #\9)
                        (datetime-protocol:>
                         (datetime-protocol:make-moment
                          (datetime-protocol:make-date
                           year (1+ month) (parse-integer tail :start 2 :end 4))
                          (datetime-protocol:parse-iso-time (subseq tail 12 20)))
                         (datetime-protocol:make-moment
                          limit-date (datetime-protocol:zoned-moment-time utc)))))))
          (if (and (= year limit-year) (past-limit-p))
              (expand (- year 100))
              (expand year)))))))

(defun %retry-date-seconds (value)
  (let ((now (datetime-protocol:now)))
    (handler-case
        (let* ((imf (case (length value)
                      (29 value)
                      (24 (%retry-asctime-date value))
                      ((30 31 32 33) (%retry-rfc850-date value now))))
               (date (and imf (datetime-protocol:parse-http-date imf))))
          ;; The general date parser tolerates missing zones and trailing
          ;; text. Require the whole normalized field to round-trip.
          (when (and date (string= imf (datetime-protocol:print-http-date date)))
            (max 0 (/ (datetime-protocol:duration-total-nanos
                       (datetime-protocol:- date now))
                      1000000000))))
      (datetime-protocol:datetime-parse-error () nil))))

(defun %retry-after-seconds (response)
  (let ((raw (and response (response-header response :retry-after))))
    (when (stringp raw)
      (let ((value (string-trim '(#\Space #\Tab) raw)))
        (or (%retry-delay-digits value) (%retry-date-seconds value))))))

(defgeneric retry-should-retry-p (retry attempt method &key status condition response)
  (:documentation
   "True if another attempt should be made after ATTEMPT (1-based completed tries).")
  (:method ((retry http-retry) attempt method &key status condition response)
    (declare (ignore response))
    (let* ((method (%normalize-method method))
           (max-total (retry-total retry)))
      (cond
        ((zerop max-total) nil)
        ((>= (1- attempt) max-total) nil)
        ((not (member method (retry-allowed-methods retry) :test #'eq)) nil)
        (condition
         (typecase condition
           (http-timeout-error
            (< (1- attempt) (or (retry-read retry) max-total)))
           ;; The request went out and the response was cut off: a read
           ;; failure (urllib3 counts its ProtocolError the same way).
           (http-incomplete-response
            (< (1- attempt) (or (retry-read retry) max-total)))
           (http-connection-error
            (< (1- attempt) (or (retry-connect retry) max-total)))
           (http-tls-error
            (< (1- attempt) (or (retry-connect retry) max-total)))
           (t nil)))
        ((and status (retry-status retry)
              (member status (retry-status retry) :test #'eql))
         t)
        (t nil)))))

(defgeneric retry-delay-seconds (retry attempt &key response)
  (:documentation "Seconds to sleep before the next attempt (ATTEMPT is 1-based).")
  (:method ((retry http-retry) attempt &key response)
    (let* ((after (and (retry-respect-retry-after retry)
                       (%retry-after-seconds response)))
           (factor (retry-backoff-factor retry))
           (expo (max 0 (1- attempt)))
           (backoff (min (retry-backoff-max retry)
                         (* factor (expt 2 expo)))))
      (float (or after backoff) 1.0d0))))
