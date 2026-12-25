(in-package #:http-protocol/tests)

;;; Request-head checks (#95): no backend sends a request that a CR, LF or
;;; NUL, a non-token method or header name, or a space in the target can
;;; split.

(defun %head-check-error (method target headers &rest keys)
  (handler-case (progn (apply #'check-request-head method target headers keys) :none)
    (http-protocol-error (c) c)))

(deftest http-token-p-rfc-9110
  (ok (http-token-p "GET"))
  (ok (http-token-p "x-request-id"))
  (ok (http-token-p "!#$%&'*+-.^_`|~09azAZ"))
  (dolist (bad (list "" "a b" "a:b" "a(b" "a\"b" (format nil "a~Cb" #\Tab)
                     (format nil "caf~C" (code-char 233))))
    (ok (not (http-token-p bad)) (prin1-to-string bad)))
  (ok (not (http-token-p :get)))
  (ok (not (http-token-p nil))))

(deftest valid-header-value-p-cr-lf-nul
  (ok (valid-header-value-p "text/plain; q=0.5"))
  (ok (valid-header-value-p (format nil "a~Cb" #\Tab)))
  (ok (valid-header-value-p ""))
  (ok (valid-header-value-p 42))
  (ok (valid-header-value-p nil))
  (dolist (char (list #\Return #\Linefeed (code-char 0)))
    (ok (not (valid-header-value-p (format nil "a~Cb" char)))
        (format nil "char ~D" (char-code char))))
  ;; A SECRET is checked on its revealed value.
  (ok (not (valid-header-value-p (make-secret (format nil "t~C~CX: y" #\Return #\Linefeed)))))
  (ok (valid-header-value-p (make-secret "Bearer t"))))

(deftest check-request-head-accepts
  (ok (eq t (check-request-head :get "http://h/a?b=c#f"
                                '(("x-a" . "1") (:content-type . "text/plain")
                                  ("x-n" . 5) ("x-removed" . nil)))))
  (ok (eq t (check-request-head "PROPFIND" "/dav" '())))
  (ok (eq t (check-request-head :get "/" (list (cons "authorization"
                                                      (make-secret "Bearer t")))))))

(deftest check-request-head-refuses
  (dolist (case (list (list "GET /evil HTTP/1.1" "/" '())
                      (list "" "/" '())
                      (list :get "/a b" '())
                      (list :get (format nil "/a~Cb" (code-char 127)) '())
                      (list :get (format nil "/a~C~Cb" #\Return #\Linefeed) '())
                      (list :get "/" '(("x-a: b" . "v")))
                      (list :get "/" '(("" . "v")))
                      (list :get "/" (list (cons "x-a" (format nil "v~C~CX-B: w"
                                                               #\Return #\Linefeed))))
                      (list :get "/" (list (cons "x-a" (format nil "v~Cw" (code-char 0)))))))
    (ok (typep (apply #'%head-check-error case) 'http-protocol-error)
        (prin1-to-string case))))

(deftest check-request-head-report-hides-value
  (let ((c (%head-check-error :get "/" (list (cons "authorization"
                                                  (format nil "Bearer s3cr3t~C~Cx: y"
                                                          #\Return #\Linefeed))))))
    (ok (typep c 'http-protocol-error))
    (ok (search "authorization" (princ-to-string c)))
    (ok (null (search "s3cr3t" (princ-to-string c))))))

(deftest check-request-head-pseudo-headers
  ;; HTTP/2 pseudo-header names (":authority") are not tokens; only
  ;; PSEUDO-HEADERS-P lets them through. Their values are still checked.
  (ok (typep (%head-check-error :get "/" '((":authority" . "h"))) 'http-protocol-error))
  (ok (eq t (check-request-head :get "/" '((":authority" . "h") ("x-a" . "1"))
                                :pseudo-headers-p t)))
  (ok (typep (%head-check-error :get "/" (list (cons ":path" (format nil "/~C" #\Linefeed)))
                                :pseudo-headers-p t)
             'http-protocol-error)))

(deftest make-http-request-refuses-bad-head
  ;; A bad method or header fails when the request is made.
  (ok (signals (make-http-request :url "http://h/" :method "GET /x HTTP/1.1")
               'http-protocol-error))
  (ok (signals (make-http-request :url "http://h/"
                                  :headers (list (cons "x-a" (format nil "a~C~Cb"
                                                                     #\Return #\Linefeed))))
               'http-protocol-error))
  (ok (signals (make-http-request :url "http://h/" :headers '(("bad name" . "v")))
               'http-protocol-error)))

(deftest send-refuses-bad-head-for-every-backend
  ;; SEND's :before checks the final URL and the merged client and request
  ;; headers, before the backend sees the request.
  (let* ((backend (make-instance '%form-probe-backend))
         (client (make-http-client backend :headers (list (cons "x-c" (format nil "a~Cb" #\Linefeed))))))
    (ok (signals (send backend client (make-http-request :url "http://h/"))
                 'http-protocol-error))
    (ok (null (%probe-url backend))))
  (let* ((backend (make-instance '%form-probe-backend))
         (client (make-http-client backend)))
    (ok (signals (send backend client (make-http-request :url "http://h/a b"))
                 'http-protocol-error))
    (ok (null (%probe-url backend)))
    ;; A header set after construction is caught too.
    (let ((req (make-http-request :url "http://h/")))
      (setf (http-request-headers req) (list (cons "x-a" (format nil "a~Cb" (code-char 0)))))
      (ok (signals (send backend client req) 'http-protocol-error)))
    (ok (null (%probe-url backend)))
    ;; A good request still goes through.
    (send backend (make-http-client backend :headers '(("x-c" . "ok")))
          (make-http-request :url "http://h/ok"))
    (ok (string= "http://h/ok" (%probe-url backend)))))

(deftest send-async-refuses-bad-head
  (let ((backend (make-instance 'mock-async-backend)))
    (ok (signals (send-async backend (make-http-client backend)
                             (make-http-request :url "http://h/a b")
                             :callback (lambda (r) r))
                 'http-protocol-error))))
