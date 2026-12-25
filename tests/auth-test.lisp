(in-package #:http-protocol/tests)

(deftest auth-basic-header
  (ok (string= "Basic dXNlcjpwYXNz"
               (authorization-header-value '(:basic "user" "pass")))))

(deftest auth-bearer-header
  (ok (string= "Bearer tok-123"
               (authorization-header-value '(:bearer "tok-123")))))

(deftest auth-digest-unsupported
  (ok (signals (authorization-header-value '(:digest "u" "p"))
               'unsupported-operation)))

(deftest range-header
  (ok (string= "bytes=0-1023" (range-header-value '(0 1023))))
  (ok (string= "bytes=100-" (range-header-value '(100))))
  (ok (string= "bytes=0-1" (range-header-value "bytes=0-1"))))

(deftest inject-auth-range
  (let ((h (inject-auth-range-headers nil
                                      :auth '(:bearer "x")
                                      :range '(0 9))))
    (ok (string= "Bearer x"
                 (cdr (assoc "authorization" h :test #'string-equal))))
    (ok (string= "bytes=0-9"
                 (cdr (assoc "range" h :test #'string-equal)))))
  ;; Existing Authorization wins
  (let ((h (inject-auth-range-headers
            '(("authorization" . "keep"))
            :auth '(:bearer "x"))))
    (ok (string= "keep"
                 (cdr (assoc "authorization" h :test #'string-equal))))))

(deftest effective-auth-prefers-request
  (let* ((backend (make-instance 'mock-backend))
         (client (make-http-client backend :auth '(:bearer "client")))
         (req (make-http-request :url "http://x" :auth '(:bearer "req"))))
    (ok (equal '(:bearer "req") (effective-auth client req)))
    (ok (equal '(:bearer "client")
               (effective-auth client (make-http-request :url "http://x"))))))

;;; URL userinfo (#55): http://user:pw@host/ sends Basic auth, as requests,
;;; httpx and curl do; the userinfo never reaches the backend.

(deftest url-userinfo-becomes-basic-auth
  (let* ((backend (make-instance '%form-probe-backend))
         (client (make-http-client backend))
         (req (make-http-request :url "http://user:pw@127.0.0.1:8080/userinfo?a=1")))
    (send backend client req)
    (ok (string= "http://127.0.0.1:8080/userinfo?a=1" (%probe-url backend)))
    (ok (equal '(:basic "user" "pw") (http-request-auth req)))
    (ok (string= "Basic dXNlcjpwdw=="
                 (authorization-header-value (effective-auth client req))))))

(deftest url-userinfo-explicit-auth-wins
  ;; A request or client :auth wins; the userinfo is still dropped from the URL.
  (let* ((backend (make-instance '%form-probe-backend))
         (client (make-http-client backend))
         (req (make-http-request :url "http://user:pw@h/x" :auth '(:bearer "t"))))
    (send backend client req)
    (ok (string= "http://h/x" (%probe-url backend)))
    (ok (equal '(:bearer "t") (http-request-auth req))))
  (let* ((backend (make-instance '%form-probe-backend))
         (client (make-http-client backend :auth '(:basic "c" "cp")))
         (req (make-http-request :url "http://user:pw@h/x")))
    (send backend client req)
    (ok (string= "http://h/x" (%probe-url backend)))
    (ok (null (http-request-auth req)))
    (ok (equal '(:basic "c" "cp") (effective-auth client req)))))

(deftest url-userinfo-forms
  (flet ((auth-of (url)
           (let ((req (make-http-request :url url)))
             (list (apply-url-userinfo! nil req) (http-request-auth req)))))
    ;; Percent-decoded parts.
    (ok (equal '("http://h/" (:basic "us@er" "p:w"))
               (auth-of "http://us%40er:p%3Aw@h/")))
    ;; No password: an empty one (httpx).
    (ok (equal '("http://h/" (:basic "user" "")) (auth-of "http://user@h/")))
    (ok (equal '("http://h/" (:basic "" "pw")) (auth-of "http://:pw@h/")))
    ;; No userinfo: URL and auth untouched.
    (ok (equal '("http://h/p" nil) (auth-of "http://h/p")))
    (ok (equal '("/relative" nil) (auth-of "/relative")))))

(deftest url-userinfo-on-send-async
  (let* ((backend (make-instance 'mock-async-backend))
         (client (make-http-client backend))
         (req (make-http-request :url "http://user:pw@h/a")))
    (send-async backend client req :callback (lambda (r) r))
    (ok (string= "http://h/a" (http-request-url req)))
    (ok (equal '(:basic "user" "pw") (http-request-auth req)))))
