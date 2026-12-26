(in-package #:http-protocol/tests)

(deftest make-client-default-cookie-jar
  (let* ((backend (make-instance 'http-backend :name "x"))
         (client (make-http-client backend)))
    (ok (typep (http-client-cookie-jar client) 'cl-cookie:cookie-jar))
    (ok (null (cl-cookie:cookie-jar-cookies (http-client-cookie-jar client))))))

(defun %cookie-client ()
  (make-http-client (make-instance 'http-backend :name "x")))

(defun %cookie-request (&optional cookies)
  (make-http-request :url "http://example.com/a" :cookies cookies))

;;; Request :cookies are for that exchange only (#125).
(deftest request-cookies-stay-out-of-the-client-jar
  (let* ((client (%cookie-client))
         (session (http-client-cookie-jar client))
         (jar (resolve-cookie-jar client (%cookie-request '(("sid" . "abc") ("x" . "1"))))))
    (ok (search "sid=abc" (cookie-header-value jar "http://example.com/a")))
    (ok (search "x=1" (cookie-header-value jar "http://example.com/a")))
    (ok (null (cl-cookie:cookie-jar-cookies session)))
    ;; the next request without :cookies
    (let ((next (resolve-cookie-jar client (%cookie-request))))
      (ok (eq next session))
      (ok (null (cookie-header-value next "http://example.com/a"))))))

(deftest request-cookies-go-with-the-client-cookies
  (let* ((client (%cookie-client))
         (session (http-client-cookie-jar client))
         (url "http://example.com/a"))
    (merge-response-cookies session url
                            '(("set-cookie" . "sid=old; Path=/")
                              ("set-cookie" . "keep=1; Path=/")))
    (merge-response-cookies session "http://other.org/"
                            '(("set-cookie" . "sid=other; Path=/")))
    (let ((jar (resolve-cookie-jar client (%cookie-request '(("sid" . "new"))))))
      ;; same name: the request's value wins, for its own host
      (ok (equal '("keep=1" "sid=new")
                 (sort (uiop:split-string (remove #\Space (cookie-header-value jar url))
                                          :separator ";")
                       #'string<)))
      (ok (equal "sid=other" (cookie-header-value jar "http://other.org/"))))
    (ok (search "sid=old" (cookie-header-value session url)))))

(deftest set-cookie-of-a-request-with-cookies-reaches-the-client-jar
  (let* ((client (%cookie-client))
         (session (http-client-cookie-jar client))
         (url "http://example.com/a")
         (jar (resolve-cookie-jar client (%cookie-request '(("sid" . "one"))))))
    (merge-response-cookies jar url '(("set-cookie" . "t=2; Path=/")))
    (ok (equal "t=2" (cookie-header-value session url)))
    ;; and goes out with a redirect of the same exchange
    (ok (search "t=2" (cookie-header-value jar url)))
    (ok (search "sid=one" (cookie-header-value jar url)))))

(deftest response-cookies-do-not-grow-with-later-responses
  (let* ((jar (http-client-cookie-jar (%cookie-client)))
         (first (merge-response-cookies jar "http://example.com/"
                                        '(("set-cookie" . "a=1")))))
    (merge-response-cookies jar "http://example.com/" '(("set-cookie" . "b=2")))
    (ok (= 1 (length first)))))

(deftest request-cookie-jar-is-used-as-it-is
  (let ((jar (cl-cookie:make-cookie-jar)))
    (ok (eq jar (resolve-cookie-jar (%cookie-client) (%cookie-request jar))))))

(deftest merge-set-cookie-into-jar
  (let ((jar (cl-cookie:make-cookie-jar))
        (ht (let ((h (make-hash-table :test #'equal)))
              (setf (gethash "set-cookie" h) "session=xyz; Path=/")
              h)))
    (let ((new (merge-response-cookies jar "http://example.com/" ht)))
      (ok (= 1 (length new)))
      (ok (string= "session" (cl-cookie:cookie-name (first new))))
      (ok (string= "xyz" (cl-cookie:cookie-value (first new))))
      (ok (search "session=xyz"
                  (cookie-header-value jar "http://example.com/x"))))))

(deftest inject-cookie-header-replaces
  (let* ((jar (cl-cookie:make-cookie-jar))
         (_ (cl-cookie:merge-cookies
             jar
             (list (cl-cookie:make-cookie :name "a" :value "1"
                                          :origin-host "example.com"
                                          :path "/"
                                          :sanity-check nil))))
         (headers (inject-cookie-header
                   '(("cookie" . "stale=1") ("accept" . "*/*"))
                   jar "http://example.com/")))
    (declare (ignore _))
    (ok (string= "a=1" (cdr (assoc "cookie" headers :test #'string-equal))))
    (ok (string= "*/*" (cdr (assoc "accept" headers :test #'string-equal))))))
