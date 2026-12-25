(in-package #:http-protocol)

;;; :auth / :range → wire headers (brief § Facade). Digest = P2.

(defun effective-auth (client request)
  "Per-request :auth wins over client default."
  (or (http-request-auth request)
      (and client (http-client-auth client))))

(defun apply-url-userinfo! (client request)
  "Take userinfo out of REQUEST's URL (http://user:pw@host/), so no backend
sends it. When neither REQUEST nor CLIENT has :auth, it becomes REQUEST's
(:basic user password), percent-decoded; no password is \"\" (requests,
httpx, curl). Destructive. Returns the URL."
  (check-type request http-request)
  (let ((url (http-request-url request)))
    (when (and url (plusp (length (string url))))
      (let* ((uri (quri:copy-uri (quri:uri url)))
             (userinfo (quri:uri-userinfo uri)))
        (when userinfo
          (setf (quri:uri-userinfo uri) nil
                (http-request-url request) (quri:render-uri uri))
          (unless (effective-auth client request)
            (let ((colon (position #\: userinfo)))
              (setf (http-request-auth request)
                    (list :basic
                          (quri:url-decode (subseq userinfo 0 colon) :lenient t)
                          (if colon
                              (quri:url-decode (subseq userinfo (1+ colon)) :lenient t)
                              "")))))))))
  (http-request-url request))

(defun %basic-b64 (user password)
  (encoding-protocol:encode (format nil "~A:~A" user password) :encoding :base64))

(defun %maybe-secret (value secret-p)
  (if secret-p (make-secret value) value))

(defun authorization-header-value (auth)
  "Return Authorization header value, or NIL.
   AUTH: NIL | string | SECRET | (:basic user password) | (:bearer token).
   Any part may be a SECRET; then the value is a SECRET too.
   (:digest …) signals UNSUPPORTED-OPERATION (P2)."
  (cond
    ((null auth) nil)
    ((stringp auth) auth)
    ((secret-p auth) auth)
    ((not (consp auth))
     (error 'http-protocol-error
            :message (format nil "Invalid :auth ~S" auth)))
    (t
     (ecase (first auth)
       (:basic
        (let ((user (second auth))
              (password (third auth)))
          (unless (and user password)
            (error 'http-protocol-error
                   :message ":auth (:basic user password) needs two args"))
          (%maybe-secret (format nil "Basic ~A" (%basic-b64 (reveal user) (reveal password)))
                         (or (secret-p user) (secret-p password)))))
       (:bearer
        (let ((token (second auth)))
          (unless token
            (error 'http-protocol-error
                   :message ":auth (:bearer token) needs a token"))
          (%maybe-secret (format nil "Bearer ~A" (reveal token))
                         (secret-p token))))
       (:digest
        (error 'unsupported-operation
               :operation :auth-digest
               :message "Digest auth is P2"))))))

(defun range-header-value (range)
  "RANGE → Range header value. Accepts string, (start end), or (start)."
  (cond
    ((null range) nil)
    ((stringp range) range)
    ((and (consp range) (integerp (first range)))
     (let ((start (first range))
           (end (second range)))
       (if end
           (format nil "bytes=~D-~D" start end)
           (format nil "bytes=~D-" start))))
    (t
     (error 'http-protocol-error
            :message (format nil "Invalid :range ~S" range)))))

(defun inject-auth-range-headers (headers &key auth range)
  "Alist HEADERS with Authorization / Range applied. Existing keys win."
  (let ((out headers))
    (unless (assoc "authorization" out :test #'string-equal)
      (let ((v (authorization-header-value auth)))
        (when v
          (setf out (acons "authorization" v out)))))
    (unless (assoc "range" out :test #'string-equal)
      (let ((v (range-header-value range)))
        (when v
          (setf out (acons "range" v out)))))
    out))
