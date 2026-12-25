(in-package #:http-protocol)

;;; Request-head checks (#95). A CR or LF that reaches the wire in the
;;; request line or a header line ends it: the rest can add headers or a
;;; second request on a kept-alive connection. Every backend gets the check
;;; from SEND's :before; MAKE-HTTP-REQUEST checks what it can early.

(defun %tchar-p (char)
  "RFC 9110 §5.6.2 tchar."
  (or (char<= #\a char #\z) (char<= #\A char #\Z) (char<= #\0 char #\9)
      (find char "!#$%&'*+-.^_`|~")))

(defun http-token-p (string)
  "T when STRING is an RFC 9110 token: one or more tchar."
  (and (stringp string)
       (plusp (length string))
       (every #'%tchar-p string)
       t))

(defun valid-header-value-p (value)
  "T unless VALUE (revealed when a SECRET, printed when not a string) holds
CR, LF or NUL. HTAB is allowed. NIL (a removed header) is valid."
  (let ((v (reveal value)))
    (or (null v)
        (not (find-if (lambda (c) (member c '(#\Return #\Linefeed #\Nul)))
                      (if (stringp v) v (princ-to-string v)))))))

(defun %head-name-string (name)
  (if (stringp name) name (string-downcase (string name))))

(defun %head-method-string (method)
  (if (stringp method) method (string-upcase (string method))))

(defun %check-request-head-parts (method headers pseudo-headers-p)
  (unless (http-token-p (%head-method-string method))
    (error 'http-protocol-error :message "request method is not an RFC 9110 token"))
  (dolist (entry headers)
    (let ((name (%head-name-string (if (consp entry) (car entry) entry)))
          (value (and (consp entry) (cdr entry))))
      (unless (or (http-token-p name)
                  (and pseudo-headers-p (plusp (length name)) (char= #\: (char name 0))))
        (error 'http-protocol-error
               :message (format nil "header name ~S is not an RFC 9110 token" name)))
      (unless (valid-header-value-p value)
        (error 'http-protocol-error
               :message (format nil "header ~A: the value holds CR, LF or NUL" name))))))

(defun check-request-head (method target headers &key pseudo-headers-p)
  "Signal HTTP-PROTOCOL-ERROR unless METHOD (string or symbol) and each header
name are RFC 9110 tokens, no header value holds CR, LF or NUL
(VALID-HEADER-VALUE-P) and TARGET has no space or control character.
HEADERS: an alist; a (name . NIL) entry is a removed header. With
PSEUDO-HEADERS-P (HTTP/2) a name starting with a colon is not token-checked.
Reports name the header, never its value (it may be a secret). Returns T."
  (%check-request-head-parts method headers pseudo-headers-p)
  (let ((target (if (stringp target) target (princ-to-string target))))
    (when (find-if (lambda (c) (let ((code (char-code c))) (or (<= code 32) (= code 127))))
                   target)
      (error 'http-protocol-error
             :message "request target holds a space or control character")))
  t)

(defmethod initialize-instance :after ((request http-request) &key)
  ;; The target is checked at SEND, once :params and :base-url are applied.
  (%check-request-head-parts (http-request-method request)
                             (http-request-headers request)
                             nil))
