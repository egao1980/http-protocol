(in-package #:http-protocol/tests)

;;; PARSE-REQUEST-TARGET and PARSE-HOST-FIELD (#117).

(defun %target (string)
  (multiple-value-list (parse-request-target string)))

(defun %host (string)
  (multiple-value-list (parse-host-field string)))

(defun %refused (function string)
  "The class name and status FUNCTION refuses STRING with, or :NONE."
  (handler-case (progn (funcall function string) :none)
    (http-request-error (c) (list (type-of c) (request-error-status c)))))

(deftest parse-request-target-forms
  (loop for (target . expected)
          in '(("/" :origin "/" nil nil)
               ("/where?q=now" :origin "/where" "q=now" nil)
               ("/a?" :origin "/a" "" nil)
               ("/a?b?c" :origin "/a" "b?c" nil)
               ;; raw: nothing is decoded
               ("/a%20b%2Fc?x=%26" :origin "/a%20b%2Fc" "x=%26" nil)
               ;; not an authority, not a scheme
               ("//evil/x" :origin "//evil/x" nil nil)
               ("/r?u=http://h/" :origin "/r" "u=http://h/" nil)
               ("http://www.example.org/pub/WWW/"
                :absolute "/pub/WWW/" nil "www.example.org")
               ("HTTPS://h:8443/a?b" :absolute "/a" "b" "h:8443")
               ("http://[::1]:80/a" :absolute "/a" nil "[::1]:80")
               ;; an empty path is "/" (RFC 9112 3.2.1)
               ("http://h" :absolute "/" nil "h")
               ("http://h?q=/x" :absolute "/" "q=/x" "h")
               ("www.example.com:80" :authority nil nil "www.example.com:80")
               ("[::1]:443" :authority nil nil "[::1]:443")
               ("*" :asterisk nil nil nil))
        do (ok (equal expected (%target target)) target)))

(deftest parse-request-target-refusals
  (dolist (target (list "" "a" "a/b" "?q" "**" "*?q" "/a b" "/a#f" "http://h/#f"
                        (format nil "/a~Cb" #\Return) (format nil "/~C" (code-char 233))
                        (format nil "/~C" (code-char 0))
                        ;; absolute-form: a host is required, userinfo refused
                        "http://" "http:///a" "http://:80/a" "http://u:p@h/"
                        "http://h:x/" "1http://h/" "://h/"
                        ;; authority-form: a port is required
                        "example.com" "example.com:" ":443" "h:70000" "u@h:443"))
    (ok (equal '(bad-request-line 400) (%refused #'parse-request-target target))
        (prin1-to-string target))))

(deftest parse-host-field-values
  (loop for (field . expected)
          in '(("example.com" "example.com" nil)
               ("Example.COM:8080" "Example.COM" 8080)
               ("example.com:" "example.com" nil)
               ("my_host-1.local:0" "my_host-1.local" 0)
               ("127.0.0.1:65535" "127.0.0.1" 65535)
               ("a%20b" "a%20b" nil)
               ;; brackets stay
               ("[::1]" "[::1]" nil)
               ("[::1]:" "[::1]" nil)
               ("[2001:DB8::1]:443" "[2001:DB8::1]" 443)
               ("[::ffff:192.0.2.1]:80" "[::ffff:192.0.2.1]" 80)
               ("[1:2:3:4:5:6:7:8]" "[1:2:3:4:5:6:7:8]" nil)
               ;; an empty Host is valid when the target has no authority
               ("" nil nil))
        do (ok (equal expected (%host field)) (prin1-to-string field))))

(deftest parse-host-field-refusals
  (dolist (field (list ":80" "a b" "a:b" "a:-1" "a:+1" "a:65536" "a:80:90" "a:80 "
                       "::1" "[::1" "::1]" "[]" "[zz]" "[1:2]" "[1::2::3]" "[::1]80"
                       "[::1]x:80" "[1.2.3.4]" "[::1.2.3]" "[[::1]]"
                       "u@h" "h/p" "h?q" "h#f" "a%2" "a%zz" "a\\b"
                       (format nil "a~Cb" (code-char 0))
                       (format nil "~C" (code-char 233))
                       ;; ARABIC-INDIC DIGIT ONE is no port digit
                       (format nil "a:~C" (code-char #x661))))
    (ok (equal '(bad-header-field 400) (%refused #'parse-host-field field))
        (prin1-to-string field))))

(deftest request-target-reports-hide-values
  (ok (not (search "s3cret" (handler-case (parse-request-target "http://u:s3cret@h/")
                              (http-request-error (c) (princ-to-string c))))))
  (ok (not (search "s3cret" (handler-case (parse-host-field "s3cret@h")
                              (http-request-error (c) (princ-to-string c)))))))
