(in-package #:http-protocol/tests)

;;; HTTP/1.1 wire codec, server side (#108): READ-REQUEST-HEAD,
;;; REQUEST-BODY-FRAMING, the chunked and Content-Length body streams and
;;; WRITE-RESPONSE-HEAD. Contract: README "HTTP/1.1 wire codec".

(defun %lines (&rest lines)
  "LINES joined with CRLF, each line ended by one."
  (format nil "~{~A~C~C~}"
          (loop for line in lines
                append (list line #\Return #\Linefeed))))

(defun %latin1 (string)
  (map '(vector (unsigned-byte 8)) #'char-code string))

(defun %wire (&rest lines)
  "Binary input stream over LINES joined with CRLF."
  (make-octet-input-stream (%latin1 (apply #'%lines lines))))

(defun %wire-octets (octets)
  (make-octet-input-stream octets))

(defun %rest-string (stream)
  (map 'string #'code-char (slurp-octets stream)))

(defun %head (&rest lines)
  "READ-REQUEST-HEAD over LINES as a list of its four values."
  (multiple-value-list (read-request-head (apply #'%wire lines))))

(defun %head-error (stream &rest args)
  "The HTTP-REQUEST-ERROR READ-REQUEST-HEAD signals on STREAM, or :NONE."
  (handler-case (progn (apply #'read-request-head stream args) :none)
    (http-request-error (c) c)))

(defun %status-of (c)
  (and (typep c 'http-request-error) (request-error-status c)))

;;; An in-memory binary output stream for the writers.

(defclass %octet-sink (trivial-gray-streams:fundamental-binary-output-stream)
  ((octets :initform (make-array 0 :element-type '(unsigned-byte 8)
                                   :adjustable t :fill-pointer 0)
           :reader %sink-octets)
   (finishes :initform 0 :accessor %sink-finishes)
   (closed :initform nil :accessor %sink-closed)))

(defmethod stream-element-type ((s %octet-sink)) '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-write-byte ((s %octet-sink) byte)
  (vector-push-extend byte (%sink-octets s))
  byte)

(defmethod trivial-gray-streams:stream-write-sequence
    ((s %octet-sink) seq start end &key)
  (loop for i from start below (or end (length seq))
        do (vector-push-extend (elt seq i) (%sink-octets s)))
  seq)

(defmethod trivial-gray-streams:stream-finish-output ((s %octet-sink))
  (incf (%sink-finishes s))
  nil)

(defmethod trivial-gray-streams:stream-force-output ((s %octet-sink))
  (incf (%sink-finishes s))
  nil)

(defmethod close ((s %octet-sink) &key abort)
  (declare (ignore abort))
  (setf (%sink-closed s) t)
  t)

(defun %sink-string (sink)
  (map 'string #'code-char (%sink-octets sink)))

(defun %write-octets (stream string)
  (write-sequence (%latin1 string) stream))

;;; --- Conditions --------------------------------------------------------

(deftest wire-condition-classes
  (loop for (class status) in '((bad-request-line 400)
                                (bad-header-field 400)
                                (incomplete-request-head 400)
                                (request-head-too-large 431)
                                (bad-body-framing 400)
                                (bad-request-body 400))
        for what = (string class)
        do (ok (subtypep class 'http-request-error) what)
           (ok (subtypep class 'http-protocol-error) what)
           (let ((c (make-condition class)))
             (ok (eql status (request-error-status c)) what)
             (ok (stringp (princ-to-string c)) what)))
  (ok (eql 505 (request-error-status
                (make-condition 'bad-request-line :status 505)))))

(deftest wire-max-request-head-octets-default
  ;; SYMBOL-VALUE and PROGV below: the special binds dynamically even when
  ;; this file is compiled before the variable exists.
  (ok (eql 65536 (symbol-value '*max-request-head-octets*))))

;;; --- READ-REQUEST-HEAD -------------------------------------------------

(deftest read-request-head-rfc-9112-example
  ;; RFC 9112 §3 / RFC 9110 §15.1 style GET with repeated fields.
  (destructuring-bind (method target version headers)
      (%head "GET /hello.txt HTTP/1.1"
             "User-Agent: curl/7.64.1"
             "Host: www.example.com"
             "Accept-Language: en, mi"
             "Accept:  text/plain  "
             "accept: text/html"
             "")
    (ok (equal "GET" method))
    (ok (equal "/hello.txt" target))
    (ok (eq :http/1.1 version))
    (ok (equal '(("user-agent" . "curl/7.64.1")
                 ("host" . "www.example.com")
                 ("accept-language" . "en, mi")
                 ("accept" . "text/plain")
                 ("accept" . "text/html"))
               headers))))

(deftest read-request-head-method-case-and-forms
  ;; Method kept as sent (case-sensitive token); absolute-form, asterisk-form
  ;; and authority-form targets come back unchanged.
  (loop for (line method target) in
        '(("PROPFIND /dav HTTP/1.1" "PROPFIND" "/dav")
          ("get /x HTTP/1.1" "get" "/x")
          ("GET http://example.com/a?b=c HTTP/1.1" "GET" "http://example.com/a?b=c")
          ("OPTIONS * HTTP/1.1" "OPTIONS" "*")
          ("CONNECT example.com:443 HTTP/1.1" "CONNECT" "example.com:443"))
        do (destructuring-bind (m tg v h) (%head line "Host: h" "")
             (declare (ignore h))
             (ok (equal method m) line)
             (ok (equal target tg) line)
             (ok (eq :http/1.1 v) line))))

(deftest read-request-head-versions
  (ok (eq :http/1.0 (third (%head "GET / HTTP/1.0" ""))))
  ;; A higher 1.x minor is processed as 1.1 (RFC 9110 §2.5).
  (ok (eq :http/1.1 (third (%head "GET / HTTP/1.2" "Host: h" ""))))
  (let ((c (%head-error (%wire "GET / HTTP/2.0" "Host: h" ""))))
    (ok (typep c 'bad-request-line))
    (ok (eql 505 (%status-of c))))
  (dolist (line '("GET / http/1.1" "GET / HTTP/1.10" "GET / HTTP/1"
                  "GET / HTTP/1.1 " "GET /"))
    (let ((c (%head-error (%wire line "Host: h" ""))))
      (ok (typep c 'bad-request-line) line)
      (ok (eql 400 (%status-of c)) line))))

(deftest read-request-head-http-1.0-needs-no-host
  (ok (null (fourth (%head "GET / HTTP/1.0" "")))))

(deftest read-request-head-host-rules
  ;; RFC 9112 §3.2: HTTP/1.1 without Host, or with more than one, is a 400.
  (ok (typep (%head-error (%wire "GET / HTTP/1.1" "Accept: */*" ""))
             'bad-header-field))
  (ok (typep (%head-error (%wire "GET / HTTP/1.1" "Host: a" "Host: b" ""))
             'bad-header-field))
  (ok (equal '(("host" . ""))
             (fourth (%head "GET / HTTP/1.1" "Host:" "")))))

(deftest read-request-head-bad-request-lines
  (dolist (line (list "GET  / HTTP/1.1"
                      "GET / HTTP/1.1 extra"
                      " GET / HTTP/1.1"
                      "G(T / HTTP/1.1"
                      "GET /a b HTTP/1.1"
                      (format nil "GET /a~Cb HTTP/1.1" (code-char 1))
                      (format nil "GET /~C HTTP/1.1" (code-char 233))
                      "GET"))
    (let ((c (%head-error (%wire line "Host: h" ""))))
      (ok (typep c 'bad-request-line) (prin1-to-string line))
      (ok (eql 400 (%status-of c)) (prin1-to-string line)))))

(deftest read-request-head-bad-header-fields
  (dolist (field (list "Host : h"            ; space before colon, §5.1
                       "NoColon"
                       ": empty-name"
                       "Bad Name: v"
                       "Na(me: v"
                       (format nil "X-A: a~Cb" (code-char 0))
                       (format nil "X-A: a~Cb" (code-char 13))
                       (format nil "X-A: a~Cb" (code-char 127))))
    (let ((c (%head-error (%wire "GET / HTTP/1.1" "Host: h" field ""))))
      (ok (typep c 'bad-header-field) (prin1-to-string field))
      (ok (eql 400 (%status-of c)) (prin1-to-string field)))))

(deftest read-request-head-obs-fold-refused
  ;; RFC 9112 §5.2: a server rejects obs-fold with 400.
  (ok (typep (%head-error (%wire "GET / HTTP/1.1" "Host: h"
                                  "X-Long: one" " two" ""))
             'bad-header-field))
  (ok (typep (%head-error (%wire "GET / HTTP/1.1" "Host: h"
                                  "X-Long: one"
                                  (format nil "~Ctwo" #\Tab) ""))
             'bad-header-field)))

(deftest read-request-head-value-octets
  ;; HTAB inside a value stays; obs-text octets decode as ISO-8859-1.
  (let ((headers (fourth (%head "GET / HTTP/1.1" "Host: h"
                                (format nil "X-T: a~Cb" #\Tab)
                                (format nil "X-L: caf~C" (code-char 233))
                                ""))))
    (ok (equal (format nil "a~Cb" #\Tab) (cdr (assoc "x-t" headers :test #'equal))))
    (ok (equal (format nil "caf~C" (code-char 233))
               (cdr (assoc "x-l" headers :test #'equal))))))

(deftest read-request-head-bare-lf-refused
  (let ((c (%head-error (%wire-octets
                         (%latin1 (format nil "GET / HTTP/1.1~CHost: h~C~C"
                                          #\Linefeed #\Linefeed #\Linefeed))))))
    (ok (typep c 'http-request-error))
    (ok (eql 400 (%status-of c)))))

(deftest read-request-head-leading-empty-lines
  ;; RFC 9112 §2.2: empty lines before the request line are ignored.
  (ok (equal "GET" (first (%head "" "" "GET / HTTP/1.1" "Host: h" "")))))

(deftest read-request-head-eof
  ;; Clean EOF before any octet: NIL (the peer closed a keep-alive
  ;; connection). EOF inside a head: INCOMPLETE-REQUEST-HEAD.
  (ok (null (read-request-head (%wire-octets (%latin1 "")))))
  (dolist (text (list "GET / HT"
                      (format nil "GET / HTTP/1.1~C~C" #\Return #\Linefeed)
                      (format nil "GET / HTTP/1.1~C~CHost: h~C~C"
                              #\Return #\Linefeed #\Return #\Linefeed)))
    (let ((c (%head-error (%wire-octets (%latin1 text)))))
      (ok (typep c 'incomplete-request-head) (prin1-to-string text))
      (ok (eql 400 (%status-of c)) (prin1-to-string text)))))

(deftest read-request-head-leaves-body-unread
  (let ((s (%wire-octets (%latin1 (concatenate 'string
                                               (%lines "POST /p HTTP/1.1" "Host: h"
                                                      "Content-Length: 5" "")
                                               "helloGET")))))
    (ok (equal "POST" (read-request-head s)))
    (ok (equal "helloGET" (%rest-string s)))))

(deftest read-request-head-pipelined
  (let ((s (%wire "GET /1 HTTP/1.1" "Host: h" "" "GET /2 HTTP/1.1" "Host: h" "")))
    (ok (equal "/1" (nth-value 1 (read-request-head s))))
    (ok (equal "/2" (nth-value 1 (read-request-head s))))
    (ok (null (read-request-head s)))))

(deftest read-request-head-size-limit
  ;; The limit counts every octet of the head: request line, fields, each
  ;; CRLF and the empty line. Exactly at the limit reads; one over is 431.
  (let* ((text (%lines "GET / HTTP/1.1" "Host: h" "X-Pad: 0123456789" ""))
         (n (length text)))
    (ok (= 46 n))
    (ok (equal "GET" (read-request-head (%wire-octets (%latin1 text))
                                        :max-head-octets n)))
    (let ((c (%head-error (%wire-octets (%latin1 text)) :max-head-octets (1- n))))
      (ok (typep c 'request-head-too-large))
      (ok (eql 431 (%status-of c)))))
  ;; The default special applies when no key is given.
  (progv '(*max-request-head-octets*) '(20)
    (ok (typep (%head-error (%wire "GET / HTTP/1.1" "Host: h" "X-Pad: 0123456789" ""))
               'request-head-too-large)))
  ;; An endless field line stops at the limit, not at EOF.
  (let ((c (%head-error (%wire-octets
                         (%latin1 (concatenate 'string
                                               (%lines "GET / HTTP/1.1" "Host: h")
                                               "X-Big: "
                                               (make-string 5000 :initial-element #\a))))
                        :max-head-octets 1000)))
    (ok (typep c 'request-head-too-large))))

(deftest read-request-head-size-limit-at-least-one
  ;; A limit of 0 cannot read any head (#113): refused up front.
  (ok (signals (read-request-head (%wire "GET / HTTP/1.1" "Host: h" "")
                                  :max-head-octets 0)
               'type-error))
  (ok (signals (read-request-head (%wire-octets (%latin1 "")) :max-head-octets 0)
               'type-error)))

(deftest read-request-head-report-hides-values
  ;; A condition report names the field, never its value (it may be a secret).
  (let ((c (%head-error (%wire "GET / HTTP/1.1" "Host: h"
                               (format nil "Authorization: Bearer s3cr3t~Cx" (code-char 0))
                               ""))))
    (ok (typep c 'bad-header-field))
    (ok (null (search "s3cr3t" (princ-to-string c))))
    (ok (search "authorization" (string-downcase (princ-to-string c))))))

;;; --- REQUEST-BODY-FRAMING ----------------------------------------------

(defun %framing (headers)
  (multiple-value-list (request-body-framing headers)))

(defun %framing-error (headers)
  (handler-case (progn (request-body-framing headers) :none)
    (http-request-error (c) c)))

(deftest request-body-framing-kinds
  (ok (equal '(:none nil) (%framing '(("host" . "h")))))
  (ok (equal '(:none nil) (%framing '())))
  (ok (equal '(:length 5) (%framing '(("content-length" . "5")))))
  (ok (equal '(:length 0) (%framing '(("content-length" . "0")))))
  (ok (equal '(:length 5) (%framing '(("content-length" . "5, 5")))))
  (ok (equal '(:length 12345678901234567890)
             (%framing '(("content-length" . "12345678901234567890")))))
  (ok (equal '(:chunked nil) (%framing '(("transfer-encoding" . "chunked")))))
  (ok (equal '(:chunked nil) (%framing '(("transfer-encoding" . "Chunked")))))
  ;; Names match case-insensitively.
  (ok (equal '(:length 3) (%framing '(("Content-Length" . "3")))))
  (ok (equal '(:chunked nil) (%framing '(("Transfer-Encoding" . "chunked"))))))

(deftest request-body-framing-refusals
  ;; RFC 9112 §6.3: both Content-Length and Transfer-Encoding, differing
  ;; lengths, a bad length, chunked not last or applied twice: 400.
  (dolist (headers '((("content-length" . "5") ("transfer-encoding" . "chunked"))
                     (("transfer-encoding" . "chunked") ("content-length" . "0"))
                     (("content-length" . "5, 6"))
                     (("content-length" . "5") ("content-length" . "6"))
                     (("content-length" . "abc"))
                     (("content-length" . "-1"))
                     (("content-length" . "+5"))
                     (("content-length" . ""))
                     (("transfer-encoding" . "chunked, gzip"))
                     (("transfer-encoding" . "chunked, chunked"))
                     (("transfer-encoding" . "chunked") ("transfer-encoding" . "chunked"))
                     (("transfer-encoding" . ""))))
    (let ((c (%framing-error headers)))
      (ok (typep c 'bad-body-framing) (prin1-to-string headers))
      (ok (eql 400 (%status-of c)) (prin1-to-string headers))))
  ;; A coding the server does not implement before a final chunked: 501.
  (dolist (headers '((("transfer-encoding" . "gzip, chunked"))
                     (("transfer-encoding" . "gzip") ("transfer-encoding" . "chunked"))))
    (let ((c (%framing-error headers)))
      (ok (typep c 'bad-body-framing) (prin1-to-string headers))
      (ok (eql 501 (%status-of c)) (prin1-to-string headers))))
  ;; Transfer-Encoding without chunked last cannot be framed in a request.
  (let ((c (%framing-error '(("transfer-encoding" . "gzip")))))
    (ok (typep c 'bad-body-framing))
    (ok (eql 400 (%status-of c)))))

(deftest request-body-framing-repeated-content-length
  ;; RFC 9112 §6.3 lets a server refuse a repeated Content-Length field,
  ;; even with equal values (#114); a list in one field still reads.
  (dolist (headers '((("content-length" . "3") ("content-length" . "3"))
                     (("Content-Length" . "3") ("content-length" . "3"))
                     (("content-length" . "3") ("host" . "h") ("content-length" . "3, 3"))))
    (let ((c (%framing-error headers)))
      (ok (typep c 'bad-body-framing) (prin1-to-string headers))
      (ok (eql 400 (%status-of c)) (prin1-to-string headers))))
  (ok (equal '(:length 3) (%framing '(("content-length" . "3, 3"))))))

(deftest request-body-framing-reads-request-head-output
  (let ((headers (fourth (%head "POST / HTTP/1.1" "Host: h"
                                "Transfer-Encoding: chunked" ""))))
    (ok (eq :chunked (request-body-framing headers)))))

;;; --- Chunked input -----------------------------------------------------

(defun %chunked-text (&rest parts)
  (format nil "~{~A~}" parts))

(defun %crlf-string ()
  (format nil "~C~C" #\Return #\Linefeed))

(deftest chunked-input-decodes
  ;; RFC 9112 §7.1: sizes in hex, extensions ignored, trailers read and
  ;; dropped, and the stream ends after the final CRLF.
  (let* ((nl (%crlf-string))
         (wire (%chunked-text "5;name=value" nl "hello" nl
                              "1A" nl "abcdefghijklmnopqrstuvwxyz" nl
                              "0" nl
                              "X-Trailer: t" nl
                              nl
                              "NEXT"))
         (raw (%wire-octets (%latin1 wire)))
         (body (make-chunked-input-stream raw)))
    (ok (equal '(unsigned-byte 8) (stream-element-type body)))
    (ok (equal "helloabcdefghijklmnopqrstuvwxyz" (%rest-string body)))
    (ok (null (read-byte body nil nil)))
    ;; Positioned right after the message: the next request starts here.
    (ok (equal "NEXT" (%rest-string raw)))))

(deftest chunked-input-read-byte-and-close
  (let* ((nl (%crlf-string))
         (raw (%wire-octets (%latin1 (%chunked-text "2" nl "ab" nl "0" nl nl))))
         (body (make-chunked-input-stream raw)))
    (ok (eql 97 (read-byte body)))
    (ok (eql 98 (read-byte body)))
    (ok (eq :eof (read-byte body nil :eof)))
    ;; Closing the body stream leaves the connection stream open.
    (close body)
    (ok (open-stream-p raw))))

(deftest chunked-input-read-sequence-across-chunks
  (let* ((nl (%crlf-string))
         (raw (%wire-octets (%latin1 (%chunked-text "3" nl "abc" nl "3" nl "def" nl
                                                    "0" nl nl))))
         (body (make-chunked-input-stream raw))
         (buf (make-array 10 :element-type '(unsigned-byte 8) :initial-element 0)))
    (let ((n (loop with pos = 0
                   for got = (read-sequence buf body :start pos)
                   until (= got pos)
                   do (setf pos got)
                   finally (return pos))))
      (ok (= 6 n))
      (ok (equal "abcdef" (map 'string #'code-char (subseq buf 0 n)))))))

(deftest chunked-input-errors
  (let ((nl (%crlf-string)))
    (dolist (wire (list (%chunked-text "zz" nl "ab" nl "0" nl nl)        ; bad size
                        (%chunked-text "" nl "0" nl nl)                  ; empty size
                        (%chunked-text "2" nl "abX" nl "0" nl nl)        ; no CRLF after data
                        (%chunked-text "5" nl "ab")                      ; EOF in data
                        (%chunked-text "2" nl "ab" nl)                   ; EOF before last chunk
                        (%chunked-text "2" nl "ab" nl "0" nl)            ; EOF in trailers
                        (%chunked-text "-1" nl "a" nl "0" nl nl)))
      (let ((c (handler-case
                   (progn (slurp-octets (make-chunked-input-stream
                                         (%wire-octets (%latin1 wire))))
                          :none)
                 (http-request-error (c) c))))
        (ok (typep c 'bad-request-body) (prin1-to-string wire))
        (ok (eql 400 (%status-of c)) (prin1-to-string wire))))))

(defun %chunked-error (wire &rest keys)
  (handler-case
      (progn (slurp-octets (apply #'make-chunked-input-stream
                                  (%wire-octets (%latin1 wire)) keys))
        :none)
    (http-request-error (c) c)))

(deftest chunked-input-size-digits-are-ascii
  ;; Hex digits are 0-9 A-F a-f octets only (#113): no other character.
  (let ((nl (%crlf-string)))
    (dolist (octet '(178 179 185 188 255))  ; ² ³ ¹ ¼ ÿ
      (let ((c (%chunked-error (%chunked-text (string (code-char octet)) nl "a" nl
                                              "0" nl nl))))
        (ok (typep c 'bad-request-body) (prin1-to-string octet))))
    (ok (equal "0123456789abcdefghijklmnopqrstuvwxyz"
               (map 'string #'code-char
                    (slurp-octets
                     (make-chunked-input-stream
                      (%wire-octets
                       (%latin1 (%chunked-text "a" nl "0123456789" nl
                                               "1A" nl "abcdefghijklmnopqrstuvwxyz" nl
                                               "0" nl nl))))))))))

(deftest chunked-input-line-limit
  ;; Each chunk-size line (extensions and CRLF included) and the whole trailer
  ;; section (final CRLF included) stay within :MAX-LINE-OCTETS (#113).
  (ok (= 8192 *max-chunk-line-octets*))
  (let* ((nl (%crlf-string))
         (ext (%chunked-text "1;x=yyyy" nl))   ; 10 octets
         (wire (%chunked-text ext "a" nl "0" nl nl)))
    (ok (equal "a" (map 'string #'code-char
                        (slurp-octets (make-chunked-input-stream
                                       (%wire-octets (%latin1 wire))
                                       :max-line-octets 10)))))
    (let ((c (%chunked-error wire :max-line-octets 9)))
      (ok (typep c 'bad-request-body))
      (ok (eql 400 (%status-of c)))))
  (let* ((nl (%crlf-string))
         (trailers (%chunked-text "X-A: 1" nl "X-B: 2" nl nl))  ; 18 octets
         (wire (%chunked-text "1" nl "a" nl "0" nl trailers "NEXT")))
    (let ((raw (%wire-octets (%latin1 wire))))
      (ok (equal "a" (map 'string #'code-char
                          (slurp-octets (make-chunked-input-stream
                                         raw :max-line-octets 18)))))
      (ok (equal "NEXT" (%rest-string raw))))
    (ok (typep (%chunked-error wire :max-line-octets 17) 'bad-request-body)))
  ;; An endless extension stops at the limit, not at EOF.
  (ok (typep (%chunked-error (concatenate 'string "1;" (make-string 5000 :initial-element #\a))
                             :max-line-octets 100)
             'bad-request-body))
  ;; The default special applies when no key is given.
  (progv '(*max-chunk-line-octets*) '(5)
    (ok (typep (%chunked-error (%chunked-text "1;x=y" (%crlf-string) "a" (%crlf-string)
                                              "0" (%crlf-string) (%crlf-string)))
               'bad-request-body)))
  (ok (signals (make-chunked-input-stream (%wire-octets (%latin1 "")) :max-line-octets 0)
               'type-error)))

;;; --- Content-Length input ----------------------------------------------

(deftest content-length-input-stream
  (let* ((raw (%wire-octets (%latin1 "helloNEXT")))
         (body (make-content-length-input-stream raw 5)))
    (ok (equal '(unsigned-byte 8) (stream-element-type body)))
    (ok (equal "hello" (%rest-string body)))
    (ok (eq :eof (read-byte body nil :eof)))
    (close body)
    (ok (open-stream-p raw))
    (ok (equal "NEXT" (%rest-string raw))))
  (ok (eq :eof (read-byte (make-content-length-input-stream
                           (%wire-octets (%latin1 "x")) 0)
                          nil :eof)))
  ;; The peer stops early: BAD-REQUEST-BODY.
  (let ((c (handler-case
               (progn (slurp-octets (make-content-length-input-stream
                                     (%wire-octets (%latin1 "abc")) 5))
                      :none)
             (http-request-error (c) c))))
    (ok (typep c 'bad-request-body))
    (ok (eql 400 (%status-of c)))))

;;; --- Chunked output ----------------------------------------------------

(deftest chunked-output-exact-octets
  ;; A chunk goes out on FINISH-OUTPUT / FORCE-OUTPUT and on CLOSE; sizes in
  ;; lower-case hex; CLOSE writes the last chunk and does not close the
  ;; connection stream.
  (let* ((sink (make-instance '%octet-sink))
         (out (make-chunked-output-stream sink)))
    (ok (equal '(unsigned-byte 8) (stream-element-type out)))
    (%write-octets out "hello")
    (finish-output out)
    (ok (equal (%lines "5" "hello") (%sink-string sink)))
    (ok (plusp (%sink-finishes sink)))
    (%write-octets out " world, here are sixteen+")
    (close out)
    (ok (equal (%lines "5" "hello" "19" " world, here are sixteen+" "0" "")
               (%sink-string sink)))
    (ok (not (%sink-closed sink)))))

(deftest chunked-output-empty-flush-writes-nothing
  ;; An empty chunk would end the body: flushing with nothing buffered and
  ;; WRITE-SEQUENCE of no octets write nothing.
  (let* ((sink (make-instance '%octet-sink))
         (out (make-chunked-output-stream sink)))
    (finish-output out)
    (write-sequence (make-array 0 :element-type '(unsigned-byte 8)) out)
    (force-output out)
    (ok (equal "" (%sink-string sink)))
    (write-byte 65 out)
    (close out)
    (ok (equal (%lines "1" "A" "0" "") (%sink-string sink)))))

(deftest chunked-output-buffer-size
  ;; A full buffer goes out as one chunk of BUFFER-SIZE octets.
  (let* ((sink (make-instance '%octet-sink))
         (out (make-chunked-output-stream sink :buffer-size 4)))
    (%write-octets out "hello")
    (ok (equal (%lines "4" "hell") (%sink-string sink)))
    (close out)
    (ok (equal (%lines "4" "hell" "1" "o" "0" "") (%sink-string sink)))))

(deftest chunked-output-trailers
  (let* ((sink (make-instance '%octet-sink))
         (out (make-chunked-output-stream sink :trailers '(("x-a" . "1")))))
    (%write-octets out "ab")
    (setf (chunked-output-stream-trailers out)
          (append (chunked-output-stream-trailers out) '((:x-checksum . 42))))
    (close out)
    (ok (equal (%lines "2" "ab" "0" "x-a: 1" "x-checksum: 42" "")
               (%sink-string sink)))))

(deftest chunked-output-abort
  ;; CLOSE :ABORT T drops what is buffered and writes no last chunk, so the
  ;; peer sees an incomplete body.
  (let* ((sink (make-instance '%octet-sink))
         (out (make-chunked-output-stream sink)))
    (%write-octets out "ab")
    (finish-output out)
    (%write-octets out "cd")
    (close out :abort t)
    (ok (equal (%lines "2" "ab") (%sink-string sink)))
    (ok (not (%sink-closed sink)))))

(deftest chunked-round-trip
  ;; Output then input gives the octets back, whatever the chunking.
  (let* ((sink (make-instance '%octet-sink))
         (out (make-chunked-output-stream sink :buffer-size 7
                                               :trailers '(("x-t" . "v"))))
         (data (let ((v (make-array 1000 :element-type '(unsigned-byte 8))))
                 (dotimes (i 1000 v) (setf (aref v i) (mod (* i 7) 256))))))
    (write-sequence data out :end 10)
    (finish-output out)
    (write-sequence data out :start 10)
    (close out)
    (let* ((raw (%wire-octets (coerce (%sink-octets sink)
                                      '(simple-array (unsigned-byte 8) (*)))))
           (back (slurp-octets (make-chunked-input-stream raw))))
      (ok (equalp data back)))))

;;; --- WRITE-RESPONSE-HEAD -----------------------------------------------

(defun %response-head (status headers &rest args)
  (let ((sink (make-instance '%octet-sink)))
    (apply #'write-response-head sink status headers args)
    (%sink-string sink)))

(deftest write-response-head-exact-octets
  (ok (equal (%lines "HTTP/1.1 200 OK" "Content-Type: text/plain"
                    "content-length: 5" "")
             (%response-head 200 '(("Content-Type" . "text/plain")
                                   (:content-length . 5)))))
  (ok (equal (%lines "HTTP/1.1 204 No Content" "") (%response-head 204 '())))
  (ok (equal (%lines "HTTP/1.0 404 Not Found" "")
             (%response-head 404 '() :version :http/1.0)))
  (ok (equal (%lines "HTTP/1.1 404 Nope" "") (%response-head 404 '() :reason "Nope")))
  ;; No reason phrase known: the SP before the empty reason stays.
  (ok (equal (%lines "HTTP/1.1 599 " "") (%response-head 599 '())))
  ;; Repeated fields go out in order.
  (ok (equal (%lines "HTTP/1.1 200 OK" "set-cookie: a=1" "set-cookie: b=2" "")
             (%response-head 200 '(("set-cookie" . "a=1") ("set-cookie" . "b=2"))))))

(deftest write-response-head-reason-phrases
  (loop for (status reason) in '((100 "Continue") (101 "Switching Protocols")
                                 (201 "Created") (301 "Moved Permanently")
                                 (304 "Not Modified") (400 "Bad Request")
                                 (413 "Content Too Large")
                                 (431 "Request Header Fields Too Large")
                                 (500 "Internal Server Error")
                                 (501 "Not Implemented")
                                 (503 "Service Unavailable")
                                 (505 "HTTP Version Not Supported"))
        do (ok (equal (%lines (format nil "HTTP/1.1 ~D ~A" status reason) "")
                      (%response-head status '()))
               (princ-to-string status))))

(deftest write-response-head-does-not-flush
  (let ((sink (make-instance '%octet-sink)))
    (write-response-head sink 200 '())
    (ok (zerop (%sink-finishes sink)))))

(deftest write-response-head-refuses-splitting
  ;; A bad name or value signals HTTP-PROTOCOL-ERROR before any octet is
  ;; written, and the report never shows the value.
  (dolist (headers (list (list (cons "x-a" (format nil "a~C~CSet-Cookie: s3cr3t"
                                                     #\Return #\Linefeed)))
                         (list (cons "x-a" (format nil "a~Cb" (code-char 0))))
                         (list (cons "x-a" (format nil "a~Cb" #\Linefeed)))
                         (list (cons "bad name" "v"))
                         (list (cons "" "v"))
                         (list (cons "x-a" (format nil "caf~C" (code-char 8364))))))
    (let* ((sink (make-instance '%octet-sink))
           (c (handler-case (progn (write-response-head sink 200 headers) :none)
                (http-protocol-error (c) c))))
      (ok (typep c 'http-protocol-error) (prin1-to-string headers))
      (ok (equal "" (%sink-string sink)) (prin1-to-string headers))
      (ok (null (search "s3cr3t" (princ-to-string c))))))
  ;; HTAB and obs-text (ISO-8859-1) values are allowed.
  (ok (equal (%lines "HTTP/1.1 200 OK" (format nil "x-a: a~Cb~C" #\Tab (code-char 233)) "")
             (%response-head 200 (list (cons "x-a" (format nil "a~Cb~C" #\Tab
                                                         (code-char 233))))))))

(deftest write-response-head-status-range
  ;; A status outside 100-999 is a TYPE-ERROR, and nothing is written.
  (dolist (status '(99 1000 -1 "200"))
    (let* ((sink (make-instance '%octet-sink))
           (c (handler-case (progn (write-response-head sink status '()) :none)
                (error (c) c))))
      (ok (typep c 'type-error) (princ-to-string status))
      (ok (equal "" (%sink-string sink)) (princ-to-string status)))))

(deftest wire-head-round-trip
  ;; A head written here and read back keeps names, values and order.
  (let ((sink (make-instance '%octet-sink)))
    (%write-octets sink (%lines "GET /r HTTP/1.1" "Host: h" "X-A: 1" "x-a: 2" ""))
    (let ((s (%wire-octets (coerce (%sink-octets sink)
                                   '(simple-array (unsigned-byte 8) (*))))))
      (ok (equal '(("host" . "h") ("x-a" . "1") ("x-a" . "2"))
                 (nth-value 3 (read-request-head s)))))))
