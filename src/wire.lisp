(in-package #:http-protocol)

;;; HTTP/1.1 wire codec, server side (#108): request heads, body framing,
;;; chunked / counted body streams, response heads. Octets only; field
;;; octets are ISO-8859-1, one octet per character.

;;; --- Conditions ------------------------------------------------------------

(define-condition http-request-error (http-protocol-error)
  ((status :initarg :status :reader request-error-status
           :documentation "The status a server answers with (400, 431, 501, 505)."))
  (:default-initargs :status 400 :message "bad HTTP request")
  (:documentation
   "A request a server refuses. REQUEST-ERROR-STATUS is the status to answer
    with. Reports name a field, never its value."))

(define-condition bad-request-line (http-request-error) ()
  (:default-initargs :message "bad request line")
  (:documentation "Malformed request line (400), or an HTTP major version
    other than 1 (505)."))

(define-condition bad-header-field (http-request-error) ()
  (:default-initargs :message "bad header field")
  (:documentation "Malformed field line, obs-fold, a control octet in a value,
    or HTTP/1.1 without exactly one Host (400)."))

(define-condition incomplete-request-head (http-request-error) ()
  (:default-initargs :message "incomplete request head")
  (:documentation "EOF inside a request head (400)."))

(define-condition request-head-too-large (http-request-error) ()
  (:default-initargs :status 431 :message "request head too large")
  (:documentation "The request head went over its octet limit (431)."))

(define-condition bad-body-framing (http-request-error) ()
  (:default-initargs :message "bad request body framing")
  (:documentation "Content-Length / Transfer-Encoding cannot frame the body
    (400), or a transfer coding the server does not implement (501)."))

(define-condition bad-request-body (http-request-error) ()
  (:default-initargs :message "bad request body")
  (:documentation "Bad chunked syntax, or EOF inside a request body (400)."))

;;; --- Octet classes ---------------------------------------------------------

(declaim (inline %tchar-octet-p %target-octet-p %value-octet-p))

(defun %tchar-octet-p (octet)
  "OCTET is an RFC 9110 tchar."
  (declare (type (unsigned-byte 8) octet))
  (or (<= 48 octet 57) (<= 65 octet 90) (<= 97 octet 122)
      (and (find (code-char octet) "!#$%&'*+-.^_`|~") t)))

(defun %target-octet-p (octet)
  (declare (type (unsigned-byte 8) octet))
  (<= #x21 octet #x7e))

(defun %value-octet-p (octet)
  "HTAB, visible ASCII, SP or obs-text."
  (declare (type (unsigned-byte 8) octet))
  (or (= octet 9) (<= #x20 octet #x7e) (<= #x80 octet #xff)))

(defun %latin1-string (buf start end &key downcase)
  "Octets of BUF from START to END as an ISO-8859-1 string."
  (let ((s (make-string (- end start))))
    (loop for i from start below end
          for j from 0
          do (setf (char s j)
                   (let ((c (code-char (aref buf i))))
                     (if downcase (char-downcase c) c))))
    s))

(defun %slice-every (pred buf start end)
  (loop for i from start below end always (funcall pred (aref buf i))))

;;; --- Request head ----------------------------------------------------------

(defvar *max-request-head-octets* 65536
  "Default for READ-REQUEST-HEAD's :MAX-HEAD-OCTETS: the most octets a request
   head may take, CRLFs and skipped empty lines included.")

(defun %read-head-block (stream limit)
  "Read one request head from STREAM, CRLF framing only. Returns the octet
   buffer and a list of (START . END) per line, CRLF dropped; NIL at EOF
   before any octet. Never reads past the empty line."
  (let ((buf (make-array 256 :element-type '(unsigned-byte 8)
                             :adjustable t :fill-pointer 0))
        (n 0)
        (line-start 0)
        (lines '()))
    (loop
      (when (>= n limit)
        (error 'request-head-too-large))
      (let ((octet (read-byte stream nil nil)))
        (cond ((null octet)
               (if (zerop n)
                   (return nil)
                   (error 'incomplete-request-head)))
              ((= octet 10)
               (incf n)
               (let ((fp (fill-pointer buf)))
                 (unless (and (> fp line-start) (= 13 (aref buf (1- fp))))
                   (if lines
                       (error 'bad-header-field :message "bare LF in request head")
                       (error 'bad-request-line :message "bare LF in request line")))
                 (decf fp)
                 (setf (fill-pointer buf) fp)
                 (cond ((/= fp line-start)
                        (push (cons line-start fp) lines)
                        (setf line-start fp))
                       ;; Empty line: the end of the head, or skipped before
                       ;; the request line (RFC 9112 §2.2).
                       (lines
                        (return (values buf (nreverse lines)))))))
              (t
               (incf n)
               (vector-push-extend octet buf)))))))

(defun %parse-request-line (buf start end)
  "→ METHOD TARGET VERSION from the request line in BUF."
  (flet ((refuse () (error 'bad-request-line)))
    (let* ((sp1 (or (position 32 buf :start start :end end) (refuse)))
           (sp2 (or (position 32 buf :start (1+ sp1) :end end) (refuse)))
           (v (1+ sp2)))
      (unless (and (< start sp1) (%slice-every #'%tchar-octet-p buf start sp1))
        (refuse))
      (unless (and (< (1+ sp1) sp2) (%slice-every #'%target-octet-p buf (1+ sp1) sp2))
        (refuse))
      (unless (and (= (- end v) 8)
                   (loop for c across "HTTP/"
                         for i from v
                         always (= (aref buf i) (char-code c)))
                   (<= 48 (aref buf (+ v 5)) 57)
                   (= (aref buf (+ v 6)) 46)
                   (<= 48 (aref buf (+ v 7)) 57))
        (refuse))
      (let ((major (- (aref buf (+ v 5)) 48))
            (minor (- (aref buf (+ v 7)) 48)))
        (unless (= major 1)
          (error 'bad-request-line :status 505
                                   :message "HTTP version not supported"))
        (values (%latin1-string buf start sp1)
                (%latin1-string buf (1+ sp1) sp2)
                (if (zerop minor) :http/1.0 :http/1.1))))))

(defun %parse-field-line (buf start end)
  "→ (NAME . VALUE) from a field line in BUF, NAME lower-cased, VALUE trimmed."
  (when (member (aref buf start) '(9 32))
    (error 'bad-header-field :message "obs-fold line in request head"))
  (let ((colon (or (position 58 buf :start start :end end)
                   (error 'bad-header-field :message "header field line without colon"))))
    (unless (and (< start colon) (%slice-every #'%tchar-octet-p buf start colon))
      (error 'bad-header-field :message "bad header field name"))
    (let ((name (%latin1-string buf start colon :downcase t))
          (vs (1+ colon))
          (ve end))
      (loop while (and (< vs ve) (member (aref buf vs) '(9 32))) do (incf vs))
      (loop while (and (< vs ve) (member (aref buf (1- ve)) '(9 32))) do (decf ve))
      (unless (%slice-every #'%value-octet-p buf vs ve)
        ;; NAME passed the token check; the value is never printed.
        (error 'bad-header-field
               :message (format nil "bad octet in header field ~A" name)))
      (cons name (%latin1-string buf vs ve)))))

(defun read-request-head (stream &key (max-head-octets *max-request-head-octets*))
  "Read one HTTP/1.1 request head from the binary STREAM.
Returns METHOD, TARGET (strings as sent), VERSION (:HTTP/1.0 or :HTTP/1.1)
and HEADERS, a list of (NAME . VALUE) with NAME lower-cased, in order. A
single NIL when STREAM is at EOF before any octet. STREAM is left at the
first body octet. MAX-HEAD-OCTETS counts every octet of the head. Refused
heads signal a subclass of HTTP-REQUEST-ERROR."
  (check-type max-head-octets (integer 1))
  (multiple-value-bind (buf lines) (%read-head-block stream max-head-octets)
    (unless buf
      (return-from read-request-head nil))
    (destructuring-bind ((rs . re) &rest fields) lines
      (multiple-value-bind (method target version) (%parse-request-line buf rs re)
        (let ((headers (loop for (s . e) in fields
                             collect (%parse-field-line buf s e))))
          (when (and (eq version :http/1.1)
                     (/= 1 (count "host" headers :key #'car :test #'string=)))
            (error 'bad-header-field
                   :message "HTTP/1.1 request needs exactly one header field host"))
          (values method target version headers))))))

;;; --- Body framing ----------------------------------------------------------

(defun %list-elements (values)
  "Comma-separated elements of the strings VALUES, SP / HTAB trimmed."
  (loop for value in values
        nconc (loop with start = 0
                    for comma = (position #\, value :start start)
                    collect (string-trim '(#\Space #\Tab)
                                         (subseq value start (or comma (length value))))
                    while comma
                    do (setf start (1+ comma)))))

(defun request-body-framing (headers)
  "How a request's body is framed (RFC 9112 §6.3), from HEADERS as
READ-REQUEST-HEAD returns them. → (VALUES KIND LENGTH): :NONE NIL, :LENGTH N
or :CHUNKED NIL. Signals BAD-BODY-FRAMING (400, or 501 for a transfer coding
other than chunked)."
  (flet ((values-of (name)
           (loop for (n . v) in headers
                 when (string-equal n name) collect v))
         (refuse (message &optional (status 400))
           (error 'bad-body-framing :status status :message message)))
    (let ((te (values-of "transfer-encoding"))
          (cl (values-of "content-length")))
      (cond (te
             (when cl
               (refuse "both content-length and transfer-encoding"))
             (let ((codings (%list-elements te)))
               (when (some (lambda (c) (zerop (length c))) codings)
                 (refuse "empty transfer coding in transfer-encoding"))
               (unless (string-equal "chunked" (car (last codings)))
                 (refuse "transfer-encoding does not end in chunked"))
               (when (> (count "chunked" codings :test #'string-equal) 1)
                 (refuse "chunked applied more than once in transfer-encoding"))
               (when (rest codings)
                 (refuse "unsupported transfer coding in transfer-encoding" 501))
               (values :chunked nil)))
            (cl
             ;; RFC 9112 §6.3: a repeated field is refused even with equal
             ;; values (#114); a list in one field must agree.
             (when (rest cl)
               (refuse "repeated content-length field"))
             (let ((lengths (mapcar (lambda (e)
                                      (unless (and (plusp (length e))
                                                   (every (lambda (c) (char<= #\0 c #\9)) e))
                                        (refuse "bad content-length"))
                                      (parse-integer e))
                                    (%list-elements cl))))
               (unless (every (lambda (n) (= n (first lengths))) lengths)
                 (refuse "differing content-length values"))
               (values :length (first lengths))))
            (t (values :none nil))))))

;;; --- Body input streams ----------------------------------------------------

(defclass %framed-input-stream (binary-body-stream)
  ((source :initarg :source :reader %framed-source)
   (remaining :initarg :remaining :initform 0 :accessor %framed-remaining
              :documentation "Octets the current chunk or body still owes.")
   (chunked-p :initarg :chunked-p :initform nil :reader %framed-chunked-p)
   (line-limit :initarg :line-limit :initform 0 :reader %framed-line-limit
               :documentation "Most octets of one chunk-size line or of the trailers.")
   (line-octets :initform 0 :accessor %framed-line-octets
                :documentation "Octets read so far of the current line or trailers.")
   (state :initarg :state :accessor %framed-state
          :documentation ":DATA, :CHUNK-HEAD, :EOF or :BROKEN."))
  (:documentation "A request body read off SOURCE: a counted body, or chunked.
    Never reads SOURCE past the body; CLOSE leaves SOURCE open."))

(defun %body-fail (s message)
  (setf (%framed-state s) :broken)
  (error 'bad-request-body :message message))

(defun %body-octet (s)
  (or (read-byte (%framed-source s) nil nil)
      (%body-fail s "EOF inside request body")))

(defun %line-octet (s)
  "One octet of a chunk-size line or of the trailers, within the line limit."
  (when (>= (%framed-line-octets s) (%framed-line-limit s))
    (%body-fail s "chunk-size line or trailers too long"))
  (incf (%framed-line-octets s))
  (%body-octet s))

(defun %hex-digit-value (octet)
  "The value of the hex digit OCTET (0-9 A-F a-f), or NIL."
  (cond ((<= 48 octet 57) (- octet 48))
        ((<= 65 octet 70) (- octet 55))
        ((<= 97 octet 102) (- octet 87))))

(defun %expect-lf (s)
  (unless (= 10 (%line-octet s))
    (%body-fail s "bad line end in chunked body")))

(defun %skip-to-line-end (s)
  "Skip octets up to and including the next CRLF."
  (loop for octet = (%line-octet s)
        until (= octet 13)
        when (= octet 10) do (%body-fail s "bare LF in chunked body"))
  (%expect-lf s))

(defun %read-chunk-size (s)
  "Read a chunk-size line (hex size, extensions ignored) → the size."
  (setf (%framed-line-octets s) 0)
  (let ((size 0) (digits 0))
    (loop
      (let* ((octet (%line-octet s))
             (digit (%hex-digit-value octet)))
        (cond (digit
               (when (> (incf digits) 16)
                 (%body-fail s "chunk size too long"))
               (setf size (+ (* size 16) digit)))
              ((zerop digits)
               (%body-fail s "bad chunk size"))
              ((= octet 13)
               (%expect-lf s)
               (return size))
              ((member octet '(59 32 9))  ; chunk-ext, BWS
               (%skip-to-line-end s)
               (return size))
              (t (%body-fail s "bad chunk size")))))))

(defun %skip-trailers (s)
  "Read trailer lines up to and including the empty line, dropping them."
  (setf (%framed-line-octets s) 0)
  (loop
    (let ((octet (%line-octet s)))
      (cond ((= octet 13) (%expect-lf s) (return))
            ((= octet 10) (%body-fail s "bare LF in chunked trailers"))
            (t (%skip-to-line-end s))))))

(defun %body-ready-p (s)
  "True when an octet of data is owed; NIL at the end of the body."
  (loop
    (ecase (%framed-state s)
      (:eof (return nil))
      (:broken (error 'bad-request-body :message "request body already refused"))
      (:data
       (cond ((plusp (%framed-remaining s)) (return t))
             ((%framed-chunked-p s)
              (progn
                (unless (= 13 (%body-octet s))
                  (%body-fail s "no CRLF after chunk data"))
                (setf (%framed-line-octets s) 0))
              (%expect-lf s)
              (setf (%framed-state s) :chunk-head))
             (t (setf (%framed-state s) :eof))))
      (:chunk-head
       (let ((size (%read-chunk-size s)))
         (cond ((zerop size)
                (%skip-trailers s)
                (setf (%framed-state s) :eof))
               (t (setf (%framed-remaining s) size
                        (%framed-state s) :data))))))))

(defmethod trivial-gray-streams:stream-read-byte ((s %framed-input-stream))
  (if (%body-ready-p s)
      (prog1 (%body-octet s)
        (decf (%framed-remaining s)))
      :eof))

(defmethod trivial-gray-streams:stream-read-sequence
    ((s %framed-input-stream) seq start end &key)
  ;; Fills across chunks until END or the end of the body.
  (let ((pos start)
        (end (or end (length seq))))
    (loop while (and (< pos end) (%body-ready-p s))
          do (let* ((want (+ pos (min (- end pos) (%framed-remaining s))))
                    (got (read-sequence seq (%framed-source s) :start pos :end want)))
               (decf (%framed-remaining s) (- got pos))
               (when (< got want)
                 (%body-fail s "EOF inside request body"))
               (setf pos got)))
    pos))

(defvar *max-chunk-line-octets* 8192
  "Default for MAKE-CHUNKED-INPUT-STREAM's :MAX-LINE-OCTETS: the most octets a
   chunk-size line (extensions and CRLF included) or the trailer section (its
   final CRLF included) may take.")

(defun make-chunked-input-stream (stream &key (max-line-octets *max-chunk-line-octets*))
  "Binary input stream of the chunked body read off STREAM (RFC 9112 §7.1):
sizes in hex, extensions ignored, trailers read and dropped. EOF after the
last chunk's final CRLF, with STREAM left right there. CLOSE leaves STREAM
open. Bad syntax, EOF, or a chunk-size line or trailer section over
MAX-LINE-OCTETS signals BAD-REQUEST-BODY."
  (check-type max-line-octets (integer 1))
  (make-instance '%framed-input-stream :source stream :state :chunk-head :chunked-p t
                                       :line-limit max-line-octets))

(defun make-content-length-input-stream (stream length)
  "Binary input stream of exactly LENGTH octets read off STREAM, then EOF.
CLOSE leaves STREAM open. EOF before LENGTH signals BAD-REQUEST-BODY."
  (check-type length (integer 0))
  (make-instance '%framed-input-stream :source stream :state :data :remaining length))

;;; --- Field encoding --------------------------------------------------------

(defun %octet-buffer ()
  (make-array 128 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))

(defun %put-string (out string)
  "Append STRING's character codes (all below 256) to the octet vector OUT."
  (loop for c across string do (vector-push-extend (char-code c) out)))

(defun %put-crlf (out)
  (vector-push-extend 13 out)
  (vector-push-extend 10 out))

(defun %value-string-p (string)
  (every (lambda (c)
           (let ((code (char-code c)))
             (and (< code 256) (%value-octet-p code))))
         string))

(defun %put-field (out name value)
  "Append the field line NAME: VALUE CRLF to OUT, after checking both."
  (let ((name (typecase name
                (keyword (string-downcase (symbol-name name)))
                (string name)
                (t (error 'http-protocol-error
                          :message "header field name is not a string or keyword")))))
    (unless (and (plusp (length name))
                 (every (lambda (c)
                          (let ((code (char-code c)))
                            (and (< code 256) (%tchar-octet-p code))))
                        name))
      (error 'http-protocol-error :message "bad header field name"))
    (let ((value (let ((*print-base* 10) (*print-radix* nil))
                   (princ-to-string value))))
      (unless (%value-string-p value)
        ;; NAME passed the token check; the value is never printed.
        (error 'http-protocol-error
               :message (format nil "bad character in header field ~A" name)))
      (%put-string out name)
      (%put-string out ": ")
      (%put-string out value)
      (%put-crlf out))))

;;; --- Chunked output --------------------------------------------------------

(defclass %chunked-output-stream (trivial-gray-streams:fundamental-binary-output-stream)
  ((sink :initarg :sink :reader %chunked-sink)
   (buffer :initarg :buffer :reader %chunked-buffer)
   (fill-count :initform 0 :accessor %chunked-fill)
   (trailers :initarg :trailers :initform nil :accessor chunked-output-stream-trailers
             :documentation "Trailer fields (NAME . VALUE) written by CLOSE.")
   (closed-p :initform nil :accessor %chunked-closed-p)
   ;; CCL's default Gray stream stays open after CLOSE.
   #+ccl (open-p :initform t :reader open-stream-p))
  (:documentation "Chunked body (RFC 9112 §7.1) written to SINK."))

(setf (documentation 'chunked-output-stream-trailers 'function)
      "The trailers (NAME . VALUE) a chunked output stream writes on CLOSE. SETF-able.")

(defmethod stream-element-type ((s %chunked-output-stream))
  '(unsigned-byte 8))

(defun %emit-chunk (s)
  "Write the buffered octets as one chunk; nothing when the buffer is empty."
  (let ((n (%chunked-fill s))
        (sink (%chunked-sink s)))
    (when (plusp n)
      (let ((head (%octet-buffer)))
        (%put-string head (format nil "~(~X~)" n))
        (%put-crlf head)
        (write-sequence head sink))
      (write-sequence (%chunked-buffer s) sink :end n)
      (write-sequence (load-time-value
                       (make-array 2 :element-type '(unsigned-byte 8)
                                     :initial-contents '(13 10))
                       t)
                      sink)
      (setf (%chunked-fill s) 0))))

(defun %check-writable (s)
  (when (%chunked-closed-p s)
    (error 'http-protocol-error :message "chunked output stream is closed")))

(defmethod trivial-gray-streams:stream-write-byte ((s %chunked-output-stream) byte)
  (%check-writable s)
  (let ((buffer (%chunked-buffer s)))
    (setf (aref buffer (%chunked-fill s)) byte)
    (when (= (incf (%chunked-fill s)) (length buffer))
      (%emit-chunk s)))
  byte)

(defmethod trivial-gray-streams:stream-write-sequence
    ((s %chunked-output-stream) seq start end &key)
  (%check-writable s)
  (let* ((buffer (%chunked-buffer s))
         (size (length buffer))
         (end (or end (length seq))))
    (loop with pos = start
          while (< pos end)
          do (let ((n (min (- end pos) (- size (%chunked-fill s)))))
               (replace buffer seq :start1 (%chunked-fill s) :start2 pos :end2 (+ pos n))
               (incf pos n)
               (when (= (incf (%chunked-fill s) n) size)
                 (%emit-chunk s)))))
  seq)

(defmethod trivial-gray-streams:stream-finish-output ((s %chunked-output-stream))
  (unless (%chunked-closed-p s)
    (%emit-chunk s)
    (finish-output (%chunked-sink s)))
  nil)

(defmethod trivial-gray-streams:stream-force-output ((s %chunked-output-stream))
  (unless (%chunked-closed-p s)
    (%emit-chunk s)
    (force-output (%chunked-sink s)))
  nil)

(defmethod close ((s %chunked-output-stream) &key abort)
  (unless (%chunked-closed-p s)
    (unless abort
      ;; Trailers checked before any octet of the end goes out.
      (let ((tail (%octet-buffer)))
        (%put-string tail "0")
        (%put-crlf tail)
        (loop for (name . value) in (chunked-output-stream-trailers s)
              do (%put-field tail name value))
        (%put-crlf tail)
        (%emit-chunk s)
        (write-sequence tail (%chunked-sink s))
        (finish-output (%chunked-sink s))))
    (setf (%chunked-closed-p s) t)
    #+ccl (setf (slot-value s 'open-p) nil))
  (call-next-method)
  t)

(defun make-chunked-output-stream (stream &key trailers (buffer-size *http-stream-buffer-size*))
  "Binary output stream writing a chunked body to STREAM. Octets are buffered;
a chunk (lower-case hex size) goes out when BUFFER-SIZE octets are buffered
and on FINISH-OUTPUT / FORCE-OUTPUT (which then flush STREAM), never empty.
CLOSE writes the last chunk, TRAILERS (see CHUNKED-OUTPUT-STREAM-TRAILERS)
and the final CRLF, finishes STREAM and leaves it open; CLOSE :ABORT T drops
the buffer and writes nothing more."
  (check-type buffer-size (integer 1))
  (make-instance '%chunked-output-stream
                 :sink stream
                 :trailers trailers
                 :buffer (make-array buffer-size :element-type '(unsigned-byte 8))))

;;; --- Response head ---------------------------------------------------------

(defun %reason-phrase (status)
  "RFC 9110 §15 reason phrase (plus RFC 6585's) for STATUS, or NIL."
  (case status
    (100 "Continue") (101 "Switching Protocols")
    (200 "OK") (201 "Created") (202 "Accepted")
    (203 "Non-Authoritative Information") (204 "No Content")
    (205 "Reset Content") (206 "Partial Content")
    (300 "Multiple Choices") (301 "Moved Permanently") (302 "Found")
    (303 "See Other") (304 "Not Modified") (305 "Use Proxy")
    (307 "Temporary Redirect") (308 "Permanent Redirect")
    (400 "Bad Request") (401 "Unauthorized") (402 "Payment Required")
    (403 "Forbidden") (404 "Not Found") (405 "Method Not Allowed")
    (406 "Not Acceptable") (407 "Proxy Authentication Required")
    (408 "Request Timeout") (409 "Conflict") (410 "Gone")
    (411 "Length Required") (412 "Precondition Failed")
    (413 "Content Too Large") (414 "URI Too Long")
    (415 "Unsupported Media Type") (416 "Range Not Satisfiable")
    (417 "Expectation Failed") (421 "Misdirected Request")
    (422 "Unprocessable Content") (426 "Upgrade Required")
    (428 "Precondition Required") (429 "Too Many Requests")
    (431 "Request Header Fields Too Large")
    (500 "Internal Server Error") (501 "Not Implemented")
    (502 "Bad Gateway") (503 "Service Unavailable")
    (504 "Gateway Timeout") (505 "HTTP Version Not Supported")
    (511 "Network Authentication Required")))

(defun write-response-head (stream status headers &key (version :http/1.1) reason)
  "Write the response head to the binary STREAM: status line, each field of
HEADERS ((NAME . VALUE); keyword names lower-cased, values PRINCed) and the
empty line. REASON defaults to the RFC 9110 phrase, else empty. No flush.
STATUS outside 100-999 is a TYPE-ERROR; a bad name or value is an
HTTP-PROTOCOL-ERROR, both before any octet is written."
  (check-type status (integer 100 999))
  (check-type version (member :http/1.0 :http/1.1))
  (check-type reason (or null string))
  (let ((reason (or reason (%reason-phrase status) ""))
        (out (%octet-buffer)))
    (unless (%value-string-p reason)
      (error 'http-protocol-error :message "bad character in reason phrase"))
    (%put-string out (format nil "HTTP/~A ~D " (if (eq version :http/1.0) "1.0" "1.1") status))
    (%put-string out reason)
    (%put-crlf out)
    (loop for (name . value) in headers
          do (%put-field out name value))
    (%put-crlf out)
    (write-sequence out stream)
    nil))
