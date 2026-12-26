(in-package #:http-protocol)

;;; HTTP Content-Encoding protocol (RFC 9110 §8.4).
;;; Distinct from cl-mime DECODE-CONTENT / ENCODE-CONTENT (CTE).
;;;
;;; Backends (separate packages, event-backend pattern):
;;;   http-encoding-chipz   — :gzip :deflate
;;;   http-encoding-brotli  — :br     (soft; needs cl-stack-brotli natives)
;;;   http-encoding-zstd    — :zstd   (soft; needs cl-stack-zstd natives)
;;;   http-encoding-snappy  — :snappy (soft; needs cl-stack-snappy natives; raw)
;;;
;;; No plugin registry: load the ASDF system; methods appear. The probe
;;; checks *content-coding-systems* only for loaded backends (it never
;;; loads ASDF at request time). TRY-LOAD-HTTP-SYSTEM remains for backends'
;;; explicit optional systems.

(defparameter *content-coding-systems*
  '((:gzip . "http-encoding-chipz")
    (:deflate . "http-encoding-chipz")
    (:br . "http-encoding-brotli")
    (:zstd . "http-encoding-zstd")
    (:snappy . "http-encoding-snappy"))
  "Alist coding → ASDF system that specializes DECODE/ENCODE-CONTENT-CODING.")

(defvar *warned-missing-overlays* nil)
(defvar *coding-availability* (make-hash-table :test #'eq)
  "Probe results: coding → T, or :UNAVAILABLE. A miss is cached too, so an
absent or unloaded backend is not probed on every request.")

(defvar *coding-probe-guard* (stack-concurrency:make-recursive-lock :name "http content-coding probe")
  "Guards *CODING-AVAILABILITY* and the probe: ASDF (FIND-SYSTEM, LOAD-SYSTEM)
is not thread-safe, and the first request may come from several threads.")

(defun normalize-content-coding (coding)
  "Return a keyword coding (:gzip :deflate :br :zstd :snappy :identity) or NIL if blank."
  (etypecase coding
    (null nil)
    (keyword
     (case coding
       ((:gzip :x-gzip) :gzip)
       ((:deflate :zlib) :deflate)
       ((:br :brotli) :br)
       ((:zstd :zstandard) :zstd)
       ((:snappy :x-snappy) :snappy)
       ((:identity) :identity)
       (otherwise coding)))
    (string
     (let ((s (string-downcase (string-trim '(#\Space #\Tab) coding))))
       (cond ((string= s "") nil)
             ((or (string= s "gzip") (string= s "x-gzip")) :gzip)
             ((or (string= s "deflate") (string= s "zlib")) :deflate)
             ((or (string= s "br") (string= s "brotli")) :br)
             ((or (string= s "zstd") (string= s "zstandard")) :zstd)
             ((or (string= s "snappy") (string= s "x-snappy")) :snappy)
             ((string= s "identity") :identity)
             (t (intern (string-upcase s) :keyword)))))
    (symbol (normalize-content-coding (string coding)))))

(defun parse-content-encoding (header)
  "Parse Content-Encoding / Accept-Encoding into coding keywords (header order).
   Accept-Encoding q-values ignored (presence only)."
  (when (null header)
    (return-from parse-content-encoding '()))
  (let ((s (etypecase header
             (string header)
             (symbol (string header)))))
    (loop for part in (uiop:split-string s :separator '(#\,))
          for token = (string-trim '(#\Space #\Tab) part)
          for coding-part = (subseq token 0 (or (position #\; token) (length token)))
          for coding = (normalize-content-coding (string-trim '(#\Space #\Tab) coding-part))
          when coding collect coding)))

(defun coerce-to-octets (input)
  "Coerce INPUT (octet vector or string) to a simple (unsigned-byte 8) vector."
  (etypecase input
    ((simple-array (unsigned-byte 8) (*)) input)
    ((vector (unsigned-byte 8))
     (make-array (length input) :element-type '(unsigned-byte 8) :initial-contents input))
    (string
     (encoding-protocol:encode-to-octets input :encoding :utf-8))))

;; Back-compat internal name used by around methods.
(defun %octet-vector (input) (coerce-to-octets input))

(defun %nested-asdf-operate-p ()
  "True when ASDF is visiting an action (soft-load must not nest).
ASDF 3.3 exports VISITING-ACTION-LIST from ASDF/SESSION; looked up at run
time so an older ASDF reads as idle."
  (let* ((pkg (find-package :asdf/session))
         (session-sym (and pkg (find-symbol "*ASDF-SESSION*" pkg)))
         (session (and session-sym (boundp session-sym) (symbol-value session-sym)))
         (visiting-sym (and pkg (find-symbol "VISITING-ACTION-LIST" pkg))))
    (and session visiting-sym (fboundp visiting-sym)
         (consp (ignore-errors (funcall visiting-sym session)))
         t)))

(defun try-load-http-system (name)
  "Load optional HTTP system NAME under the same lock as content-coding probes.
Return T if loaded, NIL if missing, broken, or a nested ASDF operation
would be needed. Call only with trusted system names. Content-coding probes
never call this; they only round-trip already loaded backends."
  (stack-concurrency:with-lock (*coding-probe-guard*)
    (handler-case
        (let ((sys (asdf:find-system name nil)))
          (cond ((null sys) nil)
                ((asdf:component-loaded-p sys) t)
                ((%nested-asdf-operate-p) nil)
                (t (asdf:load-system sys) t)))
      (error () nil))))

;; NOTINLINE: callers go through the function cell, so a test (or a
;; debugging session) can redefine it. ECL calls same-file functions directly.
(declaim (notinline %probe-coding))
(defun %probe-coding (coding)
  "True if backend for CODING is loaded and round-trips 4 bytes.
Never loads ASDF systems at request time: load the http-encoding-* backend
(or declare it as a dependency) to advertise CODING."
  (let* ((c (normalize-content-coding coding))
         (sys (cdr (assoc c *content-coding-systems*))))
    (and sys
         (%backend-loaded-p c)
         (handler-case
             (let* ((raw (make-array 4 :element-type '(unsigned-byte 8)
                                       :initial-contents '(1 2 3 4)))
                    (enc (encode-content-coding c raw))
                    (dec (decode-content-coding c enc)))
               (equalp raw dec))
           (error () nil)))))

(defun %backend-loaded-p (coding)
  "True when CODING's backend system has been loaded since it was probed."
  (let* ((name (cdr (assoc coding *content-coding-systems*)))
         (sys (and name (asdf:registered-system name))))
    (and sys (asdf:component-loaded-p sys))))

(defun %coding-available-p (coding)
  (let ((c (normalize-content-coding coding)))
    (stack-concurrency:with-lock (*coding-probe-guard*)
      (let ((cached (gethash c *coding-availability*)))
        (cond ((eq cached t) t)
              ;; Re-probe a miss only once its backend got loaded by someone.
              ((and (eq cached :unavailable) (not (%backend-loaded-p c))) nil)
              (t (let ((result (%probe-coding c)))
                   (setf (gethash c *coding-availability*) (if result t :unavailable))
                   result)))))))

(defun %warn-missing (coding)
  (unless (stack-concurrency:with-lock (*coding-probe-guard*)
            (or (member coding *warned-missing-overlays*)
                (progn (push coding *warned-missing-overlays*) nil)))
    (warn "Content-Encoding ~S unavailable (backend ~S not loaded); omitting from Accept-Encoding"
          coding
          (cdr (assoc coding *content-coding-systems*)))))

(defun content-coding-supported-p (coding)
  "True if we can decode (and encode) CODING."
  (let ((c (normalize-content-coding coding)))
    (case c
      (:identity t)
      ((:gzip :deflate :br :zstd :snappy) (%coding-available-p c))
      (otherwise nil))))

(defun available-content-codings (&key (warn nil))
  "Codings we can decode, preference order for Accept-Encoding. A coding
   whose backend is not loaded is left out; WARN T also warns once about it
   (#109: by default it is left out silently)."
  (let ((out '()))
    (dolist (c '(:gzip :deflate :br :zstd :snappy))
      (if (content-coding-supported-p c)
          (setf out (nconc out (list c)))
          (when warn (%warn-missing c))))
    out))

(defun default-accept-encoding (&key (as :string))
  "Default Accept-Encoding from available backends.
   AS :string → header value; :list → keyword list."
  (let ((codings (available-content-codings)))
    (ecase as
      (:list codings)
      (:string
       (format nil "~{~(~A~)~^,~}" codings)))))

(defun accept-encoding-header-value (spec)
  "Accept-Encoding value for SPEC, a request's :ACCEPT-ENCODING, or NIL to send
   none. SPEC: NIL; :DEFAULT or T (DEFAULT-ACCEPT-ENCODING); a string, sent as
   it is; a coding or a list of codings (keywords or names)."
  (cond ((null spec) nil)
        ((member spec '(:default t)) (default-accept-encoding))
        ((stringp spec) spec)
        (t (format nil "~{~(~A~)~^,~}"
                   (mapcar #'normalize-content-coding (uiop:ensure-list spec))))))

(defgeneric decode-content-coding (coding input &key)
  (:documentation
   "Decode HTTP Content-Encoding CODING over INPUT.
    Octets → octet vector; binary input stream → decompressing stream.
    Backends specialize on coding keywords.

    A decoding stream must stream live (http-protocol#47): a server that
    flushes one compressed block per event (gzip'd text/event-stream) and
    then waits must have that event reach the reader before it sends the
    next. So the stream:
    - pulls from INPUT with STREAM-READ-AVAILABLE: the first octet
      blocking, then only what is ready, never a full buffer;
    - specializes STREAM-READ-AVAILABLE to return what its ready input
      decodes to (a short read; 0 only at the real end), which
      WRAP-RESPONSE-BODY-STREAM's buffered wrapper calls on each refill;
    - answers CL:LISTEN true only when a decoded octet can be read without
      waiting;
    - keeps CL:READ-SEQUENCE semantics (fill the sequence or reach the end).
    gzip/deflate (compression-backend-chipz), br (cl-stack-brotli) and
    zstd (cl-stack-zstd) do this. snappy is a one-shot block format: its
    stream decodes once the whole body has arrived."))

(defgeneric encode-content-coding (coding input &key level quality)
  (:documentation
   "Encode INPUT with HTTP Content-Encoding CODING.
    Octets → octet vector; binary input stream → encoding stream.
    Backends specialize on coding keywords."))

(defmethod decode-content-coding :around (coding input &key)
  (let ((c (normalize-content-coding coding)))
    (cond ((null c)
           (if (streamp input) input (%octet-vector input)))
          (t (call-next-method c input)))))

(defmethod encode-content-coding :around (coding input &key level quality)
  (let ((c (normalize-content-coding coding)))
    (cond ((null c)
           (if (streamp input) input (%octet-vector input)))
          (t (call-next-method c input :level level :quality quality)))))

(defmethod decode-content-coding ((coding (eql :identity)) input &key)
  (if (streamp input) input (%octet-vector input)))

(defmethod encode-content-coding ((coding (eql :identity)) input &key level quality)
  (declare (ignore level quality))
  (if (streamp input) input (%octet-vector input)))

(defmethod decode-content-coding (coding input &key)
  (declare (ignore input))
  (error 'unsupported-content-coding :coding coding
         :message (format nil "no backend loaded for ~S (expected system ~S)"
                          coding
                          (cdr (assoc (normalize-content-coding coding)
                                      *content-coding-systems*)))))

(defmethod encode-content-coding (coding input &key level quality)
  (declare (ignore input level quality))
  (error 'unsupported-content-coding :coding coding
         :message (format nil "no backend loaded for ~S (expected system ~S)"
                          coding
                          (cdr (assoc (normalize-content-coding coding)
                                      *content-coding-systems*)))))

(defun make-decoding-stream (coding source)
  "Binary input stream decoding CODING from SOURCE (delegates to DECODE-CONTENT-CODING)."
  (check-type source stream)
  (decode-content-coding coding source))

(defun make-encoding-stream (coding source &key level quality)
  "Binary input stream encoding SOURCE with CODING (delegates to ENCODE-CONTENT-CODING)."
  (check-type source stream)
  (encode-content-coding coding source :level level :quality quality))

;;; A decoded body under a cap (#96): counts what the decoders give and
;;; signals HTTP-RESPONSE-TOO-LARGE past MAX-OCTETS, so a few KB that
;;; inflate to GBs stop at the cap.

(defclass capped-input-stream (trivial-gray-streams:fundamental-binary-input-stream)
  ((source :initarg :source :reader capped-stream-source)
   (limit :initarg :limit :reader capped-stream-limit)
   (count :initform 0 :accessor capped-stream-count)))

(defun %capped-count (s n)
  (let ((total (+ (capped-stream-count s) n))
        (limit (capped-stream-limit s)))
    (when (> total limit)
      (%response-too-large :max-response-body-octets limit
                           (format nil "decoded body over ~D octets" limit)))
    (setf (capped-stream-count s) total)
    n))

(defmethod stream-element-type ((s capped-input-stream))
  '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-listen ((s capped-input-stream))
  (and (open-stream-p s) (listen (capped-stream-source s))))

(defmethod trivial-gray-streams:stream-clear-input ((s capped-input-stream))
  nil)

(defmethod trivial-gray-streams:stream-read-byte ((s capped-input-stream))
  (let ((b (read-byte (capped-stream-source s) nil :eof)))
    (unless (eq b :eof)
      (%capped-count s 1))
    b))

(defmethod trivial-gray-streams:stream-read-sequence
    ((s capped-input-stream) seq start end &key)
  (let ((pos (read-sequence seq (capped-stream-source s) :start start :end end)))
    (%capped-count s (- pos start))
    pos))

(defmethod stream-read-available ((s capped-input-stream) buffer)
  (%capped-count s (stream-read-available (capped-stream-source s) buffer)))

(defmethod close ((s capped-input-stream) &key abort)
  (when (open-stream-p s)
    (ignore-errors (close (capped-stream-source s) :abort abort))
    (call-next-method)))

(defun %read-capped (stream max)
  "STREAM read to the end into a simple octet vector; past MAX octets
   HTTP-RESPONSE-TOO-LARGE (STREAM is a CAPPED-INPUT-STREAM)."
  (let ((out (make-array (min max 65536)
                         :element-type '(unsigned-byte 8)
                         :adjustable t :fill-pointer 0))
        (buf (make-array 65536 :element-type '(unsigned-byte 8))))
    (loop for n = (read-sequence buf stream)
          while (plusp n)
          do (let ((old (length out)))
               (when (> (+ old n) (array-dimension out 0))
                 (setf out (adjust-array out (max (+ old n) (* 2 old))
                                         :fill-pointer old)))
               (setf (fill-pointer out) (+ old n))
               (replace out buf :start1 old :end2 n)))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun decode-content-codings (codings input &key max-octets max-codings)
  "Apply CODINGS in reverse (wire order is outer-first) to INPUT (octets, a
   string or a binary input stream): → decoded octets, or a decoding stream
   for a stream.
   MAX-CODINGS: more than that many CODINGS signal HTTP-RESPONSE-TOO-LARGE
   (:MAX-CONTENT-CODINGS) before anything is decoded.
   MAX-OCTETS: more decoded octets than that signal HTTP-RESPONSE-TOO-LARGE
   (:MAX-RESPONSE-BODY-OCTETS) before they are kept; for a stream, when they
   are read. NIL (the default for both): no limit. Backends pass the
   client's limits (CLIENT-RESPONSE-LIMIT)."
  (when (and max-codings (> (length codings) max-codings))
    (%response-too-large :max-content-codings max-codings
                         (format nil "~D codings stacked on the body" (length codings))))
  (flet ((decode (input)
           (reduce (lambda (acc coding)
                     (decode-content-coding coding acc))
                   (reverse codings)
                   :initial-value input)))
    (cond ((null max-octets)
           (decode (if (streamp input) input (%octet-vector input))))
          ((streamp input)
           (make-instance 'capped-input-stream :source (decode input) :limit max-octets))
          (t
           (with-open-stream (s (make-instance 'capped-input-stream
                                               :source (decode (make-octet-input-stream
                                                                (%octet-vector input)))
                                               :limit max-octets))
             (%read-capped s max-octets))))))

(defun encode-content-codings (codings input &rest keys &key &allow-other-keys)
  "Apply CODINGS left-to-right (first coding is outermost on the wire)."
  (reduce (lambda (acc coding)
            (apply #'encode-content-coding coding acc keys))
          codings
          :initial-value (if (streamp input) input (%octet-vector input))))
