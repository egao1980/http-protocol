(in-package #:http-protocol)

;;; Fixed-size buffered binary input — memory-bounded, high throughput.
;;; Peak extra memory ≈ BUFFER-SIZE (not body size).

(defvar *http-stream-buffer-size* 65536
  "Default buffer size (octets) for HTTP body Gray streams.")

(defclass buffered-binary-input-stream
    (trivial-gray-streams:fundamental-binary-input-stream)
  ((source :initarg :source :reader buffered-stream-source
           :documentation "Underlying binary input stream.")
   (buffer :initarg :buffer :reader buffered-stream-buffer)
   (start :initform 0 :accessor buffered-stream-start)
   (end :initform 0 :accessor buffered-stream-end)
   (eof :initform nil :accessor buffered-stream-eof-p)
   (close-source-p :initarg :close-source-p :initform t
                   :reader buffered-stream-close-source-p)))

;; CL:STREAM-ELEMENT-TYPE has no default for binary Gray streams on SBCL:
;; without this, a consumer asking "characters or octets?" (llm-protocol-openai
;; reading an error body) gets NO-APPLICABLE-METHOD.
(defmethod stream-element-type ((s buffered-binary-input-stream))
  '(unsigned-byte 8))

;; Same gap for CL:LISTEN and CL:CLEAR-INPUT: SBCL's STREAM-LISTEN and
;; STREAM-CLEAR-INPUT defaults are on character streams only.
(defmethod trivial-gray-streams:stream-listen ((s buffered-binary-input-stream))
  "True when an octet can be read without blocking: one is buffered, or the
   source has one. False at EOF and once closed, as CL:LISTEN specifies."
  (and (open-stream-p s)
       (or (< (buffered-stream-start s) (buffered-stream-end s))
           (and (not (buffered-stream-eof-p s))
                (listen (buffered-stream-source s))))))

(defmethod trivial-gray-streams:stream-clear-input ((s buffered-binary-input-stream))
  "No-op, like SBCL's default for character streams: a body is not
   interactive, and dropping buffered octets would only lose body data."
  nil)

(defun make-buffered-binary-input-stream
    (source &key (buffer-size *http-stream-buffer-size*) (close-source-p t))
  "Wrap SOURCE in a binary input stream that refills a fixed BUFFER-SIZE buffer.
   SOURCE must be a binary input stream. Does not copy the full body into memory."
  (check-type source stream)
  (assert (plusp buffer-size) (buffer-size) "buffer-size must be positive")
  (make-instance 'buffered-binary-input-stream
                 :source source
                 :buffer (make-array buffer-size :element-type '(unsigned-byte 8))
                 :close-source-p close-source-p))

;;; STREAM-READ-AVAILABLE (SOURCE BUFFER) is compression-protocol's generic,
;;; imported and exported here: fill BUFFER from 0 with what SOURCE has
;;; ready, blocking for the first octet only; 0 only at EOF. A full
;;; READ-SEQUENCE would wait for BUFFER-SIZE octets, which holds back a
;;; flushed block (SSE, gzip'd SSE: http-protocol#47) and deadlocks duplex
;;; bodies (gRPC bidi) whose peer waits for us first. Its method for streams
;;; takes the first octet, then what LISTEN reports (READ-SEQUENCE for
;;; regular files and Gray streams without LISTEN). Backends' body streams,
;;; the body pipe, this wrapper and the Content-Encoding decoders specialize it.

(defmethod stream-read-available ((source http-body-pipe) buffer)
  (let ((b (read-byte source nil :eof)))
    (if (eq b :eof)
        0
        (progn
          (setf (aref buffer 0) b)
          (http-body-pipe-read-available source buffer 1 (length buffer))))))

(defun %buffered-refill (s)
  (when (buffered-stream-eof-p s)
    (return-from %buffered-refill 0))
  (let* ((buf (buffered-stream-buffer s))
         (n (stream-read-available (buffered-stream-source s) buf)))
    (setf (buffered-stream-start s) 0
          (buffered-stream-end s) n)
    (when (zerop n)
      (setf (buffered-stream-eof-p s) t))
    n))

(defmethod stream-read-available ((s buffered-binary-input-stream) buffer)
  "What is buffered, else one refill: a wrapper over this one (a pooled body,
   another buffered stream) passes each block through as it arrives."
  (let ((end (length buffer)))
    (cond ((zerop end) 0)
          ((and (>= (buffered-stream-start s) (buffered-stream-end s))
                (zerop (%buffered-refill s)))
           0)
          (t
           (let* ((start (buffered-stream-start s))
                  (n (min end (- (buffered-stream-end s) start))))
             (replace buffer (buffered-stream-buffer s)
                      :end1 n :start2 start :end2 (+ start n))
             (incf (buffered-stream-start s) n)
             n)))))

(defmethod stream-read-available ((s octet-input-stream) buffer)
  (read-sequence buffer s))

(defmethod trivial-gray-streams:stream-read-byte ((s buffered-binary-input-stream))
  (when (>= (buffered-stream-start s) (buffered-stream-end s))
    (when (zerop (%buffered-refill s))
      (return-from trivial-gray-streams:stream-read-byte :eof)))
  (let ((i (buffered-stream-start s)))
    (prog1 (aref (buffered-stream-buffer s) i)
      (setf (buffered-stream-start s) (1+ i)))))

(defmethod trivial-gray-streams:stream-read-sequence
    ((s buffered-binary-input-stream) seq start end &key)
  (let ((pos start))
    (loop while (< pos end)
          do (when (>= (buffered-stream-start s) (buffered-stream-end s))
               (when (zerop (%buffered-refill s))
                 (return)))
             (let* ((avail (- (buffered-stream-end s) (buffered-stream-start s)))
                    (need (- end pos))
                    (n (min avail need))
                    (src-start (buffered-stream-start s)))
               (replace seq (buffered-stream-buffer s)
                        :start1 pos :end1 (+ pos n)
                        :start2 src-start :end2 (+ src-start n))
               (incf pos n)
               (incf (buffered-stream-start s) n)))
    pos))

(defmethod close ((s buffered-binary-input-stream) &key abort)
  (declare (ignore abort))
  (when (open-stream-p s)
    (when (buffered-stream-close-source-p s)
      (ignore-errors (close (buffered-stream-source s))))
    (call-next-method)))

(defun copy-stream (input output &key (buffer-size *http-stream-buffer-size*))
  "Copy INPUT to OUTPUT using a fixed BUFFER-SIZE scratch vector. Returns octet count."
  (let ((buf (make-array buffer-size :element-type '(unsigned-byte 8)))
        (total 0))
    (loop for n = (read-sequence buf input)
          while (plusp n)
          do (write-sequence buf output :end n)
             (incf total n))
    total))
