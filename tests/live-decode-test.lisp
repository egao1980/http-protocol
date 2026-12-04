(in-package #:http-protocol/tests)

;;; http-protocol#47: a gzip'd text/event-stream must reach the application
;;; one flushed block at a time. The paced source hands out one compressed
;;; block per event and signals WOULD-BLOCK on any read past it, so a layer
;;; that waits for a full buffer fails here instead of hanging.

(defun %headers (&rest pairs)
  (let ((h (make-hash-table :test #'equal)))
    (loop for (k v) on pairs by #'cddr do (setf (gethash k h) v))
    h))

(defun %read-event (stream event)
  "Read EVENT's length with READ-BYTE, the way a line reader does."
  (coerce (loop repeat (length event) collect (read-byte stream))
          '(simple-array (unsigned-byte 8) (*))))

(defun %paced-through-wrapper (coding fixture)
  (let* ((source (compression-protocol/testing:make-paced-source
                  (compression-protocol/testing:flushed-chunks fixture)))
         (app (wrap-response-body-stream
               source (%headers "content-encoding" coding)))
         (events compression-protocol/testing:*paced-events*))
    (loop for event in events
          for n from 1
          do (ok (equalp (%read-event app event) event)
                 (format nil "~A event ~D via READ-BYTE before the next block" coding n))
             (ok (not (listen app)) "LISTEN is false while the server pauses")
             (compression-protocol/testing:release-chunk source))
    (ok (eq :eof (read-byte app nil :eof)) "EOF at the real end")))

(deftest wrapped-gzip-body-streams-each-flushed-block
  (%paced-through-wrapper "gzip" :gzip)
  (%paced-through-wrapper "deflate" :zlib))

(deftest wrapped-body-read-available-passes-blocks-through
  (let* ((source (compression-protocol/testing:make-paced-source
                  (compression-protocol/testing:flushed-chunks :gzip)))
         (app (wrap-response-body-stream
               source (%headers "content-encoding" "gzip")))
         (pooled (http-protocol::make-pooled-body-stream app)))
    (dolist (event compression-protocol/testing:*paced-events*)
      (ok (equalp (compression-protocol/testing:read-available-octets pooled) event))
      (compression-protocol/testing:release-chunk source))
    (ok (zerop (length (compression-protocol/testing:read-available-octets pooled))))
    (ok (http-protocol::pooled-stream-released-p pooled) "released at EOF")))

(deftest wrapped-identity-body-takes-what-is-ready
  (let* ((chunks (list (coerce #(1 2 3) '(simple-array (unsigned-byte 8) (*)))
                       (coerce #(4) '(simple-array (unsigned-byte 8) (*)))))
         (source (compression-protocol/testing:make-paced-source chunks))
         (app (wrap-response-body-stream source (%headers))))
    (ok (equalp (%read-event app #(1 2 3)) #(1 2 3))
        "a source with LISTEN is not read to a full buffer")
    (compression-protocol/testing:release-chunk source)
    (ok (= 4 (read-byte app)))
    (ok (eq :eof (read-byte app nil :eof)))))
