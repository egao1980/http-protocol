(in-package #:http-protocol/tests)

;;; http-protocol#47: a body must reach the application as it arrives. The paced
;;; source hands out one block per event and signals WOULD-BLOCK on any read past
;;; it, so a layer that waits for a full buffer fails here instead of hanging.
;;; The same with gzip and deflate: http-encoding-chipz, tests/live-decode-test.lisp.

(defun %headers (&rest pairs)
  (let ((h (make-hash-table :test #'equal)))
    (loop for (k v) on pairs by #'cddr do (setf (gethash k h) v))
    h))

(defun %read-event (stream event)
  "Read EVENT's length with READ-BYTE, the way a line reader does."
  (coerce (loop repeat (length event) collect (read-byte stream))
          '(simple-array (unsigned-byte 8) (*))))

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
