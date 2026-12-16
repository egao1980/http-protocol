(in-package #:http-protocol/tests)

(defun %bytes (s)
  (map '(simple-array (unsigned-byte 8) (*)) #'char-code s))

(deftest coerce-to-octets-utf8
  (ok (equalp (babel:string-to-octets "hi" :encoding :utf-8)
              (coerce-to-octets "hi")))
  (let ((em (string (code-char 8212))))
    (ok (equalp (babel:string-to-octets em :encoding :utf-8)
                (coerce-to-octets em)))
    (ok (signals (map '(simple-array (unsigned-byte 8) (*)) #'char-code em)
                 'type-error))))

(deftest normalize-and-parse
  (ok (eq (normalize-content-coding "gzip") :gzip))
  (ok (eq (normalize-content-coding :x-gzip) :gzip))
  (ok (eq (normalize-content-coding "BR") :br))
  (ok (eq (normalize-content-coding "x-snappy") :snappy))
  (ok (equal (parse-content-encoding "gzip, deflate, br")
             '(:gzip :deflate :br)))
  (ok (equal (parse-content-encoding "zstd, snappy")
             '(:zstd :snappy)))
  (ok (equal (parse-content-encoding "gzip;q=1.0, identity;q=0.5")
             '(:gzip :identity))))

(deftest identity
  (let ((raw (%bytes "plain")))
    (ok (equalp raw (decode-content-coding :identity raw)))
    (ok (equalp raw (encode-content-coding :identity raw))))
  (with-open-stream (in (make-octet-input-stream (%bytes "stream")))
    (ok (eq in (decode-content-coding :identity in)))))

(deftest unsupported-without-backend
  ;; :compress is never a backend; :gzip errors if chipz backend not loaded.
  (ok (signals (decode-content-coding :compress (%bytes "x"))
               'unsupported-content-coding)))

(deftest coding-system-map
  (ok (equal (cdr (assoc :gzip *content-coding-systems*)) "http-encoding-chipz"))
  (ok (equal (cdr (assoc :br *content-coding-systems*)) "http-encoding-brotli"))
  (ok (equal (cdr (assoc :zstd *content-coding-systems*)) "http-encoding-zstd"))
  (ok (equal (cdr (assoc :snappy *content-coding-systems*)) "http-encoding-snappy")))

(deftest missing-coding-is-probed-once
  "A miss used to be re-probed (ASDF lookup + LOAD-SYSTEM) on every request."
  (let ((http-protocol::*coding-availability* (make-hash-table :test #'eq))
        (probes 0)
        (orig (fdefinition 'http-protocol::%probe-coding)))
    (unwind-protect
         (progn
           (setf (fdefinition 'http-protocol::%probe-coding)
                 (lambda (c) (declare (ignore c)) (incf probes) nil))
           (ng (content-coding-supported-p :snappy))
           (ng (content-coding-supported-p :snappy))
           (ok (= 1 probes)))
      (setf (fdefinition 'http-protocol::%probe-coding) orig))))

(deftest coding-probe-is-serialised-across-threads
  "Worker threads making their first request at once used to probe (ASDF
find-system / load-system) concurrently; ASDF is not thread-safe."
  (let ((table (make-hash-table :test #'eq))
        (probes 0)
        (inside 0)
        (overlap nil)
        (count-lock (stack-concurrency:make-lock :name "probe count"))
        (orig (fdefinition 'http-protocol::%probe-coding)))
    (unwind-protect
         (progn
           (setf (fdefinition 'http-protocol::%probe-coding)
                 (lambda (c)
                   (declare (ignore c))
                   (stack-concurrency:with-lock (count-lock)
                     (incf probes)
                     (when (plusp (incf inside)) (when (> inside 1) (setf overlap t))))
                   (sleep 0.05)
                   (stack-concurrency:with-lock (count-lock) (decf inside))
                   nil))
           (mapc #'stack-concurrency:join-thread
                 (loop repeat 8
                       collect (stack-concurrency:make-thread
                                (lambda ()
                                  (let ((http-protocol::*coding-availability* table))
                                    (content-coding-supported-p :snappy)))))))
      (setf (fdefinition 'http-protocol::%probe-coding) orig))
    (ok (not overlap) "no two probes at once")
    (ok (= 1 probes) "probed once")))

(deftest broken-system-definition-is-not-signalled
  "FIND-SYSTEM itself can signal (a broken .asd); the soft-load must not."
  (let ((asdf:*system-definition-search-functions*
          (cons (lambda (name)
                  (when (equal name "zz-http-protocol-broken")
                    (error "broken .asd")))
                asdf:*system-definition-search-functions*)))
    (ok (null (http-protocol:try-load-http-system "zz-http-protocol-broken")))))

(deftest optional-http-systems
  (ok (eq t (http-protocol:try-load-http-system "http-protocol")))
  (ok (null (http-protocol:try-load-http-system "zz-http-protocol-absent"))))

(deftest nested-asdf-operate-detected
  "Soft-load sees an action ASDF is visiting (issue #66). ASDF/SESSION is
ASDF 3.3+ (ECL bundles an older ASDF), so it is looked up at run time."
  (if (null (find-package :asdf/session))
      (skip "ASDF before 3.3: no ASDF/SESSION")
      (let ((op (asdf:make-operation 'asdf:test-op))
            (sys (asdf:find-system "http-protocol")))
        (uiop:symbol-call
         :asdf/session '#:call-with-asdf-session
         (lambda ()
           (ok (not (http-protocol::%nested-asdf-operate-p)) "fresh session: idle")
           (uiop:symbol-call
            :asdf/action '#:call-while-visiting-action op sys
            (lambda ()
              (ok (http-protocol::%nested-asdf-operate-p) "inside test-op")))
           (ok (not (http-protocol::%nested-asdf-operate-p)) "after the visit"))
         :override t))))
