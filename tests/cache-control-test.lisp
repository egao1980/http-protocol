(in-package #:http-protocol/tests)

;;; Cache-Control (#107): PARSE-CACHE-CONTROL and RESPONSE-FRESHNESS,
;;; private-cache rules of RFC 9111 §4.2 / §5.2.

(defun %cc-response (&rest pairs)
  "An HTTP-RESPONSE with header PAIRS (name value ...)."
  (let ((ht (make-hash-table :test 'equal)))
    (loop for (name value) on pairs by #'cddr
          do (setf (gethash name ht) value))
    (make-instance 'http-response :status 200 :headers ht :body "")))

(deftest parse-cache-control-directives
  (ok (equal '(("max-age" . "60") ("public"))
             (parse-cache-control "max-age=60, public")))
  ;; Names are case-insensitive (downcased); arguments are kept as sent.
  (ok (equal '(("no-cache") ("max-age" . "5") ("x-ext" . "AbC"))
             (parse-cache-control "No-Cache,MAX-AGE=5 ,  X-Ext=AbC")))
  ;; Quoted arguments: quotes removed, a backslash escapes the next char,
  ;; a comma inside quotes does not split.
  (ok (equal '(("no-cache" . "set-cookie, x-a") ("ext" . "a\"b") ("private"))
             (parse-cache-control
              "no-cache=\"set-cookie, x-a\", ext=\"a\\\"b\", private")))
  ;; Empty list elements are skipped; NIL and "" give NIL.
  (ok (equal '(("public") ("max-age" . "1"))
             (parse-cache-control " , public,, max-age=1 ,")))
  (ok (null (parse-cache-control nil)))
  (ok (null (parse-cache-control ""))))

(deftest response-freshness-max-age-less-age
  (ok (eql 60 (response-freshness (%cc-response "cache-control" "max-age=60"))))
  (ok (eql 50 (response-freshness (%cc-response "cache-control" "public, max-age=60"
                                                "age" "10"))))
  ;; Older than max-age: 0, never negative.
  (ok (eql 0 (response-freshness (%cc-response "cache-control" "max-age=60"
                                               "age" "100"))))
  ;; A quoted max-age is accepted (RFC 9111 §5.2).
  (ok (eql 30 (response-freshness (%cc-response "cache-control" "max-age=\"30\"")))))

(deftest response-freshness-no-store-no-cache
  (ok (eql 0 (response-freshness (%cc-response "cache-control" "no-store, max-age=60"))))
  (ok (eql 0 (response-freshness (%cc-response "cache-control" "max-age=60, no-cache"))))
  (ok (eql 0 (response-freshness (%cc-response "cache-control" "No-Store"))))
  ;; A qualified no-cache names fields; the response itself stays fresh.
  (ok (eql 60 (response-freshness
               (%cc-response "cache-control" "no-cache=\"set-cookie\", max-age=60")))))

(deftest response-freshness-without-max-age
  (ok (null (response-freshness (%cc-response))))
  (ok (null (response-freshness (%cc-response "cache-control" "public"))))
  ;; s-maxage is for shared caches only (§5.2.2.10): a private cache ignores it.
  (ok (null (response-freshness (%cc-response "cache-control" "s-maxage=60"))))
  (ok (eql 10 (response-freshness (%cc-response "cache-control" "s-maxage=60, max-age=10")))))

(deftest response-freshness-invalid-values
  ;; §4.2.1: invalid freshness information is stale; the first of repeated
  ;; max-age directives counts.
  (ok (eql 0 (response-freshness (%cc-response "cache-control" "max-age=abc"))))
  (ok (eql 0 (response-freshness (%cc-response "cache-control" "max-age=-5"))))
  (ok (eql 0 (response-freshness (%cc-response "cache-control" "max-age"))))
  (ok (eql 5 (response-freshness (%cc-response "cache-control" "max-age=5, max-age=60"))))
  ;; §5.1: an invalid Age is ignored.
  (ok (eql 60 (response-freshness (%cc-response "cache-control" "max-age=60"
                                                "age" "soon"))))
  ;; §1.2.2: a delta-seconds too large to hold is 2^31.
  (ok (eql 2147483648
           (response-freshness (%cc-response "cache-control"
                                             "max-age=99999999999999999999")))))
