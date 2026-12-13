(in-package #:http-protocol/tests)

;;; MERGE-HEADERS (#82): client + request headers, as requests merges
;;; session and request headers. Python reference: fixtures/user-agent-python.sexp.

(deftest merge-headers-request-replaces-client
  (testing "same name, any case: the request value wins, once"
    (ok (equal '(("accept" . "a/b") ("user-agent" . "req/2"))
               (merge-headers '(("Accept" . "a/b") ("User-Agent" . "mine/1"))
                              '(("USER-AGENT" . "req/2"))))))
  (testing "client first, then request; names downcased"
    (ok (equal '(("x-a" . "1") ("x-b" . "2"))
               (merge-headers '(("X-A" . "1")) '((:x-b . "2")))))))

(deftest merge-headers-nil-removes
  (testing "a NIL request value removes the client header"
    (ok (equal '(("accept" . "a/b"))
               (merge-headers '(("Accept" . "a/b") ("User-Agent" . "mine/1"))
                              '(("user-agent" . nil))))))
  (testing "a NIL client value sends nothing"
    (ok (null (merge-headers '(("user-agent" . nil)) nil))))
  (testing "a request value replaces a NIL client value"
    (ok (equal '(("user-agent" . "req/2"))
               (merge-headers '(("user-agent" . nil))
                              '(("user-agent" . "req/2"))))))
  (testing ":keep-removed returns one (name . NIL) per removed name"
    (ok (equal '(("accept" . "a/b") ("user-agent"))
               (merge-headers '(("Accept" . "a/b") ("User-Agent" . "mine/1"))
                              '(("user-agent" . nil))
                              :keep-removed t)))
    (ok (equal '(("user-agent"))
               (merge-headers '(("user-agent" . nil)) nil :keep-removed t)))
    (ok (equal '(("user-agent" . "req/2"))
               (merge-headers '(("user-agent" . nil))
                              '(("user-agent" . "req/2"))
                              :keep-removed t)))))

(deftest merge-headers-values
  (testing "strings and SECRETs kept as they are, other values printed"
    (let* ((s (make-secret "Bearer t"))
           (out (merge-headers `(("authorization" . ,s)) '(("x-n" . 5)))))
      (ok (eq s (cdr (assoc "authorization" out :test #'string=))))
      (ok (equal "5" (cdr (assoc "x-n" out :test #'string=))))))
  (testing "repeated names within one list are all kept"
    (ok (equal '(("x-a" . "1") ("x-a" . "2"))
               (merge-headers nil '(("x-a" . "1") ("X-A" . "2"))))))
  (testing "the caller's lists are not changed"
    (let* ((c (list (cons "User-Agent" "mine/1")))
           (r (list (cons "user-agent" "req/2")))
           (cc (copy-tree c))
           (rc (copy-tree r)))
      (merge-headers c r)
      (ok (equal cc c))
      (ok (equal rc r)))))

(deftest merge-headers-python-parity
  (testing "User-Agent cases of requests: N of 7 agree"
    (let ((agree 0)
          (cases (getf (%ua-fixture) :cases)))
      (loop for (name client-ua request-ua sent) in cases
            for got = (%ua-values (merge-headers (%ua-headers client-ua)
                                                 (%ua-headers request-ua)))
            ;; :DEFAULT = requests sends its own; the merge sends none.
            for want = (if (equal sent '(:default)) '() sent)
            do (ok (equal want got) (format nil "~(~A~)" name))
               (when (equal want got) (incf agree)))
      (ok (= 7 (length cases)))
      (ok (= agree (length cases))))))
