(in-package #:http-protocol/tests)

;;; Response size limits (#96): HTTP-RESPONSE-TOO-LARGE, the four limit
;;; keys with their specials, CLIENT-RESPONSE-LIMIT, and the capped
;;; DECODE-CONTENT-CODINGS. Inputs stay small: a 256 KiB gzip bomb against
;;; a 1000-octet cap.

(defun %zeros (n)
  (make-array n :element-type '(unsigned-byte 8) :initial-element 0))

(defun %too-large-p (c name limit)
  (and (typep c 'http-response-too-large)
       (eq name (http-response-too-large-limit-name c))
       (eql limit (http-response-too-large-limit c))))

(defmacro %signalled (&body body)
  "The HTTP-RESPONSE-TOO-LARGE BODY signals, or :NONE."
  `(handler-case (progn ,@body :none)
     (http-response-too-large (c) c)))

(deftest response-too-large-condition
  (let ((c (make-condition 'http-response-too-large
                           :limit-name :max-response-body-octets
                           :limit 10 :detail "body over")))
    (ok (typep c 'http-protocol-error))
    (ok (eq :max-response-body-octets (http-response-too-large-limit-name c)))
    (ok (= 10 (http-response-too-large-limit c)))
    (ok (equal "body over" (http-response-too-large-detail c)))
    (ok (search "MAX-RESPONSE-BODY-OCTETS" (princ-to-string c)))))

(deftest response-limit-defaults
  (ok (= (* 1024 1024) *max-response-header-octets*))
  (ok (= 16 *max-interim-responses*))
  (ok (= (* 1024 1024 1024) *max-response-body-octets*))
  (ok (= 5 *max-content-codings*)))

(deftest client-response-limit-reads-defaults-then-specials
  (let ((plain (make-instance 'http-client))
        (limited (make-instance 'http-client
                            :defaults '(:max-response-body-octets 100
                                        :max-content-codings nil))))
    (ok (= (* 1024 1024 1024) (client-response-limit plain :max-response-body-octets)))
    (let ((*max-response-header-octets* 77))
      (ok (= 77 (client-response-limit plain :max-response-header-octets))
          "the special, read at call time"))
    (ok (= 100 (client-response-limit limited :max-response-body-octets)))
    (ok (null (client-response-limit limited :max-content-codings)) "NIL in :defaults: no limit")
    (ok (= 16 (client-response-limit nil :max-interim-responses)) "no client: the special")
    (ok (signals (client-response-limit plain :max-everything) 'error)
        "an unknown key is refused")))

(deftest decode-content-codings-max-octets
  (if (not (content-coding-supported-p :gzip))
      (skip "no gzip content coding in this image")
      (let* ((raw (%zeros (* 256 1024)))
             (bomb (encode-content-coding :gzip raw)))
        (ok (< (length bomb) 2000) "a small body")
        (ok (equalp raw (decode-content-codings '(:gzip) bomb)) "no keys: no limit")
        (ok (equalp raw (decode-content-codings '(:gzip) bomb :max-octets (length raw)))
            "exactly at the limit")
        (ok (%too-large-p (%signalled (decode-content-codings '(:gzip) bomb :max-octets 1000))
                          :max-response-body-octets 1000)
            "past it: HTTP-RESPONSE-TOO-LARGE")
        (ok (%too-large-p (%signalled (decode-content-codings '(:gzip :gzip)
                                                              (encode-content-coding :gzip bomb)
                                                              :max-octets 1000))
                          :max-response-body-octets 1000)
            "stacked codings: the decoded size counts")
        (ok (%too-large-p (%signalled (decode-content-codings '() (%zeros 2000) :max-octets 1000))
                          :max-response-body-octets 1000)
            "no coding: the body itself counts"))))

(deftest decode-content-codings-max-codings
  (let ((six (make-list 6 :initial-element :identity))
        (body (%zeros 4)))
    (ok (%too-large-p (%signalled (decode-content-codings six body :max-codings 5))
                      :max-content-codings 5))
    (ok (equalp body (decode-content-codings six body :max-codings nil)))
    (ok (equalp body (decode-content-codings six body)) "no keys: no limit")
    (ok (equalp body (decode-content-codings (make-list 5 :initial-element :identity)
                                             body :max-codings 5)))))

(deftest decode-content-codings-stream-max-octets
  (if (not (content-coding-supported-p :gzip))
      (skip "no gzip content coding in this image")
      (let* ((raw (%zeros (* 256 1024)))
             (bomb (encode-content-coding :gzip raw))
             (buf (make-array 4096 :element-type '(unsigned-byte 8))))
        (with-open-stream (s (decode-content-codings '(:gzip) (make-octet-input-stream bomb)
                                                     :max-octets 10000))
          (ok (= 4096 (read-sequence buf s)) "under the limit: reads")
          (ok (%too-large-p (%signalled (loop while (plusp (read-sequence buf s))))
                            :max-response-body-octets 10000)
              "reading past it signals"))
        (with-open-stream (s (decode-content-codings '(:gzip) (make-octet-input-stream bomb)
                                                     :max-octets (length raw)))
          (ok (= (length raw) (length (slurp-octets s))) "exactly at the limit")))))
