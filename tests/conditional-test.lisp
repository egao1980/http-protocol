(in-package #:http-protocol/tests)

;;; Entity tags and byte ranges, server side (#116). RFC 9110 examples.

(defun %tags (string)
  "PARSE-ENTITY-TAGS as (opaque . weak-p) conses, or :ANY."
  (let ((tags (parse-entity-tags string)))
    (if (listp tags)
        (mapcar (lambda (tag) (cons (entity-tag-opaque tag) (entity-tag-weak-p tag)))
                tags)
        tags)))

(deftest parse-entity-tags-lists
  (loop for (field . expected)
          in '(("*" . :any)
               (" * " . :any)
               ("\"xyzzy\"" ("xyzzy"))
               ("W/\"xyzzy\"" ("xyzzy" . t))
               ("\"\"" (""))
               ("\"xyzzy\", \"r2d2xxxx\", \"c3piozzzz\"" ("xyzzy") ("r2d2xxxx") ("c3piozzzz"))
               ("W/\"a\",\"b\" ,\"c\"" ("a" . t) ("b") ("c"))
               ;; a comma belongs to the tag; empty elements are allowed
               ("\"a,b\", ,\"c\"," ("a,b") ("c"))
               ;; malformed members are dropped
               ("abc") ("") ("\"") ("w/\"a\"") ("\"a") ("\"a b\"")
               ("abc, \"b\"" ("b"))
               ("\"a\"x, \"b\"" ("b"))
               ("\"a, \"b\"" ("b"))
               ("*, \"b\"" ("b")))
        do (ok (equal expected (%tags field)) (prin1-to-string field))))

(deftest parse-entity-tag-single
  (ok (equal "a" (entity-tag-opaque (parse-entity-tag " \"a\" "))))
  (ok (entity-tag-weak-p (parse-entity-tag "W/\"a\"")))
  ;; If-Range: not a tag, so a date
  (dolist (field '("Tue, 15 Nov 1994 12:45:26 GMT" "\"a\", \"b\"" "*" "" "W/a"))
    (ok (null (parse-entity-tag field)) field)))

(deftest entity-tag-match-rfc-9110-table
  ;; RFC 9110 8.8.3.2: ETag 1, ETag 2, strong, weak
  (loop for (a b strong weak) in '(("W/\"1\"" "W/\"1\"" nil t)
                                   ("W/\"1\"" "W/\"2\"" nil nil)
                                   ("W/\"1\"" "\"1\"" nil t)
                                   ("\"1\"" "\"1\"" t t))
        do (ok (eq strong (entity-tag-match-p a (parse-entity-tags b))) (format nil "~A ~A" a b))
           (ok (eq weak (entity-tag-match-p a (parse-entity-tags b) :weak t))
               (format nil "~A ~A weak" a b))))

(deftest entity-tag-match-lists
  (let ((tags (parse-entity-tags "\"a\", W/\"b\"")))
    (ok (entity-tag-match-p (parse-entity-tag "\"a\"") tags))
    (ok (not (entity-tag-match-p "\"b\"" tags)))
    (ok (entity-tag-match-p "\"b\"" tags :weak t))
    (ok (not (entity-tag-match-p "\"A\"" tags :weak t)))
    (ok (not (entity-tag-match-p nil tags :weak t))))
  (ok (entity-tag-match-p "\"a\"" :any))
  ;; * asks for any representation, tagged or not
  (ok (entity-tag-match-p nil :any))
  (ok (not (entity-tag-match-p "\"a\"" '()))))

(deftest parse-byte-ranges-values
  (loop for (field . expected)
          in '(("bytes=0-499" (0 . 499))
               ("bytes=500-999" (500 . 999))
               ("bytes=-500" (:suffix . 500))
               ("bytes=9500-" (9500))
               ("bytes=0-0,-1" (0 . 0) (:suffix . 1))
               ("bytes= 0-0, 500-999 ,, -1" (0 . 0) (500 . 999) (:suffix . 1))
               ("Bytes=5-5" (5 . 5))
               ;; ignored: another unit, or malformed anywhere
               ("items=0-1") ("bytes") ("bytes=") ("bytes=,") ("bytes=-") ("bytes=a-b")
               ("bytes=5-4") ("bytes=0-1,x") ("bytes=0-1,5-4") ("bytes=--1") ("bytes=+1-2")
               ("bytes=1 -2") ("bytes 0-1") (""))
        do (ok (equal expected (parse-byte-ranges field)) (prin1-to-string field)))
  (ok (null (parse-byte-ranges (format nil "bytes=~C-" (code-char #x661))))))

(deftest resolve-byte-range-values
  ;; RFC 9110 14.1.2, a representation of 10000 octets
  (loop for (range length . expected) in '(((0 . 499) 10000 0 499)
                                           ((500 . 999) 10000 500 999)
                                           ((:suffix . 500) 10000 9500 9999)
                                           ((9500) 10000 9500 9999)
                                           ((9500 . 20000) 10000 9500 9999)
                                           ((:suffix . 20000) 10000 0 9999)
                                           ((9999) 10000 9999 9999)
                                           ((10000) 10000 :unsatisfiable)
                                           ((:suffix . 0) 10000 :unsatisfiable)
                                           ((0) 0 :unsatisfiable)
                                           ((:suffix . 5) 0 :unsatisfiable))
        do (ok (equal expected (multiple-value-list (resolve-byte-range range length)))
               (format nil "~S of ~D" range length))))
