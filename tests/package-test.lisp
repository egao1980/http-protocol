(in-package #:http-protocol/tests)

;;; cl-repository#433: re-evaluating HTTP-PROTOCOL's DEFPACKAGE (a load
;;; after a compile in the same image, a reload) must not warn about
;;; package variance.

(defun %package-form ()
  "The DEFPACKAGE form of src/package.lisp."
  (with-open-file (in (asdf:system-relative-pathname
                       "http-protocol" "src/package.lisp"))
    (let ((*read-eval* nil)
          (*package* (find-package '#:cl-user)))
      (read in))))

(deftest defpackage-reevaluates-quietly
  (let ((form (%package-form))
        (warnings '()))
    (ok (eq (first form) 'defpackage))
    (handler-bind ((warning (lambda (c)
                              (push (princ-to-string c) warnings)
                              (muffle-warning c))))
      (eval form))
    (ok (null warnings) (format nil "no warning: ~{~a~^ / ~}" warnings))))

(deftest stream-read-available-is-compression-protocols
  (multiple-value-bind (symbol status)
      (find-symbol "STREAM-READ-AVAILABLE" '#:http-protocol)
    (ok (eq symbol 'compression-protocol:stream-read-available))
    (ok (eq status :external))))
