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

(deftest http-error-message-is-exported
  (multiple-value-bind (symbol status)
      (find-symbol "HTTP-ERROR-MESSAGE" '#:http-protocol)
    (ok (eq :external status))
    (ok (eq symbol 'http-protocol:http-error-message)))
  (let ((condition (make-condition 'http-protocol:http-error :message "boom")))
    (ok (equal "boom" (http-protocol:http-error-message condition)))))

(defun %dependency-name (dependency)
  "The system name in DEPENDENCY, an element of ASDF:SYSTEM-DEPENDS-ON, or NIL."
  (cond ((atom dependency) (string-downcase dependency))
        ((eq (first dependency) :version) (%dependency-name (second dependency)))
        ((eq (first dependency) :feature) (%dependency-name (third dependency)))))

(defun %dependency-closure (root)
  "Names of the systems loading ROOT loads, those of every :FEATURE included."
  (let ((seen '())
        (queue (list root)))
    (loop while queue
          do (let ((name (pop queue)))
               (unless (member name seen :test #'string=)
                 (push name seen)
                 (let ((system (asdf:find-system name nil)))
                   (when system
                     (dolist (dependency (append (asdf:system-defsystem-depends-on system)
                                                 (asdf:system-depends-on system)))
                       (let ((dependency-name (%dependency-name dependency)))
                         (when dependency-name
                           (push dependency-name queue)))))))))
    (nreverse seen)))

(deftest no-specific-backend-in-dependencies
  "The user picks backends at load time: http-protocol loads protocols only (#137)."
  (let ((closure (%dependency-closure "http-protocol")))
    (ok (member "process-protocol" closure :test #'string=))
    (ok (equal '() (remove-if-not (lambda (name) (search "-backend-" name))
                                  closure)))))
