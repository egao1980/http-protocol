(in-package #:http-protocol)

;;; Content-Disposition — RFC 6266 (filename / filename*), parsed by
;;; mime-protocol; ext-values (RFC 8187) decoded by mime-protocol too.

(defun %cd-decode-ext-value (raw)
  "RFC 8187 ext-value RAW decoded by mime-protocol, or NIL when its charset
   or octets do not decode (the caller then falls back to filename=)."
  (handler-bind ((mime-protocol:mime-parse-error
                   (lambda (c)
                     (declare (ignore c))
                     (invoke-restart 'continue))))
    (mime-protocol:disposition-filename
     (mime-protocol:make-content-disposition "attachment"
                                             (list (cons "filename*" raw))))))

(defun %cd-sanitize-filename (name)
  "RFC 6266 §4.3: treat filename as advisory; keep last path segment only."
  (when (and name (plusp (length name)))
    (let* ((n (substitute #\/ #\\ name))
           (slash (position #\/ n :from-end t))
           (base (if slash (subseq n (1+ slash)) n)))
      (when (plusp (length base))
        base))))

(defun parse-content-disposition (header)
  "Parse a Content-Disposition header field value (RFC 6266) with
   mime-protocol:PARSE-CONTENT-DISPOSITION.

   Returns (values disposition-type params) where PARAMS is an alist of
   downcased parameter names to decoded string values. Both `filename` and
   `filename*` may be present; a NAME* ext-value is decoded per RFC 8187 and
   dropped when it does not decode. A malformed field → (values NIL NIL)."
  (unless (and header (stringp header) (plusp (length header)))
    (return-from parse-content-disposition (values nil nil)))
  (let ((cd (handler-case (mime-protocol:parse-content-disposition header)
              (mime-protocol:mime-parse-error () nil))))
    (if cd
        (values (mime-protocol:content-disposition-type cd)
                (loop for (name . value) in (mime-protocol:content-disposition-parameters cd)
                      for text = (mime-protocol:header-text value)
                      for decoded = (if (and (plusp (length name))
                                             (char= #\* (char name (1- (length name)))))
                                        (%cd-decode-ext-value text)
                                        text)
                      when decoded collect (cons name decoded)))
        (values nil nil))))

(defun content-disposition-filename (header)
  "Suggested filename from Content-Disposition (RFC 6266 §4.3).

   Prefers `filename*` over `filename` when both are present. Returns a
   sanitized basename (last path segment) or NIL."
  (multiple-value-bind (dtype params)
      (parse-content-disposition header)
    (declare (ignore dtype))
    (%cd-sanitize-filename
     (or (cdr (assoc "filename*" params :test #'string=))
         (cdr (assoc "filename" params :test #'string=))))))
