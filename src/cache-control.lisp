(in-package #:http-protocol)

;;; Cache-Control (RFC 9111 §5.2) and response freshness for a private
;;; cache (§4.2), #107.

(defconstant +max-delta-seconds+ 2147483648
  "RFC 9111 §1.2.2: a delta-seconds too large to hold counts as 2^31.")

(defun %cc-space-p (char)
  (member char '(#\Space #\Tab)))

(defun %cc-skip-space (string pos)
  (or (position-if-not #'%cc-space-p string :start pos) (length string)))

(defun %cc-quoted (string pos)
  "The quoted-string starting at POS (a double quote) and the index past it."
  (let ((out (make-string-output-stream))
        (end (length string)))
    (loop with i = (1+ pos)
          while (< i end)
          do (let ((char (char string i)))
               (cond ((char= char #\") (return-from %cc-quoted
                                         (values (get-output-stream-string out) (1+ i))))
                     ((and (char= char #\\) (< (1+ i) end))
                      (write-char (char string (1+ i)) out)
                      (incf i 2))
                     (t (write-char char out) (incf i)))))
    ;; No closing quote: take the rest.
    (values (get-output-stream-string out) end)))

(defun parse-cache-control (value)
  "Cache-Control VALUE → a list of (NAME . ARGUMENT), in order. NAME is
downcased; ARGUMENT is the token or the unquoted quoted-string, or NIL for a
directive without one. Empty list elements are skipped. VALUE NIL gives NIL."
  (when value
    (check-type value string)
    (let ((pos 0)
          (end (length value))
          (directives '()))
      (loop
        (setf pos (%cc-skip-space value pos))
        (when (>= pos end) (return))
        (if (char= (char value pos) #\,)
            (incf pos)
            (let* ((name-end (or (position-if (lambda (c) (or (char= c #\=) (char= c #\,)
                                                              (%cc-space-p c)))
                                              value :start pos)
                                 end))
                   (name (string-downcase (subseq value pos name-end)))
                   (argument nil))
              (setf pos (%cc-skip-space value name-end))
              (when (and (< pos end) (char= (char value pos) #\=))
                (setf pos (%cc-skip-space value (1+ pos)))
                (if (and (< pos end) (char= (char value pos) #\"))
                    (multiple-value-setq (argument pos) (%cc-quoted value pos))
                    (let ((arg-end (or (position-if (lambda (c) (or (char= c #\,) (%cc-space-p c)))
                                                    value :start pos)
                                       end)))
                      (setf argument (subseq value pos arg-end)
                            pos arg-end))))
              (push (cons name argument) directives)
              ;; Skip to the next comma.
              (setf pos (or (position #\, value :start pos) end)))))
      (nreverse directives))))

(defun %delta-seconds (string)
  "RFC 9111 §1.2.2 delta-seconds in STRING, capped at 2^31; NIL unless digits."
  (when (and string (plusp (length string)) (every #'digit-char-p string))
    (min (parse-integer string) +max-delta-seconds+)))

(defun response-freshness (response)
  "Seconds RESPONSE stays fresh in a private cache (RFC 9111 §4.2): the first
max-age less Age, never below 0. 0 for no-store, an unqualified no-cache or
an invalid max-age; NIL without max-age. s-maxage (shared caches) is
ignored; an invalid Age counts as 0."
  (let ((directives (parse-cache-control (response-header response "cache-control"))))
    (flet ((directive (name) (assoc name directives :test #'string=)))
      (let ((no-cache (directive "no-cache"))
            (max-age (directive "max-age")))
        (cond ((directive "no-store") 0)
              ((and no-cache (null (cdr no-cache))) 0)
              ((null max-age) nil)
              (t (let ((lifetime (%delta-seconds (cdr max-age))))
                   (if lifetime
                       (max 0 (- lifetime (or (%delta-seconds
                                               (response-header response "age"))
                                              0)))
                       0))))))))
