(in-package #:http-protocol)

;;; Conditional and range requests, server side (#116): entity tags
;;; (RFC 9110 8.8.3) and byte ranges (14.1.2).

(defstruct entity-tag
  "OPAQUE is the tag without its quotes; WEAK-P is true for W/\"...\"."
  (opaque "" :type string :read-only t)
  (weak-p nil :type boolean :read-only t))

(defun %trim-ows (string)
  (string-trim '(#\Space #\Tab) string))

(defun %read-entity-tag (string start)
  "The entity-tag at START of STRING and the position after it, or NIL."
  (let* ((weak-p (eql (mismatch "W/" string :start2 start) 2))
         (open (if weak-p (+ start 2) start)))
    (when (and (< open (length string)) (char= (char string open) #\"))
      (let ((end (position-if-not (lambda (c)
                                    (or (char= c #\!) (char<= #\# c #\~)
                                        (<= #x80 (char-code c) #xff)))
                                  string :start (1+ open))))
        (when (and end (char= (char string end) #\"))
          (values (make-entity-tag :opaque (subseq string (1+ open) end)
                                   :weak-p weak-p)
                  (1+ end)))))))

(defun parse-entity-tag (string)
  "STRING, one entity-tag (an ETag, or If-Range when that is no date), as an
   ENTITY-TAG; NIL when it is anything else."
  (let ((string (%trim-ows string)))
    (multiple-value-bind (tag end) (%read-entity-tag string 0)
      (and tag (= end (length string)) tag))))

(defun parse-entity-tags (string)
  "An If-Match / If-None-Match value: :ANY for \"*\", else the list of its
   ENTITY-TAGs. Malformed members are dropped."
  (if (string= (%trim-ows string) "*")
      :any
      (loop with length = (length string)
            for start = (position-if-not (lambda (c) (find c '(#\Space #\Tab #\,)))
                                         string)
              then (position-if-not (lambda (c) (find c '(#\Space #\Tab #\,)))
                                    string :start comma)
            while start
            for (tag end) = (multiple-value-list (%read-entity-tag string start))
            ;; the member ends at the next comma after the tag
            for comma = (or (position #\, string :start (or end start)) length)
            when (and tag (string= "" (%trim-ows (subseq string end comma))))
              collect tag)))

(defun entity-tag-match-p (tag tags &key weak)
  "T when TAG, the current ETag (an ENTITY-TAG, a string, or NIL for none),
   matches one of TAGS, as PARSE-ENTITY-TAGS gives them (RFC 9110 8.8.3.2).

   Strong comparison (If-Match, If-Range): neither is weak. WEAK
   (If-None-Match): the opaque parts are enough. :ANY always matches; ask only
   when there is a representation."
  (if (eq tags :any)
      t
      (let ((tag (if (stringp tag) (parse-entity-tag tag) tag)))
        (and tag
             (or weak (not (entity-tag-weak-p tag)))
             (some (lambda (other)
                     (and (or weak (not (entity-tag-weak-p other)))
                          (string= (entity-tag-opaque tag) (entity-tag-opaque other))))
                   tags)))))

(defun %parse-byte-range (spec)
  "One range-spec → (first . last), (first) or (:suffix . n); NIL if malformed."
  (let ((dash (position #\- spec)))
    (when dash
      (flet ((decimal (string)
               (and (%ascii-digits-p string) (parse-integer string))))
        (let* ((before (subseq spec 0 dash))
               (after (subseq spec (1+ dash)))
               (first (decimal before))
               (last (decimal after)))
          (cond ((string= before "") (and last (cons :suffix last)))
                ((null first) nil)
                ((string= after "") (list first))
                ((and last (<= first last)) (cons first last))))))))

(defun parse-byte-ranges (string)
  "A Range value → its ranges in order: (FIRST . LAST), both inclusive,
   (FIRST) without a last octet, or (:SUFFIX . N) for the last N octets. NIL,
   the field is to be ignored, for another unit or when any range is malformed."
  (let ((eq-sign (position #\= string)))
    (when (and eq-sign
               (string-equal "bytes" (%trim-ows (subseq string 0 eq-sign))))
      (loop for part in (uiop:split-string (subseq string (1+ eq-sign))
                                           :separator ",")
            for spec = (%trim-ows part)
            unless (string= spec "")
              collect (or (%parse-byte-range spec)
                          (return nil))))))

(defun resolve-byte-range (range length)
  "RANGE, one of PARSE-BYTE-RANGES, on a representation of LENGTH octets →
   (values FIRST LAST), both inclusive, or :UNSATISFIABLE."
  (destructuring-bind (first . last) range
    (multiple-value-bind (first last)
        (if (eq first :suffix)
            (values (if (zerop last) length (max 0 (- length last))) (1- length))
            (values first (if last (min last (1- length)) (1- length))))
      (if (< first length)
          (values first last)
          :unsatisfiable))))
