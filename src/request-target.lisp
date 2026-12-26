(in-package #:http-protocol)

;;; Request-target (RFC 9112 3.2) and Host (RFC 9110 7.2) for servers (#117).

(defun %ascii-digits-p (string)
  "STRING is one or more of 0-9."
  (and (plusp (length string))
       (every (lambda (c) (char<= #\0 c #\9)) string)))

(defun %reg-name-p (string)
  "STRING is a non-empty RFC 3986 reg-name."
  (flet ((hex-p (i)
           (and (< i (length string))
                (%hex-digit-value (char-code (char string i))))))
    (and (plusp (length string))
         (loop for c across string
               for i from 0
               always (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9)
                          (find c "-._~!$&'()*+,;=")
                          (and (char= c #\%) (hex-p (+ i 1)) (hex-p (+ i 2))))))))

(defun %split-host-port (string)
  "→ HOST PORT VALID-P. PORT: an integer, or NIL when missing or empty."
  (let* ((bracket (and (plusp (length string)) (char= (char string 0) #\[)
                       (position #\] string)))
         (end (if bracket
                  (1+ bracket)
                  (or (position #\: string) (length string))))
         (host (subseq string 0 end))
         (port (and (< end (length string)) (subseq string (1+ end)))))
    (if (and (if bracket
                 (and (find #\: host) (parse-ip-address host) t)
                 (%reg-name-p host))
             (or (null port)
                 (and (char= (char string end) #\:)
                      (or (string= port "")
                          (and (%ascii-digits-p port)
                               (<= (parse-integer port) 65535))))))
        (values host
                (and port (string/= port "") (parse-integer port))
                t)
        (values nil nil nil))))

(defun parse-host-field (string)
  "Split a Host field (or an HTTP/2 :authority) → (values HOST PORT).

   HOST is as sent, an IPv6 literal with its brackets. PORT is an integer, or
   NIL when missing or empty. An empty field → NIL, NIL: valid when the target
   has no authority. Anything else that is not uri-host [\":\" port], userinfo
   included, signals BAD-HEADER-FIELD (400)."
  (if (string= string "")
      (values nil nil)
      (multiple-value-bind (host port valid-p) (%split-host-port string)
        (unless valid-p
          (error 'bad-header-field :message "bad host or port"))
        (values host port))))

(defun %target-scheme-end (target)
  "The position of \"://\" after a URI scheme at the start of TARGET, or NIL."
  (let ((end (search "://" target)))
    (and end (plusp end)
         (alpha-char-p (char target 0))
         (every (lambda (c) (or (alphanumericp c) (find c "+-.")))
                (subseq target 0 end))
         end)))

(defun parse-request-target (string)
  "Split a request-target (RFC 9112 3.2) → (values FORM PATH QUERY AUTHORITY).

   FORM      :origin  :absolute  :authority  :asterisk
   PATH      raw      raw        NIL         NIL
   QUERY     raw, without the \"?\"; NIL when there is none
   AUTHORITY NIL      host[:port] as sent    NIL

   Nothing is decoded. An absolute-form without a path has PATH \"/\". Signals
   BAD-REQUEST-LINE (400) on anything else: an octet outside 0x21-0x7E, a
   fragment, a bad or empty host, userinfo, an authority-form without a port."
  (labels ((refuse () (error 'bad-request-line :message "bad request target"))
           (path-and-query (start)
             (let ((q (position #\? string :start start)))
               (values (subseq string start q)
                       (and q (subseq string (1+ q))))))
           (check-authority (authority port-required-p)
             (multiple-value-bind (host port valid-p) (%split-host-port authority)
               (declare (ignore host))
               (unless (and valid-p (or port (not port-required-p)))
                 (refuse))
               authority)))
    (unless (and (plusp (length string))
                 (every (lambda (c) (and (char<= #\! c #\~) (char/= c #\#))) string))
      (refuse))
    (let ((scheme-end (%target-scheme-end string)))
      (cond
        ((char= (char string 0) #\/)
         (multiple-value-bind (path query) (path-and-query 0)
           (values :origin path query nil)))
        ((string= string "*")
         (values :asterisk nil nil nil))
        (scheme-end
         (let* ((start (+ scheme-end 3))
                (end (or (position-if (lambda (c) (find c "/?")) string :start start)
                         (length string)))
                (authority (check-authority (subseq string start end) nil)))
           (multiple-value-bind (path query) (path-and-query end)
             (values :absolute (if (string= path "") "/" path) query authority))))
        (t
         (values :authority nil nil (check-authority string t)))))))
