(in-package #:http-protocol)

;;; Windows IE/WinINet Internet Settings (dexador#202).
;;; Precedence (same as resolve-system-proxy): environment > registry / PAC.
;;; Never clobber proxy/no-proxy already seeded from env.

(defparameter +windows-inet-settings-key+
  "HKCU\\Software\\Microsoft\\Windows\\CurrentVersion\\Internet Settings")

(defun %windows-p ()
  #+(or win32 windows mswindows) t
  #-(or win32 windows mswindows) nil)

(defun parse-windows-proxy-server (value)
  "Parse IE ProxyServer REG_SZ → proxy alist.
   Forms: host:port | http://host:port | http=h:p;https=h:p | socks=h:p
   A socks= entry also serves http and https when they have none."
  (let ((v (string-trim '(#\Space #\Tab) (or value ""))))
    (cond
      ((string= v "") nil)
      ((not (find #\= v)) (list (cons "*" (%ensure-proxy-url v))))
      (t
       (let* ((entries
                (loop for part in (uiop:split-string v :separator ";")
                      for s = (string-trim '(#\Space #\Tab) part)
                      for =pos = (position #\= s)
                      when (and =pos (plusp =pos))
                        collect (let ((scheme (string-downcase (subseq s 0 =pos))))
                                  (cons (if (string= scheme "all") "*" scheme)
                                        (%ensure-proxy-url (subseq s (1+ =pos))
                                                           scheme)))))
              (socks (cdr (assoc "socks" entries :test #'string=))))
         (append entries
                 (when (and socks (not (assoc "*" entries :test #'string=)))
                   (loop for scheme in '("http" "https")
                         unless (assoc scheme entries :test #'string=)
                           collect (cons scheme socks)))))))))

(defun %ensure-proxy-url (target &optional scheme-hint)
  "Normalize host:port or URL → proxy URL string."
  (let ((t* (string-trim '(#\Space #\Tab) target)))
    (cond
      ((zerop (length t*)) t*)
      ((search "://" t*) t*)
      (t
       (let* ((hint (string-downcase (or scheme-hint "http")))
              (scheme (cond ((member hint '("socks" "socks5" "socks5h")
                                     :test #'string=)
                             (if (string= hint "socks") "socks5" hint))
                            (t "http"))))
         (format nil "~A://~A" scheme t*))))))

(defun parse-windows-proxy-override (value)
  "IE ProxyOverride → NO_PROXY string. Maps <local> → localhost,127.0.0.1,::1."
  (when (and value (plusp (length (string-trim '(#\Space #\Tab) value))))
    (let* ((parts (remove ""
                          (mapcar (lambda (s) (string-trim '(#\Space #\Tab) s))
                                  (uiop:split-string value :separator ";"))
                          :test #'string=))
           (expanded
             (mapcan (lambda (p)
                       (if (string-equal p "<local>")
                           (list "localhost" "127.0.0.1" "::1")
                           (list p)))
                     parts)))
      (when expanded
        (format nil "~{~A~^,~}" expanded)))))

(defun parse-windows-reg-output (name text)
  "The value NAME in TEXT, the output of `reg query KEY /v NAME`.

   → (values VALUE TYPE), or NIL when TEXT has no such value. TYPE is the
   registry's (\"REG_SZ\"). A REG_DWORD, printed as 0x1, is an integer; any
   other value a string."
  (dolist (line (uiop:split-string text :separator '(#\Newline)) nil)
    (let ((parts (remove "" (uiop:split-string
                             (string-trim '(#\Return #\Space #\Tab) line))
                         :test #'string=)))
      (when (and (<= 3 (length parts)) (string-equal name (first parts)))
        (let ((value (format nil "~{~A~^ ~}" (cddr parts)))
              (type (second parts)))
          (return
           (values (if (string-equal type "REG_DWORD")
                       (and (eql 2 (mismatch "0x" value :test #'char-equal))
                            (parse-integer value :start 2 :radix 16
                                                 :junk-allowed t))
                       value)
                   type)))))))

(defun windows-reg-query (name &key (key +windows-inet-settings-key+))
  "PARSE-WINDOWS-REG-OUTPUT of NAME under KEY; NIL off Windows."
  (when (%windows-p)
    (parse-windows-reg-output
     name
     (nth-value 1 (process-protocol:run (list "reg" "query" key "/v" name)
                                        :output :string :error-output nil)))))

(defun windows-internet-settings ()
  "plist (:proxy-enable :proxy-server :proxy-override :auto-config-url)."
  (flet ((value (name) (nth-value 0 (windows-reg-query name))))
    (list :proxy-enable (value "ProxyEnable")
          :proxy-server (value "ProxyServer")
          :proxy-override (value "ProxyOverride")
          :auto-config-url (value "AutoConfigURL"))))

(defmethod load-proxy-system-platform ((config http-proxy-config) &key)
  "Fill from registry only when env left slots empty. PAC → SYSTEM-AUTOMATIC-P.
Without a process backend the registry is not read: SYSTEM-PROXY-UNAVAILABLE."
  (unless (and (%windows-p) (proxy-config-use-system-proxy config))
    (return-from load-proxy-system-platform nil))
  (let* ((settings (if process-protocol:*process-backend*
                       (windows-internet-settings)
                       (warn 'system-proxy-unavailable)))
         (enable (eql (getf settings :proxy-enable) 1))
         (server (getf settings :proxy-server))
         (override (getf settings :proxy-override))
         (pac (getf settings :auto-config-url))
         (alist (and enable (parse-windows-proxy-server server)))
         (env-already (not (null (proxy-config-proxy config)))))
    ;; env > registry: never overwrite env-seeded proxy / no-proxy
    (when (and alist (not env-already))
      (setf (proxy-config-proxy config) alist))
    (when (and override (null (proxy-config-no-proxy config)))
      (setf (proxy-config-no-proxy config)
            (parse-windows-proxy-override override)))
    (when pac
      (setf (proxy-config-script-url config) pac))
    ;; No concrete URL after env+registry static → WinHTTP may AUTOMATIC
    ;; (PAC/WPAD). Usocket/async ignore SYSTEM-AUTOMATIC-P (direct).
    (when (null (proxy-config-proxy config))
      (setf (proxy-config-system-automatic-p config) t))
    nil))
