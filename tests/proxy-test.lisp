(in-package #:http-protocol/tests)

(defun %apply-env-bindings (bindings)
  "Unsets before sets: Windows env names are case-insensitive, so unsetting
   HTTP_PROXY after setting http_proxy would clear the value just set."
  (dolist (b bindings)
    (destructuring-bind (name value) b
      (unless value
        (process-protocol:unset-environment-variable name))))
  (dolist (b bindings)
    (destructuring-bind (name value) b
      (when value
        (setf (process-protocol:environment-variable name) value)))))

(defun %call-with-env (bindings thunk)
  "BINDINGS = ((name value)…); VALUE NIL unsets. Restores previous values."
  (let ((saved (mapcar (lambda (b)
                         (list (first b) (process-protocol:environment-variable (first b))))
                       bindings)))
    (unwind-protect
         (progn
           (%apply-env-bindings bindings)
           (funcall thunk))
      (%apply-env-bindings saved))))

(defmacro with-env (bindings &body body)
  `(%call-with-env ',bindings (lambda () ,@body)))

(deftest resolve-proxy-alist-specificity
  (let* ((cfg (make-http-proxy-config
               :system nil
               :proxy '(("https://internal.git" . "http://10.0.0.1:3128/")
                        ("https" . "http://https-proxy:8080/")
                        ("*" . "http://all-proxy:8080/"))
               :no-proxy nil)))
    (ok (string= "http://10.0.0.1:3128/"
                 (resolve-proxy cfg "https://internal.git/x")))
    (ok (string= "http://https-proxy:8080/"
                 (resolve-proxy cfg "https://example.com/")))
    (ok (string= "http://all-proxy:8080/"
                 (resolve-proxy cfg "http://example.com/")))))

(deftest no-proxy-hostname-and-cidr
  (let ((cfg (make-http-proxy-config
              :system nil
              :proxy "http://proxy:8080"
              :no-proxy "localhost, .corp.example, 10.0.0.0/8, ::1")))
    (ok (null (resolve-proxy cfg "http://localhost/")))
    (ok (null (resolve-proxy cfg "http://api.corp.example/")))
    (ok (null (resolve-proxy cfg "http://10.1.2.3/")))
    (ok (null (resolve-proxy cfg "http://[::1]/")))
    (ok (string= "http://proxy:8080"
                 (resolve-proxy cfg "http://example.com/")))))

(deftest no-proxy-list-of-globs
  "dexador#202 list form + *.domain globs."
  ;; dexador host-matching corpus
  (ok (host-bypassed-p "example.com" "example.com"))
  (ok (host-bypassed-p "api.example.com" ".example.com"))
  (ok (host-bypassed-p "api.example.com" "example.com"))
  (ok (not (host-bypassed-p "notexample.com" "example.com")))
  (ok (host-bypassed-p "anything.net" "*"))
  (ok (host-bypassed-p "example.com" "example.com:443"))
  (ok (host-bypassed-p "a.foo.org" '("bar.com" ".foo.org")))
  (ok (not (host-bypassed-p "a.foo.org" nil)))
  ;; globs
  (ok (host-bypassed-p "api.corp.example" '("*.corp.example" "localhost")))
  (ok (not (host-bypassed-p "corp.example" '("*.corp.example")))
      "*.corp.example needs a label before .corp.example")
  (ok (host-bypassed-p "corp.example" '(".corp.example"))
      "dexador-style suffix still covers the bare domain")
  (ok (not (host-bypassed-p "evilcorp.example" '("*.corp.example"))))
  (ok (host-bypassed-p "x.y.z" '("x.?.z")))
  ;; IP / CIDR (dexador)
  (ok (host-bypassed-p "127.0.0.1" "127.0.0.1"))
  (ok (host-bypassed-p "10.1.2.3" "10.0.0.0/8"))
  (ok (host-bypassed-p "::1" "::1"))
  (ok (host-bypassed-p "[::1]" "::1"))
  (ok (host-bypassed-p "fd12:3456::1" "fd00::/8"))
  (ok (not (host-bypassed-p "2001:db8::1" "fd00::/8")))
  (let ((cfg (make-http-proxy-config
              :system nil
              :proxy "http://proxy:8080"
              :no-proxy '("*.internal" "10.0.0.0/8"))))
    (ok (null (resolve-proxy cfg "http://api.internal/")))
    (ok (null (resolve-proxy cfg "http://10.9.9.9/")))
    (ok (string= "http://proxy:8080"
                 (resolve-proxy cfg "http://example.com/")))))

(deftest no-proxy-globs-match-ip-hosts
  ;; the usual form in Windows ProxyOverride (#127)
  (ok (host-bypassed-p "192.168.1.5" "192.168.*"))
  (ok (host-bypassed-p "10.1.2.3" '("10.*")))
  (ok (host-bypassed-p "10.1.2.3" '("10.1.2.?")))
  (ok (host-bypassed-p "[fd00::1]" '("fd00:*")))
  (ok (not (host-bypassed-p "11.1.2.3" "10.*")))
  (ok (not (host-bypassed-p "110.1.2.3" "10.*")))
  (ok (not (host-bypassed-p "10.1.2.30" "10.1.2.?")))
  (ok (host-bypassed-p "10.1.2.3" (parse-windows-proxy-override "10.*;<local>"))))

(deftest strip-ipv6-and-format-host-port
  (ok (string= "::1" (strip-ipv6-brackets "[::1]")))
  (ok (string= "[::1]:443" (format-host-port "::1" 443)))
  (ok (string= "example.com:80" (format-host-port "example.com" 80))))

(deftest parse-proxy-uri-credentials
  (multiple-value-bind (scheme host port user pass)
      (parse-proxy-uri "http://user:secret@proxy.example:3128")
    (ok (string-equal "http" scheme))
    (ok (string= "proxy.example" host))
    (ok (= 3128 port))
    (ok (string= "user" user))
    (ok (string= "secret" pass))))

(deftest coerce-proxy-string
  (ok (string= "http://p"
               (resolve-proxy (coerce-proxy-config "http://p")
                              "https://example.com"))))

(deftest configure-proxy-manual
  (let ((cfg (make-http-proxy-config :system nil)))
    (configure-proxy cfg :proxy "http://manual:8080" :no-proxy "localhost")
    (ok (string= "http://manual:8080"
                 (resolve-proxy cfg "http://example.com/")))
    (ok (null (resolve-proxy cfg "http://localhost/")))))

(deftest load-proxy-system-includes-environment
  "System discovery includes unix env vars."
  (let ((cfg (make-http-proxy-config :system nil)))
    (with-env (("https_proxy" "http://env-proxy:8080")
               ("HTTPS_PROXY" nil)
               ("http_proxy" nil)
               ("HTTP_PROXY" nil)
               ("all_proxy" nil)
               ("ALL_PROXY" nil)
               ("no_proxy" "localhost")
               ("NO_PROXY" nil))
      (load-proxy-system cfg)
      (ok (string= "http://env-proxy:8080"
                   (resolve-proxy cfg "https://example.com/")))
      (ok (null (resolve-proxy cfg "http://localhost/"))))))

(deftest environment-proxy-per-scheme
  "#94: each variable serves its own scheme (curl); lowercase http_proxy only."
  (flet ((resolve-both ()
           (let ((cfg (make-http-proxy-config :system nil)))
             (load-proxy-system cfg)
             (list (resolve-proxy cfg "http://example.com/")
                   (resolve-proxy cfg "https://example.com/")))))
    (with-env (("https_proxy" nil) ("HTTPS_PROXY" nil)
               ("http_proxy" nil) ("HTTP_PROXY" nil)
               ("all_proxy" nil) ("ALL_PROXY" nil)
               ("no_proxy" nil) ("NO_PROXY" nil))
      (with-env (("https_proxy" "http://tls-only:3128"))
        (ok (equal '(nil "http://tls-only:3128") (resolve-both))))
      (with-env (("http_proxy" "http://plain-only:3128"))
        (ok (equal '("http://plain-only:3128" nil) (resolve-both))))
      (with-env (("HTTPS_PROXY" "http://upper-tls:3128"))
        (ok (equal '(nil "http://upper-tls:3128") (resolve-both))))
      ;; Env names are case-insensitive on Windows.
      #-(or win32 windows mswindows)
      (with-env (("HTTP_PROXY" "http://cgi-header:3128"))
        (ok (equal '(nil nil) (resolve-both))))
      (with-env (("http_proxy" "http://plain:1")
                 ("all_proxy" "http://all:2"))
        (ok (equal '("http://plain:1" "http://all:2") (resolve-both)))))))

(deftest load-proxy-system-platform-default
  "HTTP-PROXY-CONFIG method (#52): no-op without system proxy."
  (let ((cfg (make-http-proxy-config :system nil)))
    (ok (null (load-proxy-system-platform cfg)))
    (ok (null (proxy-config-proxy cfg)))))

(deftest manual-proxy-not-clobbered-by-system
  (let ((cfg (make-http-proxy-config :system nil)))
    (configure-proxy cfg :proxy "http://explicit:9")
    (with-env (("http_proxy" "http://env:1")
               ("HTTP_PROXY" nil)
               ("https_proxy" nil)
               ("HTTPS_PROXY" nil)
               ("all_proxy" nil)
               ("ALL_PROXY" nil)
               ("no_proxy" nil)
               ("NO_PROXY" nil))
      (load-proxy-system cfg)
      (ok (string= "http://explicit:9"
                   (resolve-proxy cfg "http://example.com/"))))))

(deftest resolve-proxy-never-returns-system
  "RESOLVE-PROXY → URL|NIL only. SYSTEM-AUTOMATIC-P is WinHTTP policy, not a URL."
  (let ((cfg (make-http-proxy-config :system nil
                                     :system-automatic-p t
                                     :proxy nil)))
    (with-env (("https_proxy" nil) ("HTTPS_PROXY" nil)
               ("http_proxy" nil) ("HTTP_PROXY" nil)
               ("all_proxy" nil) ("ALL_PROXY" nil)
               ("no_proxy" nil) ("NO_PROXY" nil))
      (ok (null (resolve-proxy cfg "http://example.com/")))
      (ok (use-os-automatic-proxy-p cfg "http://example.com/" nil))
      (setf (proxy-config-no-proxy cfg) "example.com")
      (ok (null (resolve-proxy cfg "http://example.com/")))
      (ok (not (use-os-automatic-proxy-p cfg "http://example.com/" nil))))))

(deftest resolve-system-env-live
  "Live env via USE-SYSTEM-PROXY (usocket/async path)."
  (let ((cfg (make-http-proxy-config :system nil
                                     :system-automatic-p t
                                     :proxy nil)))
    (with-env (("http_proxy" "http://env-wins:8080")
               ("HTTP_PROXY" nil)
               ("https_proxy" nil) ("HTTPS_PROXY" nil)
               ("all_proxy" nil) ("ALL_PROXY" nil)
               ("no_proxy" nil) ("NO_PROXY" nil))
      (ok (string= "http://env-wins:8080"
                   (resolve-proxy cfg "http://example.com/")))
      (ok (string= "http://env-wins:8080"
                   (resolve-system-proxy cfg "http://example.com/")))
      ;; Concrete URL ⇒ WinHTTP must not AUTOMATIC
      (ok (not (use-os-automatic-proxy-p
                cfg "http://example.com/"
                (resolve-proxy cfg "http://example.com/")))))))
(deftest parse-windows-proxy-server-forms
  (ok (equal '(("*" . "http://127.0.0.1:3128"))
             (parse-windows-proxy-server "127.0.0.1:3128")))
  (ok (equal '(("http" . "http://a:1") ("https" . "http://b:2"))
             (parse-windows-proxy-server "http=a:1;https=b:2")))
  (ok (string= "localhost,127.0.0.1,::1,.corp"
               (parse-windows-proxy-override "<local>;.corp"))))

;;; #126
(deftest parse-windows-proxy-server-socks
  ;; as Python's getproxies_registry: socks= serves http and https without an
  ;; entry of their own
  (flet ((proxy (server url)
           (resolve-proxy (make-http-proxy-config
                           :system nil :use-system-proxy nil
                           :proxy (parse-windows-proxy-server server))
                          url)))
    (ok (equal "socks5://h:1080" (proxy "socks=h:1080" "http://example.com/")))
    (ok (equal "socks5://h:1080" (proxy "socks=h:1080" "https://example.com/")))
    (ok (equal "http://a:1" (proxy "http=a:1;socks=h:1080" "http://example.com/")))
    (ok (equal "socks5://h:1080"
               (proxy "http=a:1;socks=h:1080" "https://example.com/")))
    (ok (null (proxy "http=a:1" "https://example.com/")))))

(defun %reg-output (name type value)
  "What `reg query KEY /v NAME` prints."
  (format nil "~@{~A~C~C~}"
          "" #\Return #\Newline
          "HKEY_CURRENT_USER\\Software\\Microsoft\\Windows\\CurrentVersion\\Internet Settings"
          #\Return #\Newline
          (format nil "    ~A    ~A    ~A" name type value) #\Return #\Newline
          "" #\Return #\Newline))

(deftest parse-windows-reg-output-values
  (flet ((parsed (name type value)
           (multiple-value-list
            (parse-windows-reg-output name (%reg-output name type value)))))
    (ok (equal '(1 "REG_DWORD") (parsed "ProxyEnable" "REG_DWORD" "0x1")))
    (ok (equal '(0 "REG_DWORD") (parsed "ProxyEnable" "REG_DWORD" "0x0")))
    (ok (equal '(255 "REG_DWORD") (parsed "X" "REG_DWORD" "0xff")))
    (ok (equal '(nil "REG_DWORD") (parsed "X" "REG_DWORD" "junk")))
    (ok (equal '("http=a:1;https=b:2" "REG_SZ")
               (parsed "ProxyServer" "REG_SZ" "http=a:1;https=b:2")))
    (ok (equal '("a b;<local>" "REG_SZ")
               (parsed "ProxyOverride" "REG_SZ" "a b;<local>"))))
  ;; the name is compared whole, in any case
  (ok (null (parse-windows-reg-output "Proxy" (%reg-output "ProxyEnable" "REG_DWORD" "0x1"))))
  (ok (eql 1 (parse-windows-reg-output "proxyenable"
                                       (%reg-output "ProxyEnable" "REG_DWORD" "0x1"))))
  (ok (null (parse-windows-reg-output "ProxyEnable" ""))))

(defmacro %without-proxy-environment (&body body)
  `(with-env (("HTTPS_PROXY" nil) ("https_proxy" nil)
              ("HTTP_PROXY" nil) ("http_proxy" nil)
              ("ALL_PROXY" nil) ("all_proxy" nil)
              ("NO_PROXY" nil) ("no_proxy" nil))
     ,@body))

(defun %system-proxy-warnings (thunk)
  "Call THUNK, muffling SYSTEM-PROXY-UNAVAILABLE → (values result count)."
  (let ((count 0))
    (values (handler-bind ((system-proxy-unavailable
                             (lambda (c)
                               (incf count)
                               (muffle-warning c))))
              (funcall thunk))
            count)))

;;; #137: the backend is the caller's choice.
(deftest system-proxy-without-process-backend
  (%without-proxy-environment
   (let ((process-protocol:*process-backend* nil))
     (testing "the registry cannot be read: a warning, and the lookup goes on"
       (multiple-value-bind (config count)
           (%system-proxy-warnings (lambda () (make-http-proxy-config)))
         (ok (= count (if (uiop:os-windows-p) 1 0)))
         (ok (null (proxy-config-proxy config)))
         (ok (eq (and (uiop:os-windows-p) t)
                 (and (proxy-config-system-automatic-p config) t)))))
     (testing "no lookup, no warning"
       (ok (= 0 (nth-value 1 (%system-proxy-warnings
                              (lambda () (make-http-proxy-config :use-system-proxy nil))))))
       (ok (= 0 (nth-value 1 (%system-proxy-warnings
                              (lambda () (make-http-proxy-config :proxy "http://p:1")))))))))
  (testing "the report says what to do"
    (let ((report (princ-to-string (make-condition 'system-proxy-unavailable))))
      (ok (search "process backend" report))
      (ok (search "process-backend-uiop" report)))))

(deftest system-proxy-with-process-backend
  (%without-proxy-environment
   (ok process-protocol:*process-backend*)
   (ok (= 0 (nth-value 1 (%system-proxy-warnings
                          (lambda () (make-http-proxy-config))))))))

(deftest proxy-next-hop-single
  "One proxy per request — PROXY-NEXT-HOP → (scheme . host)."
  (let ((cfg (make-http-proxy-config
              :system nil
              :proxy "socks5h://127.0.0.1:9050"
              :no-proxy nil)))
    (ok (string= "socks5h://127.0.0.1:9050"
                 (resolve-proxy cfg "https://example.com/")))
    (multiple-value-bind (pair port url)
        (proxy-next-hop cfg "https" "example.com")
      (ok (equal '("socks5h" . "127.0.0.1") pair))
      (ok (= 9050 port))
      (ok (string= "socks5h://127.0.0.1:9050" url))))
  (let ((cfg (make-http-proxy-config
              :system nil
              :proxy '(("https" . "socks5h://a:1080")
                       ("http" . "http://plain:8080"))
              :no-proxy "localhost")))
    (ok (string= "socks5h://a:1080"
                 (resolve-proxy cfg "https://api.example/")))
    (ok (string= "http://plain:8080"
                 (resolve-proxy cfg "http://api.example/")))
    (ok (null (resolve-proxy cfg "https://localhost/")))
    (ok (null (proxy-next-hop cfg "https" "localhost")))))

(deftest socks-proxy-uri-and-kind
  (ok (eq :socks5 (proxy-kind "socks5://127.0.0.1:9050")))
  (ok (eq :socks5 (proxy-kind "socks5h://user:pass@proxy:1080")))
  (ok (socks-remote-dns-p "socks5h"))
  (ok (not (socks-remote-dns-p "socks5")))
  (multiple-value-bind (scheme host port user pass)
      (parse-proxy-uri "socks5h://u:p@127.0.0.1:1080")
    (ok (string= "socks5h" scheme))
    (ok (string= "127.0.0.1" host))
    (ok (= 1080 port))
    (ok (string= "u" user))
    (ok (string= "p" pass)))
  (ok (socks-proxy-scheme-p "socks"))
  (ok (http-proxy-scheme-p "http")))

(deftest https-proxy-kind-is-tls
  (testing "an https:// proxy is reached over TLS, never classed as a plain HTTP proxy (#53)"
    (ok (eq :https (proxy-kind "https://user:secret@proxy.corp:443")))
    (ok (eq :https (proxy-kind "HTTPS://proxy.corp")))
    (ok (eq :https (proxy-kind (quri:uri "https://proxy.corp:8443"))))
    (ok (eq :http (proxy-kind "http://proxy.corp:3128")))
    (ok (null (proxy-kind nil))))
  (testing "PROXY-TLS-P"
    (ok (proxy-tls-p "https://proxy.corp"))
    (ok (not (proxy-tls-p "http://proxy.corp:3128")))
    (ok (not (proxy-tls-p "socks5h://proxy:1080")))
    (ok (not (proxy-tls-p nil))))
  (testing "the default port of an https:// proxy is 443"
    (multiple-value-bind (scheme host port user pass)
        (parse-proxy-uri "https://user:secret@proxy.corp")
      (ok (string= "https" scheme))
      (ok (string= "proxy.corp" host))
      (ok (= 443 port))
      (ok (string= "user" user))
      (ok (string= "secret" pass))))
  (testing "an HTTPS_PROXY=https://… environment value stays an https:// proxy"
    (with-env (("https_proxy" "https://user:secret@proxy.corp:443")
               ("HTTPS_PROXY" nil)
               ("http_proxy" nil) ("HTTP_PROXY" nil)
               ("all_proxy" nil) ("ALL_PROXY" nil)
               ("no_proxy" nil) ("NO_PROXY" nil))
      (let ((cfg (make-http-proxy-config)))
        (ok (eq :https (proxy-kind (resolve-proxy cfg "https://origin.test/"))))
        (ok (null (resolve-proxy cfg "http://origin.test/")))))))

(deftest redact-proxy-url-hides-userinfo
  (ok (string= "https://[REDACTED]@proxy.corp:8443"
               (redact-proxy-url "https://user:secret@proxy.corp:8443")))
  (ok (string= "https://[REDACTED]@proxy.corp"
               (redact-proxy-url (quri:uri "https://user:secret@proxy.corp"))))
  (ok (string= "http://proxy.corp:3128" (redact-proxy-url "http://proxy.corp:3128")))
  (ok (null (redact-proxy-url nil))))

(deftest proxy-tls-unsupported-condition
  (let ((c (make-condition 'proxy-tls-unsupported
                           :proxy "https://user:secret@proxy.corp:443"
                           :backend "test-backend")))
    (ok (typep c 'unsupported-operation)
        "an UNSUPPORTED-OPERATION, which existing handlers already match")
    (ok (typep c 'http-protocol-error))
    (ok (eq :https-proxy (unsupported-operation-operation c)))
    (ok (string= "test-backend" (proxy-tls-unsupported-backend c)))
    (let ((text (princ-to-string c)))
      (ok (search "proxy.corp" text))
      (ok (search "test-backend" text))
      (ok (not (search "secret" text)) "the report never prints the proxy password")
      (ok (not (search "user:" text)))))
  (ok (signals (error 'proxy-tls-unsupported :proxy "https://proxy.corp")
        'unsupported-operation)))

(deftest configure-proxy-script-manual
  (let ((cfg (make-http-proxy-config :system nil)))
    (ok (signals (configure-proxy-script cfg :url "http://wpad/wpad.dat")
                 'unsupported-operation))
    (configure-proxy-script cfg :url "http://pac.example/x.pac"
                            :fetch (lambda (u)
                                     (ok (string= "http://pac.example/x.pac" u))
                                     "PAC"))
    (ok (string= "PAC" (proxy-config-script-text cfg)))
    (ok (null (proxy-config-proxy cfg)))))

(defclass %pac-config (http-proxy-config) ())

(defmethod evaluate-proxy-script ((config %pac-config) uri &key script)
  (declare (ignore uri))
  (and (equal script "PAC") "http://pac:1"))

(deftest proxy-script-text-alone-is-evaluated
  ;; #128
  (flet ((config (class)
           (configure-proxy-script (make-instance class :use-system-proxy nil)
                                   :text "PAC")))
    (ok (equal "http://pac:1" (resolve-proxy (config '%pac-config) "http://e.com/")))
    ;; no evaluator: said, not skipped
    (ok (signals (resolve-proxy (config 'http-proxy-config) "http://e.com/")
                 'unsupported-operation))))
