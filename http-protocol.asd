(defsystem "http-protocol"
  :version "0.17.0"
  :description "CLOS HTTP client protocol for cl-stack (generics + Content-Encoding + facade)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("trivial-gray-streams" "blackbird" "cl-cookie" "quri"
               "datetime-protocol"
               "encoding-protocol" (:version "compression-protocol" "0.6.0")
               (:version "mime-protocol" "0.6.0")
               (:version "secrets-protocol" "0.1.3")
               (:version "redaction-protocol" "0.1.0")
               ;; Protocols only: the user loads the backends (#137).
               (:version "process-protocol" "0.5.0")
               (:version "concurrency-protocol" "0.1.0")
               (:version "telemetry-protocol" "0.9.0")
               (:version "log-protocol" "0.3.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "secret")
               (:file "octet-stream")
               (:file "body-pipe")
               (:file "buffered-stream")
               (:file "wire")
               (:file "content-encoding")
               (:file "content-disposition")
               (:file "types")
               (:file "cache-control")
               (:file "request-head")
               (:file "http-version")
               (:file "timeout")
               (:file "retry")
               (:file "proxy")
               (:file "proxy-windows")
               (:file "request-target")
               (:file "conditional")
               (:file "pool")
               (:file "pooled-stream")
               (:file "body")
               (:file "form")
               (:file "serdes")
               (:file "multipart")
               (:file "auth")
               (:file "cookies")
               (:file "telemetry")
               (:file "protocol")
               (:file "facade"))
  :in-order-to ((test-op (test-op "http-protocol/tests"))))

(defsystem "http-protocol/tests"
  :depends-on ("http-protocol" (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2")
               ;; live-decode-test: the paced source. The tests with a real
               ;; gzip decoder are in http-encoding-chipz.
               "compression-protocol/testing"
               ;; proxy-test: reads the Windows registry through a process
               (:version "process-backend-uiop" "0.3.5")
               "babel")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "package-test")
               (:file "protocol-test")
               (:file "http-version-test")
               (:file "body-stream-test")
               (:file "live-decode-test")
               (:file "multipart-test")
               (:file "form-test")
               (:file "serdes-test")
               (:file "content-disposition-test")
               (:file "facade-test")
               (:file "user-agent-test")
               (:file "merge-headers-test")
               (:file "auth-test")
               (:file "secret-test")
               (:file "cookies-test")
               (:file "timeout-retry-test")
               (:file "proxy-test")
               (:file "pool-test")
               (:file "response-limits-test")
               (:file "cache-control-test")
               (:file "close-client-test")
               (:file "request-head-test")
               (:file "cancel-token-test")
               (:file "wire-test")
               (:file "request-target-test")
               (:file "conditional-test")
               (:file "telemetry-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))

(defsystem "http-protocol/conformance"
  :description "Content-Encoding backend conformance suite (Rove)"
  :depends-on ("http-protocol" (:version "rove" "0.15.1"))
  :pathname "tests/conformance"
  :serial t
  :components ((:file "package")
               (:file "suite")))
