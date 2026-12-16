(defsystem "http-protocol"
  :version "0.7.3"
  :description "CLOS HTTP client protocol for cl-stack (generics + Content-Encoding + facade)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on (;; ECL restores package references from precompiled dependencies
               ;; before TEST-OP loads the runner (CI 49896592123).
               (:feature :ecl "bordeaux-threads")
               "trivial-gray-streams" "blackbird" "cl-cookie" "quri"
               "datetime-protocol"
               "encoding-protocol" (:version "compression-protocol" "0.6.0")
               (:version "mime-protocol" "0.4.1")
               (:version "secrets-protocol" "0.1.3")
               (:version "process-protocol" "0.5.0") (:version "process-backend-uiop" "0.3.5")
               (:version "concurrency-protocol" "0.1.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "secret")
               (:file "octet-stream")
               (:file "body-pipe")
               (:file "buffered-stream")
               (:file "content-encoding")
               (:file "content-disposition")
               (:file "types")
               (:file "http-version")
               (:file "timeout")
               (:file "retry")
               (:file "proxy")
               (:file "proxy-windows")
               (:file "pool")
               (:file "pooled-stream")
               (:file "body")
               (:file "form")
               (:file "serdes")
               (:file "multipart")
               (:file "auth")
               (:file "cookies")
               (:file "protocol")
               (:file "facade"))
  :in-order-to ((test-op (test-op "http-protocol/tests"))))

(defsystem "http-protocol/tests"
  :depends-on ("http-protocol" "rove"
               ;; live-decode-test: a real gzip decoder and the paced source
               "http-encoding-chipz" "compression-protocol/testing"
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
               (:file "pool-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))

(defsystem "http-protocol/conformance"
  :description "Content-Encoding backend conformance suite (Rove)"
  :depends-on ("http-protocol" "rove")
  :pathname "tests/conformance"
  :serial t
  :components ((:file "package")
               (:file "suite")))
