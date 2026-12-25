# http-protocol

MIT. CLOS **HTTP client protocol** for [cl-stack](https://github.com/egao1980/cl-stack).

Facade package: `http` (`http:get`, `http:request`, …). Protocol package: `http-protocol`.

| Layer | Repo |
|-------|------|
| Protocol + facade (this) | generics, CE, types, `http:get` / `send` |
| Sync backend | [`http-backend-dexador`](https://github.com/egao1980/http-backend-dexador) |
| gzip / deflate | [`http-encoding-chipz`](https://github.com/egao1980/http-encoding-chipz) |
| br | [`http-encoding-brotli`](https://github.com/egao1980/http-encoding-brotli) |
| zstd | [`http-encoding-zstd`](https://github.com/egao1980/http-encoding-zstd) |

```lisp
(asdf:load-system "http-backend-dexador")
(let ((*http-backend* (http-backend-dexador:make-dexador-backend)))
  (http:get "https://example.com/" :params '(("q" . "hi")))
  (http:post "https://example.com/" :form-data '(("a" . "1")))  ; urlencoded
  (http:post "https://example.com/" :data "hello" :data-type :text)
  ;; typed JSON (no hard JSON dep — bind a codec)
  (http:with-data-codec (:json :encoder #'my-encode :decoder #'my-decode)
    (http:post "https://example.com/" :data ht :data-type :json)
    (http:response-data (http:get "https://example.com/") :json))
  (http:post "https://example.com/"
             :files `(("f" . ,(http:make-http-file (http-protocol:coerce-to-octets "abc")
                                                   :filename "x.bin")))))
```

## Registering a body codec

Use `http-protocol:register-data-codec` at application or library startup.
For example, to handle a binary representation and its alias, supply an
encoder that returns a string or octets and a decoder that accepts octets.

```lisp
(http-protocol:register-data-codec
 :example :encoder #'encode-example :decoder #'decode-example
 :media-types '("application/x-example" "application/x-example-v1"))
(http-protocol:unregister-data-codec :example)
```

Registration returns the format keyword. Supply at least one function.
Registering the same format again replaces its functions and aliases.
Invalid arguments signal `type-error` and leave the previous codec intact.
Removal returns true when it removed a registration, otherwise nil.

Known formats such as `:cbor` can use the existing media type mappings.
For custom types, the first name supplies the default outgoing Content-Type.
An explicit Content-Type takes precedence. Automatic inference matches names
case insensitively without parameters, only in a registered direction.
Use `http:with-data-codec` for a temporary override. Its format expression
is evaluated once and leaving the scope restores the registered codec.

## Content-Encoding backends

The Content-Encoding probe only sees backends already loaded in the image
(0.10.0, #86). `content-coding-supported-p` never runs ASDF at request time;
load `http-encoding-chipz`, `http-encoding-brotli`, `http-encoding-zstd` or
`http-encoding-snappy` yourself or declare it as a dependency, and
`available-content-codings` / `default-accept-encoding` offer the loaded ones.
A coding whose backend is not loaded is left out without a warning (0.10.2,
#109); `(available-content-codings :warn t)` warns once per coding.
Backends loading an optional system lazily keep
`http-protocol:try-load-http-system`.

## Retry delays

`http-protocol:retry-delay-seconds` honors a complete `Retry-After` field
containing unsigned decimal seconds or an HTTP date (IMF-fixdate, RFC 850,
or asctime). A date at or before the current time returns zero seconds.
Future dates use the remaining time on the `datetime-protocol` clock.

Missing or malformed values, including signed numbers and values such as
`7s`, use the retry policy's exponential backoff. The same applies to delays
too large for a double float. Set `:respect-retry-after nil` on
`http-protocol:make-http-retry` to always use the policy delay.

## Multipart

`:files` / `:form-data` content is a binary input stream, a string (sent as
UTF-8) or a vector of `(unsigned-byte 8)`. Anything else, `(vector 1 2)`
included, signals `http-protocol-error` where the file or part is made
(`make-http-file`, `build-multipart-parts`), not later on the wire.

Boundaries are `----cl-stack-` and 32 hex digits (128 bits). They come from
`secrets-protocol:token-hex` when a secrets backend is loaded
(`crypto-backend-ironclad`, the OS CSPRNG; `cl-stack-http` loads it). Without
one, each boundary draws from its own `(make-random-state t)`, which SBCL seeds
from `/dev/urandom` or `CryptGenRandom`, never from `cl:*random-state*` (0.5.3). `make-multipart-body` checks that
`--boundary` occurs in no in-memory part (string or octets, headers included)
and draws another when it does (RFC 2046 §5.1.1), so use the Content-Type and
boundary it returns. A `:boundary` you pass must be 1-70 RFC 2046 bchars.
Stream content cannot be scanned in advance: for stream parts the body relies
on the 128 random bits alone.

`parse-content-disposition` and `content-disposition-filename` parse with
`mime-protocol` (0.5.3); `filename*` charsets are the ones encoding-protocol knows.

## Credentials never print

Wrap a credential with `make-secret`: it prints as `#<SECRET [redacted]>`
in backtraces, condition reports and `describe`. `reveal` unwraps it.

```lisp
(http:post url :headers `(("authorization" . ,(http:make-secret "Bearer sk-…")))
               :auth (list :bearer (http:make-secret token)))
(http-protocol:redact-headers headers)   ; copy for logging
(http-protocol:protect-headers headers)  ; wrap Authorization, Cookie, x-api-key, …
```

`http-request` and `http-client` print method and URL only, never headers or
`:auth`. A backend that returns T from `backend-keeps-secrets-p`
(http-backend-async does) keeps the values wrapped until it writes the wire.
For any other backend, `send` / `send-async` unwrap them first, so older
backends keep working.

## User-Agent

Every request sends `User-Agent: http-protocol/<version>` unless the client
or the request names one (the shape of requests' `python-requests/<version>`).

```lisp
(http:get url :headers '(("user-agent" . "my-app/1.0")))   ; override
(http:get url :headers '(("user-agent" . nil)))            ; send none
(let ((http-protocol:*default-user-agent* "my-app/1.0")) …)  ; new default; NIL = none
```

`send` / `send-async` add it in their `:before` methods
(`apply-default-user-agent!`), so every backend sends the same header.

## Client and request headers

Backends build the wire headers with `merge-headers`, the way requests merges
session and request headers: a request header replaces the client header of the
same name (any case), a NIL value removes the name.

```lisp
(http-protocol:merge-headers '(("User-Agent" . "app/1") ("Accept" . "a/b"))
                             '(("user-agent" . "req/2") ("accept" . nil)))
;; => (("user-agent" . "req/2"))
```

`:keep-removed t` keeps a removed name as `("name")`, for a library that adds
its own value when the name is missing.

## Response size limits

Every backend caps what a response may make it hold (0.8.0, #96). Each limit is
a client `:defaults` key; a missing key reads the special; NIL means no limit.

| Key | Special, default |
|-----|------------------|
| `:max-response-header-octets` | `*max-response-header-octets*`, 1 MiB |
| `:max-interim-responses` | `*max-interim-responses*`, 16 |
| `:max-response-body-octets` | `*max-response-body-octets*`, 1 GiB; a body read whole, on the wire and decoded |
| `:max-content-codings` | `*max-content-codings*`, 5 |

Past one: `http-response-too-large` (an `http-protocol-error`; readers
`-limit-name`, `-limit`, `-detail`). A larger Content-Length is refused before
the body is read. `:want-stream t` bodies have no body limit.

```lisp
(make-http-client backend :defaults '(:max-response-body-octets 10000000))
(http-protocol:client-response-limit client :max-response-body-octets) ; => 10000000
(http-protocol:decode-content-codings '(:gzip) octets :max-octets 10000000 :max-codings 5)
```

## Request-head checks

No backend sends a request that a CR, LF or NUL can split. `send` and
`send-async` call `check-request-head` on the final URL and the merged client
and request headers before the backend sees the request; `make-http-request`
already refuses a bad method or header. All signal `http-protocol-error`; the
report names the header, never its value.

```lisp
(http-protocol:check-request-head :get "/a" '(("x-a" . "1")))  ; => T
(http-protocol:http-token-p "x-request-id")                     ; => T
(http-protocol:valid-header-value-p (format nil "a~%b"))        ; => NIL
;; HTTP/2: :pseudo-headers-p t lets ":authority" etc. through the name check
```

## Cancel tokens

`(make-http-request … :token token)` (and `http:get-async url :token token`)
carries an event-protocol cancel token to the backend: canceling it aborts the
request and fails it with the token's reason. Only a backend with
`backend-supports-cancel-token-p` takes one; any other refuses the request
with `unsupported-operation`, so a token is never ignored.

## h2c

`:http-version :http/2` on an `http://` URL means HTTP/2 over cleartext with
prior knowledge (RFC 9113 §3.3), no Upgrade; `:auto` there stays HTTP/1.1.
Backends ask `(http2-prior-knowledge-p version scheme)`.

## Closing a client

`(close-http-client client)` closes a client of any backend; the backend
releases what it holds (method on `backend-close-client`, default: nothing).
`http:with-client` closes the client it made when its body exits.

## Cache-Control and freshness

`parse-cache-control` splits a Cache-Control value (RFC 9111 §5.2);
`response-freshness` gives the seconds a response stays fresh in a private
cache (§4.2): the first max-age less Age, never below 0; 0 for no-store, an
unqualified no-cache or an invalid max-age; NIL without max-age. s-maxage is
ignored (shared caches only).

```lisp
(http-protocol:parse-cache-control "max-age=60, no-cache=\"set-cookie\", Public")
;; => (("max-age" . "60") ("no-cache" . "set-cookie") ("public"))
(http-protocol:response-freshness response) ; Cache-Control: max-age=60, Age: 10 => 50
```

**Brief:** [cl-stack `docs/capabilities/http-protocol.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/http-protocol.md)

## Tracking

[cl-stack#30](https://github.com/egao1980/cl-stack/issues/30) · [#47](https://github.com/egao1980/cl-stack/issues/47)

## Publish

Source-only OCI publish is centralized in [`cl-stack-systems`](https://github.com/egao1980/cl-stack-systems)
(`imports/http-protocol/qlfile` pin + shared `publish.yml`). Packaging metadata lives in the `.asd`
(`auto-package-spec`):

```bash
gh workflow run publish.yml -R egao1980/cl-stack-systems -f import=http-protocol
```

