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

## Retry loop for backends

`(call-with-retry request client thunk &key (sleep #'sleep))` (0.14.0, #120)
runs THUNK, one attempt that returns the response, under the request's or
client's `:retry` policy. Every backend's `send` uses it, so `:retry` means the
same everywhere.

```lisp
(http-protocol:call-with-retry request client
                               (lambda () (send-once request)))
```

- A retryable status closes a streamed body, waits `retry-delay-seconds`
  (Retry-After included) and tries again. An `http-error` is tried again when
  `retry-should-retry-p` says so.
- Tries used up: the last response, or the last condition. A condition that is
  not retried reaches the caller's handlers with THUNK's restarts in place.
- A request whose body is a stream is tried once: the first attempt read it.

`(accept-encoding-header-value spec)` (#121) turns a request's
`:accept-encoding` (`:default`, T, NIL, a string, a coding or a list) into the
header value.

## Cookies

A client's jar keeps what the server sets. Request `:cookies` as an alist go
out with that request (and its redirects) only (0.14.0, #125): they win over a
client cookie of the same name and never enter the client's jar. A `cookie-jar`
there replaces the client's for the request.

## Text bodies

`(response-data response)` of a `text/*` body, or with `:text`, decodes with the
charset of Content-Type (0.14.0, #129): UTF-8 without one or with an unknown
name. Octets that do not decode signal `encoding-transcode-error`.
A streamed body (`:want-stream t`) is read to its end and closed, for every type
(0.15.1, #132).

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

Which headers hold a credential is [redaction-protocol](https://github.com/egao1980/redaction-protocol)'s
`secret-key-p` (0.16.0): also `X-Amz-Security-Token` and `X-Client-Secret`. `redact-proxy-url` gives
`https://[REDACTED]@proxy.corp:8443`.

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

## System proxy on Windows (0.17.0, #137)

`http-protocol` depends on protocols only; you load the backends. Reading the
Windows proxy settings from the registry runs `reg query`, so it needs a
`process-protocol` backend. Before 0.17.0 `process-backend-uiop` came with
`http-protocol`; now name one yourself:

```lisp
:depends-on ("http-protocol" "process-backend-uiop")
```

Without one, the lookup signals the warning `system-proxy-unavailable` and goes
on: requests still work, with `HTTPS_PROXY` / `HTTP_PROXY` / `ALL_PROXY` /
`NO_PROXY` and any `:proxy` you give, but not the proxy, the exceptions or the
PAC URL set in the Windows settings. `:use-system-proxy nil` skips the lookup.
To refuse such requests, turn the warning into an error with `handler-bind`.
Other systems never read a registry and need no process backend.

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

## HTTP/1.1 wire codec, server side (0.12.0, #108)

What a server backend on the stack's own sockets needs to read requests and
write responses (http-server-protocol#49). Octets in and out: every stream here
is a binary `(unsigned-byte 8)` stream. Field octets are ISO-8859-1, one octet
per character.

- **`read-request-head (stream &key (max-head-octets *max-request-head-octets*))`**
  → `(values method target version headers)`, or a single NIL when STREAM is at
  EOF before any octet (a keep-alive peer went away).
  - METHOD and TARGET: strings as sent (method case kept). VERSION: `:http/1.0`
    or `:http/1.1`; `HTTP/1.N` with N ≥ 2 reads as `:http/1.1`.
  - HEADERS: a list of `(name . value)`, NAME lower-cased, VALUE with leading
    and trailing SP / HTAB removed, repeats and order kept.
  - Reads exactly the head: the stream is left at the first body octet.
  - Empty lines before the request line are skipped. Lines end in CRLF; a bare
    CR or LF is refused.
  - `*max-request-head-octets*` (default 65536) counts every octet of the head,
    CRLFs and skipped empty lines included; exactly at the limit is fine. The
    limit is a positive integer (`type-error` otherwise).
- **Refused heads** signal a subclass of `http-request-error` (itself an
  `http-protocol-error`). `request-error-status` is the status a server answers
  with (initarg `:status`):

  | Condition | Status | When |
  |-----------|--------|------|
  | `bad-request-line` | 400 | not `method SP target SP HTTP/D.D` with single spaces; method not a token; target empty or with an octet outside 0x21–0x7E; malformed version |
  | `bad-request-line` | 505 | `HTTP/M.N` with M ≠ 1 |
  | `bad-header-field` | 400 | no colon, empty or non-token name, space before the colon, obs-fold line, a control octet other than HTAB in a value (NUL, CR, DEL, ...); HTTP/1.1 with no Host or more than one |
  | `incomplete-request-head` | 400 | EOF after the first octet and before the empty line |
  | `request-head-too-large` | 431 | over the limit; stops reading at the limit |
  | `bad-body-framing` | 400 / 501 | see `request-body-framing` |
  | `bad-request-body` | 400 | bad chunked syntax, EOF inside a body |

  Reports name the field, never its value (it may be a secret).
- **`request-body-framing (headers)`** → `(values kind length)`, RFC 9112 §6.3
  for requests. HEADERS as `read-request-head` gives them (names compared
  case-insensitively).
  - `:none nil`: no Content-Length, no Transfer-Encoding (no body).
  - `:length n`: one Content-Length field, digits only; a list of the same
    number in that field is one length.
  - `:chunked nil`: Transfer-Encoding is exactly `chunked` (case ignored).
  - `bad-body-framing` 400: both headers; a repeated Content-Length field,
    even with equal values; differing or non-digit lengths
    (`+5`, `-1`, empty); chunked not last, chunked twice, an empty coding, or
    Transfer-Encoding without chunked. 501: another coding before a final
    chunked.
- **`make-chunked-input-stream (stream &key (max-line-octets *max-chunk-line-octets*))`**:
  the decoded body. Sizes in hex (`0-9 A-F a-f` octets), chunk extensions
  ignored, trailers read and dropped. EOF after the last chunk's final CRLF,
  and STREAM is left right there (the next request head can be read). `close`
  does not close STREAM. Bad syntax or EOF: `bad-request-body`.
  - `*max-chunk-line-octets*` (default 8192) bounds each chunk-size line
    (extensions and CRLF included) and the whole trailer section (its final
    CRLF included); exactly at the limit is fine, over it is
    `bad-request-body`. A positive integer.
- **`make-content-length-input-stream (stream length)`**: exactly LENGTH
  octets, then EOF; STREAM left after them, not closed by `close`. EOF before
  LENGTH: `bad-request-body`.
- **`make-chunked-output-stream (stream &key trailers (buffer-size *http-stream-buffer-size*))`**:
  - octets are buffered; a chunk goes out when the buffer is full and on
    `finish-output` / `force-output` (which then flush STREAM) and `close`;
  - nothing buffered → nothing written (an empty chunk would end the body);
  - sizes in lower-case hex;
  - `close` writes `0 CRLF`, the trailers, `CRLF`, finishes STREAM and does
    not close it; `close :abort t` drops the buffer and writes nothing more;
  - `chunked-output-stream-trailers` (setf-able) holds the trailers until
    `close`. Trailers and response fields: `(name . value)`, a keyword name
    goes out lower-cased, a string name as given, a value is `princ`ed.
- **`write-response-head (stream status headers &key (version :http/1.1) reason)`**
  writes `HTTP/1.1 SP status SP reason CRLF`, each field `name: value CRLF`, and
  `CRLF`. No flush. REASON defaults to the RFC 9110 §15 phrase, else empty (the
  SP stays). STATUS not an integer in 100–999 is a `type-error`. A non-token or empty name, or
  a value with a control octet other than HTAB or a character above 255, is an
  `http-protocol-error` before any octet is written.
- **Not in this slice:** moving http-backend-async's response parsing to these
  functions (follow-up there). The name and value checks are the ones
  `http-token-p` / `valid-header-value-p` export (#95).

Tests: `tests/wire-test.lisp`.

## Request-target and Host, server side (0.14.0, #117)

`parse-request-target (string)` → `(values form path query authority)`
(RFC 9112 §3.2); `parse-host-field (string)` → `(values host port)`
(RFC 9110 §7.2), for a Host field or an HTTP/2 `:authority`.

```lisp
(http-protocol:parse-request-target "/a%20b?q=1")        ; => :ORIGIN "/a%20b" "q=1" NIL
(http-protocol:parse-request-target "http://h:80/a")     ; => :ABSOLUTE "/a" NIL "h:80"
(http-protocol:parse-request-target "example.com:443")   ; => :AUTHORITY NIL NIL "example.com:443"
(http-protocol:parse-request-target "*")                 ; => :ASTERISK NIL NIL NIL
(http-protocol:parse-host-field "[::1]:8080")            ; => "[::1]" 8080
```

- Raw strings, nothing is decoded. QUERY is NIL without a `?`, `""` after a
  bare one. An absolute-form without a path has path `/`.
- Refused with `bad-request-line` (400): a fragment, an octet outside
  0x21–0x7E, userinfo, an empty or bad host, an authority-form without a port.
- HOST keeps the brackets of an IPv6 literal; PORT is NIL when missing or empty
  (`host:`). An empty field gives NIL, NIL. Anything else is `bad-header-field`
  (400).

## Conditional and range requests, server side (0.14.0, #116)

RFC 9110 §8.8.3, §13.1, §14.1.2.

```lisp
(http-protocol:parse-entity-tags "\"a\", W/\"b\"")   ; => two ENTITY-TAGs; "*" => :ANY
(http-protocol:entity-tag-match-p "\"b\"" tags :weak t) ; If-None-Match => T
(http-protocol:entity-tag-match-p "\"b\"" tags)         ; If-Match, strong => NIL
(http-protocol:parse-byte-ranges "bytes=0-499, -500")   ; => ((0 . 499) (:SUFFIX . 500))
(http-protocol:resolve-byte-range '(:suffix . 500) 10000) ; => 9500 9999
```

- `parse-entity-tag` reads one tag, NIL when it is none: an If-Range value is
  then a date (`datetime-protocol:parse-http-date`).
- Malformed entity-tags are dropped from the list. A Range with another unit or
  any malformed range is NIL: ignore the field.
- `resolve-byte-range` gives inclusive positions, or `:unsatisfiable` (416).

**Brief:** [cl-stack `docs/capabilities/http-protocol.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/http-protocol.md)

## Spans and log lines (0.15.0, #122)

`send` and `send-async` record one client span and a few log lines per request, whatever the backend. Without a telemetry backend (`telemetry-protocol`'s default is a no-op) there is no span.

- Span: named after the method, `:kind :client`, child of the caller's current span. Attributes: `http.request.method`, `url.scheme`, `server.address`, `server.port`, `http.response.status_code`, `error.type`. A status of 400 and up, or a condition, gives status `:error`.
- A streamed response: the span ends at the headers.
- Retries: an `http.retry` event on the span. A backend whose `send` runs on `send-async` also gets a child span per attempt.
- Log (`log-protocol`): request, response and retry at `:debug`; a failed request at `:warn`, with the condition's type.
- Never recorded: headers, userinfo, path, query string, condition text.

```lisp
;; an exporter that sends its data over http-protocol must not trace itself
(let ((http-protocol:*http-telemetry* nil))
  (http:post "https://collector.example/v1/traces" :content payload))
```

## Trace context to the server (0.16.0, #135)

A server can make its spans children of the client's when the request carries `traceparent`. By default nothing is sent: trace ids and baggage must not reach an outside host by accident.

```lisp
(make-http-client backend :trace-context '("api.internal" "billing.internal")  ; T: every host
                          :trace-baggage '("tenant"))
(http:get url :trace-context t)    ; one request; NIL turns the client's setting off
```

- Headers: `traceparent` and `tracestate` of the request's span, or of the current span when the request has none.
- `:trace-baggage`: only what you name, as `stack-telemetry:inject-trace-context` takes it. It goes only where `:trace-context` allows.
- A `traceparent`, `tracestate` or `baggage` header of your own stays as it is.
- Redirects: the headers stay with the first origin (scheme, host, port), like `Authorization`. A backend says that it does this with `backend-drops-trace-context-p`. With one that does not, the request is an `unsupported-operation` error unless `:max-redirects` is 0.

## Tracking

[cl-stack#30](https://github.com/egao1980/cl-stack/issues/30) · [#47](https://github.com/egao1980/cl-stack/issues/47)

## Publish

Source-only OCI publish is centralized in [`cl-stack-systems`](https://github.com/egao1980/cl-stack-systems)
(`imports/http-protocol/qlfile` pin + shared `publish.yml`). Packaging metadata lives in the `.asd`
(`auto-package-spec`):

```bash
gh workflow run publish.yml -R egao1980/cl-stack-systems -f import=http-protocol
```

