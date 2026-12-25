---
system: http-protocol
test-system: http-protocol/tests
brief: README.md
---

# HTTP/1.1 wire codec, server side (egao1980/http-protocol#108)

Implement the README section "HTTP/1.1 wire codec, server side (#108,
contract)":

- `read-request-head`, `*max-request-head-octets*`, `request-body-framing`;
- `make-chunked-input-stream`, `make-content-length-input-stream`;
- `make-chunked-output-stream`, `chunked-output-stream-trailers`;
- `write-response-head`;
- conditions `http-request-error` (reader `request-error-status`, initarg
  `:status`), `bad-request-line`, `bad-header-field`,
  `incomplete-request-head`, `request-head-too-large`, `bad-body-framing`,
  `bad-request-body`.

The symbols are already exported from `src/package.lisp` (part of the
contract). Put the code in a new `src/wire.lisp` (after `buffered-stream` and
`conditions` in the `.asd`; the streams are trivial-gray-streams classes like
the others in `src/`). No new dependencies.

Sealed tests: `tests/wire-test.lisp` (38 tests). The rest of the suite stays
green.

After verify: version 0.11.0 in the `.asd` (new API), a README "Changes"
line if the README has one, then ship; http-server-protocol#49 raises its
`http-protocol` floor to 0.11.0. Follow-up to file on http-backend-async:
read its response status line / headers with these functions where they fit.
