---
system: encoding-protocol
test-system: encoding-protocol/tests
---

# Decode a buffer cut mid-character (issue #79)

https://github.com/egao1980/encoding-protocol/issues/79

process-backend-uiop keeps at most `:output-limit` bytes of a child's
output and decodes them. The cut can split a character. Today only UTF-8 has
a helper (`utf-8-incomplete-tail-length`); UTF-16, Shift_JIS, GB18030, ...
output cut mid-character fails to decode (process-backend-uiop#55).

## Locked decisions

- **API.**
  - `(incomplete-tail-length octets &key encoding (start 0) end)` → an
    integer ≥ 0: how many octets at the end of OCTETS [START, END) begin a
    well-formed character (or escape sequence) that END cuts short. 0 when
    the range ends on a character boundary. Exported from `encoding-protocol`
    (the export is already in `src/package.lisp`).
  - `decode-octets` takes `:incomplete`, `:error` (default: today's
    behaviour) or `:drop`. With `:drop` it decodes OCTETS without that tail
    and returns `(values string dropped)`, DROPPED being the tail length (0
    for a whole buffer). Any other value: `type-error`.
  - `decode` (the generic) keeps its lambda list; only `decode-octets`
    grows the keyword.
- **Encoding.** ENCODING is any name `normalize-encoding` takes; left out,
  the current default, as `decode-octets` uses it (`*encoding*`). An unknown
  name signals `encoding-unknown-encoding`. A transfer encoding (`:base64`,
  ...) signals `encoding-error` from `incomplete-tail-length` and from
  `decode-octets :incomplete :drop`.
- **Every text encoding the library knows.** Single-octet charsets: always
  0. UTF-8: equal to `utf-8-incomplete-tail-length`. UTF-16LE / BE: an odd
  octet, a high surrogate without its low one (2 or 3 octets). UTF-32LE /
  BE: length mod 4. Multi-byte CJK (Shift_JIS, EUC-JP, GB18030, GBK, Big5,
  EUC-KR, ...): a lead octet or a partial sequence at a character boundary,
  found by scanning from START (trail octets overlap lead ranges).
  ISO-2022-JP (stateful): a cut escape sequence, or a cut double-byte
  character in a double-byte mode; ending in a double-byte mode without the
  reset escape is complete.
- **Ill-formed input is not a cut.** A tail that is not the prefix of any
  well-formed character counts 0, so `:drop` still signals
  `encoding-transcode-error` for it. Malformed octets before the tail signal
  as without `:drop`.
- **No private tables.** Use the charset knowledge the library already has
  (Babel encodings and the library's own charset systems).
- **Dependents.** process-backend-uiop#55 calls
  `decode-octets … :incomplete :drop` for a cut capture, for every encoding,
  and drops its UTF-8-only branch: filed there when this ships.
- **Ship.** Minor version bump; README section; a row in
  `cl-stack/docs/capabilities/encoding-protocol.md` (separate docs PR); a
  demo in `cl-stack-demos/harness/encoding` (new public API).

## Acceptance

`tests/incomplete-test.lisp`. All other tests stay green. At contract time
the thirteen `incomplete-*` / `decode-octets-*` tests failed (undefined
`incomplete-tail-length`, unknown `:incomplete` keyword); nothing else.
Expected values come from per-character encodings and today's decoder on
whole prefixes, checked in a live image.
