---
system: encoding-protocol
test-system: encoding-protocol/tests
---

# A character stream over a binary stream (issue #54)

https://github.com/egao1980/encoding-protocol/issues/54

mail-backend-smtp reads and writes SMTP through
`flexi-streams:make-flexi-stream` (Latin-1, LF) over io-socket's binary
stream. The stack's own layer replaces it.

## Locked decisions

- **Where.** A secondary system `encoding-protocol/text-stream`
  (`src/text-stream.lisp`, already in the `.asd`), depending on
  `encoding-protocol` and `trivial-gray-streams`. The core stays Babel-only.
  Symbols are exported from the `encoding-protocol` package (as the hpack
  system's are).
- **API.**
  - `(make-text-stream binary &key (encoding :utf-8) (line-end :lf))` → a
    `text-stream`. BINARY is any stream of `(unsigned-byte 8)`, input, output
    or both. ENCODING is any name `normalize-encoding` takes; an unknown one
    signals `encoding-unknown-encoding`.
  - `text-stream` (class), readers `text-stream-underlying` (BINARY) and
    `text-stream-encoding` (the canonical keyword).
- **Encodings.** Single-octet text charsets (ASCII, ISO-8859-x, cp125x,
  koi8-x, cp437, cp866, mac-roman, tis-620, cp874, …) and `:utf-8` (with the
  existing incremental UTF-8 decoder). Anything else, a transfer encoding or
  another multibyte charset, signals an `encoding-error` from
  `make-text-stream`.
- **Characters.** An octet sequence that does not decode, or a character
  the encoding cannot hold, signals `encoding-transcode-error` (at the write
  or at the latest at `finish-output`). Input ending inside a UTF-8 character
  is the same error.
- **Bivalent.** `stream-element-type` is a subtype of `character`, but
  `read-byte`, `write-byte` and octet `write-sequence` work and keep order
  with the character operations. `read-char` takes exactly the octets of one
  character, so `read-byte` after it gets the next octet. `peek-char`,
  `unread-char`, `read-char-no-hang`, `read-line` work.
- **Line ends.** `:lf` (default): no translation. `:crlf`: `#\Newline` is
  written as CR LF; CR LF reads as one `#\Newline`, a lone LF also reads as
  `#\Newline`, a lone CR stays `#\Return`. Any other value is an `error`
  at construction.
- **Pass-through.** `finish-output`, `force-output` reach BINARY. `close`
  flushes pending output, then closes BINARY with the same `:abort`.
- **Dependents.** mail-backend-smtp (mail-protocol) drops flexi-streams for
  `make-text-stream` … `:encoding :iso-8859-1`: filed there when this ships.
  io-protocol's private UTF-8 character view may move onto it later (not part
  of this slice).
- **Ship.** Minor version bump; README section; a row in
  `cl-stack/docs/capabilities/encoding-protocol.md` (separate docs PR); a
  demo in `cl-stack-demos/harness/encoding` (new public API).

## Acceptance

`tests/text-stream-test.lisp` (an in-memory Gray binary stream records
what reaches BINARY). All other tests stay green. At contract time the ten
`text-stream-*` tests failed (undefined `make-text-stream`); nothing else.
