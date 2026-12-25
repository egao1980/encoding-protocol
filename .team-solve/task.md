---
system: encoding-protocol
test-system: encoding-protocol/tests
---

# Text streams over multi-byte charsets and UTF-16 / UTF-32 (issue #91)

https://github.com/egao1980/encoding-protocol/issues/91

process-backend-uiop#65: `launch` under a GB18030 / Big5 locale needs a
character stream over the child's octet pipes. `make-text-stream` (0.19.0)
takes single-octet charsets and UTF-8 only.

## Locked decisions

- **API.** No new symbols. `make-text-stream` accepts, besides today's
  encodings: Shift_JIS, CP932, EUC-JP, GBK, GB2312, GB18030, Big5, EUC-KR,
  CP949 (the library's charset systems; load them as `decode` does) and
  UTF-16LE / UTF-16BE / UTF-32LE / UTF-32BE. `text-stream-encoding` returns
  the canonical keyword.
- **Still refused** with `encoding-error`: transfer encodings, stateful
  ISO-2022-JP, and the BOM forms `:utf-16` / `:utf-32` (follow-up issue when
  this ships).
- **Same stream contract as 0.19.0.** READ-CHAR takes exactly the octets of
  one character; READ-BYTE then gets the next octet; UNREAD-CHAR (and so
  PEEK-CHAR) puts the character's octets back; the only read-ahead is the
  pushback octet queue. Every write call hands its octets to BINARY before it
  returns; a character the charset cannot hold signals
  `encoding-transcode-error` from that call, before any of its octets reach
  BINARY (restarts USE-VALUE, CONTINUE as today).
- **Decoding.** Characters equal `decode` of the same octets. Ill-formed
  input splits as Python's `errors="replace"` (and this library's charset
  decoders in Babel replacement mode): one `encoding-transcode-error` per
  U+FFFD Python would give; USE-VALUE returns a character in its place,
  CONTINUE skips it. Octets that end the bad unit without belonging to it
  (Shift_JIS `81 20`: the `20`) are read again. Input that ends inside a
  character is one error. UTF-16 / UTF-32 are the library's own here (Babel's
  replacement mode loses the octet after a lone surrogate, see #53).
- **No private tables.** Use the charset knowledge the library has (the
  charset engine, `incomplete-tail-length`, Babel encodings).
- **Line ends** are characters: `:crlf` writes CR LF encoded in the charset
  (UTF-16LE: `0D 00 0A 00`) and reads it as one `#\Newline`.
- **Ship.** Minor version bump; README text-stream section; a row in
  `cl-stack/docs/capabilities/encoding-protocol.md` (separate docs PR); the
  `cl-stack-demos/harness/encoding` text-stream demo reads and writes
  GB18030. Then process-backend-uiop#65 uses it.

## Acceptance

`tests/text-stream-multibyte-test.lisp`. All other tests stay green. The
contract changes one existing assertion in `text-stream-test.lisp`
(`text-stream-encoding-names`): the refused multibyte example is now
`"iso-2022-jp"` (was `"shift_jis"`).

At contract time nine tests fail (`make-text-stream` refuses the
encodings): every `text-stream-multibyte-*` test except
`text-stream-multibyte-refused`. Expected octets come from `encode`;
ill-formed cases from Python 3.12 `errors="replace"`, checked 2026-12-25.
