---
system: encoding-protocol
test-system: encoding-protocol/tests
brief: ../cl-stack/docs/capabilities/encoding-protocol.md
---

# LEB128 (encoding-protocol#57)

Implement the brief's **LEB128** row in the core `encoding-protocol` system
(a new `src/leb128.lisp`, exported from the package), graded by
`tests/leb128-test.lisp`:

- `encode-uleb128`, `encode-sleb128` `(value &key bits into)`: minimal
  encoding appended to INTO (octet vector with a fill pointer, fresh when NIL),
  returned. Out-of-range VALUE for BITS (or negative for unsigned):
  `encoding-encode-error`, nothing appended.
- `decode-uleb128`, `decode-sleb128` `(octets start &key end bits)`:
  `(values integer next-index)`. BITS NIL = unbounded. With BITS: at most
  ceil(BITS/7) octets; unused bits of the last octet must be zero (unsigned) or
  copies of the sign bit (signed). Any `(vector (unsigned-byte 8))`.
- Conditions in `src/conditions.lisp`: `leb128-decode-error`
  (`encoding-decode-error`; readers `leb128-decode-error-position`, the index
  of the integer's first octet, and `leb128-decode-error-bits`),
  `leb128-too-long`, `leb128-too-large`, and `leb128-truncated`, which is both
  a `leb128-decode-error` and an `encoding-truncated-input` (its
  `encoding-truncated-input-position` is the same start index).
- Fast on SBCL for the common bounded case (fixnum arithmetic when BITS <= 56
  or so); no consing beyond the result on encode into a supplied vector.
- README: a LEB128 section next to prefixed integers; bump the system version
  to 0.16.0.
