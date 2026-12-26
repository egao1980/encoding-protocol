---
system: encoding-protocol
test-system: encoding-protocol/tests
---

# Text stream defaults from the current locale (issue #84)

https://github.com/egao1980/encoding-protocol/issues/84

locale-protocol 0.2.0 carries the text encoding and the line end as locale
parameters (`:encoding`, `:line-end`; user decision cl-stack#1083, global
default = the OS locale). `make-text-stream` should take both from the
current locale when the caller does not give them.

## Locked decisions

- **Dependency.** `encoding-protocol/text-stream` depends on
  `(:version "locale-protocol" "0.2.0")` (uiop only). The core system
  `encoding-protocol` does not.
- **make-text-stream.** Lambda list becomes
  `(binary &key encoding line-end)`. ENCODING NIL or left out:
  `(stack-locale:locale-parameter :encoding)`. LINE-END NIL or left out:
  `(stack-locale:locale-parameter :line-end)`. Both are read once, when the
  stream is made; the stream keeps them after the binding ends. Explicit
  values are used as today. `text-stream-encoding` returns the canonical
  keyword (`:windows-1251` → `:cp1251`), as today.
- **Errors.** A locale encoding goes through the same checks as an explicit
  one: unknown → `encoding-unknown-encoding` (with its restarts); a transfer
  encoding or an unsupported multibyte charset → `encoding-error`. A
  locale line end other than `:lf` / `:crlf` → `type-error`, as
  `check-type` gives for an explicit one.
- **`*encoding*`** plays no part in text streams (as today).
- **String codecs stay UTF-8.** `encode`, `decode`, `decode-octets`,
  `encode-to-octets`, `incomplete-tail-length` without `:encoding` keep
  today's chain (`*encoding-backend*`, then `*encoding*`, default `:utf-8`).
  Reason: they serve data and wire formats (JSON, HTTP, MIME parts), which are
  UTF-8 or name their charset; Python's `bytes.decode` / `str.encode` and
  Java 18+ (JEP 400) default to UTF-8 too. A caller who wants the locale
  passes `(stack-locale:locale-parameter :encoding)`. No `:locale`
  pseudo-encoding: `%normalize-name` turns an untrusted string `"locale"` into
  the existing keyword `:locale`, so a MIME `charset=locale` would pick the
  host locale.
- **Ship.** Minor version bump (0.21.0); README text-stream section
  ("Defaults come from the current locale"); a row in
  `cl-stack/docs/capabilities/encoding-protocol.md` (separate docs PR);
  the `cl-stack-demos/harness/encoding` text-stream demo shows a stream made
  under `with-locale-parameters` (`:windows-1251`, `:crlf`).
- **Dependents.** mail-protocol's SMTP backend passes `:encoding` and
  `:line-end` explicitly: no change. No published caller relies on the old
  `:utf-8` / `:lf` defaults (searched 2026-12-25).

## Acceptance

`tests/locale-default-test.lisp`. All other tests stay green. The contract
also pins the two default-dependent cases of `tests/text-stream-test.lisp`
under `(stack-locale:with-locale-parameters (:encoding :utf-8 :line-end :lf) …)`
so they do not depend on the host locale (Windows root locale is `:crlf`).

At contract time these fail: `locale-text-stream-encoding-default`,
`locale-text-stream-line-end-default`, `locale-text-stream-nil-is-default`,
`locale-text-stream-read-at-creation`, `locale-text-stream-unknown-encoding`.
`locale-text-stream-explicit-wins` and `locale-codecs-stay-utf-8` pass before
and after. Nothing else fails.
