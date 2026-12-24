---
system: encoding-protocol
test-system: encoding-protocol/tests
---

# Japanese and Chinese charsets match Python (issue #8)

https://github.com/egao1980/encoding-protocol/issues/8

Today `shift_jis` resolves to Babel's `:cp932`, `gb2312` to `:gbk` and
`euc-jp` to Babel's `:eucjp`. None of the five matches Python: Babel's CP932
maps 81 60 to U+301C (Python cp932: U+FF5E) and has no U+0080; Babel's EUC-JP
has no JIS X 0212; GBK and GB2312 differ from Python on many code points.

## Locked decisions

- **One encoding per Python codec, by name.** No strict flag on
  `encode` / `decode`. Five canonical keywords, each equal to Python's codec of
  the same name on every BMP code point and every octet sequence:

  | Keyword | Python codec | Names (`normalize-encoding` / `find-encoding`) |
  |---|---|---|
  | `:shift-jis` | `shift_jis` | `shift_jis` `shift-jis` `shiftjis` `sjis` `s_jis` `x-sjis` `csshiftjis` |
  | `:cp932` | `cp932` | `cp932` `932` `ms932` `mskanji` `ms_kanji` `windows-31j` `cswindows31j` |
  | `:gb2312` | `gb2312` | `gb2312` `csgb2312` `gb2312-80` `gb2312-1980` `euc-cn` `euccn` `x-euc-cn` `eucgb2312_cn` `chinese` `csiso58gb231280` `iso-ir-58` |
  | `:gbk` | `gbk` | `gbk` `x-gbk` `cp936` `936` `ms936` `windows-936` |
  | `:euc-jp` | `euc_jp` | `euc-jp` `eucjp` `x-euc-jp` `ujis` `u-jis` `cseucpkdfmtjapanese` |

  The keyword `:eucjp` names `:euc-jp` too (same lookup key). Babel's own
  `:eucjp` / `:cp932` / `:gbk` mappings are no longer what these names
  resolve to; ours replace them (registered with Babel like `:big5`, kept off
  `babel-encodings:list-character-encodings` per `*private-babel-encodings*`).
- **Errors as today.** An unencodable character is `encoding-transcode-error`
  naming `U+XXXX` and its index; an invalid or truncated sequence is
  `encoding-transcode-error`. Restarts unchanged.
- **Tables generated from Python.** Extend `tools/gen-charsets.py` (model
  checked against Python over every sequence before it writes, as for big5 /
  gb18030). Tables follow the existing on-demand system pattern
  (`*optional-charsets*`, a secondary system each, all pulled in by
  `encoding-protocol/cjk`).
- **Mail labels.** WHATWG maps the label `shift_jis` to windows-31j and
  `gb2312` to GBK. That mapping belongs to the caller (mail-protocol /
  mime-protocol), not here. No backward-compat aliases: the implementing lane
  fixes its own dependents in the same work (search
  `gh search code shift_jis --owner egao1980`: mail-protocol, mime-protocol,
  xml-protocol, http-protocol tests, cl-stack-demos `harness/text-non-bmp`).
- **Docs.** README charset table and the paragraph under it; the
  "Charset names" row of `cl-stack/docs/capabilities/encoding-protocol.md`
  in a separate docs PR. Minor version bump (names resolve differently).

## Acceptance

`tests/strict-cjk-test.lisp` (fixtures `tests/fixtures/strict-cjk.sexp`, from
`tools/gen-strict-cjk-fixtures.py`, Python 3.12), plus the updated
`charset-alias` and `find-encoding-resolves-known-names`. All other tests stay
green. At contract time 52 of 649 cases failed, all in those tests.
