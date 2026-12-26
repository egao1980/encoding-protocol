# encoding-protocol

Text encodings (Babel, default **UTF-8**) and transfer encodings for [cl-stack](https://github.com/egao1980/cl-stack): RFC 4648 (Base16/32/64), RFC 2045 quoted-printable, classic byte RLE and the HPACK Huffman code. HTTP header compression (HPACK, QPACK) is in secondary systems.

One `encode` / `decode` GF pair. Family decides polarity:

- **`:text`** (`:utf-8` default, `:ascii`, `:iso-8859-1`, plus any Babel charset) — string → bytes
- **RFC 4648 / QP** — bytes → string (pass `:encoding` explicitly)
- **`:rle`** — octets → octets
- **`:html`** / **`:html-attribute`** — string → string (character references)

Not HTTP `Content-Encoding` (gzip / br / zstd / snappy). Parquet hybrid RLE/bit-packing stays in `arrow-protocol`.

For RFC 4648 encodings, both `encode` and `encode-to-octets` accept `:columns` and `:line-break`. Use `:columns 76` for MIME with the default `:crlf`, or `:columns 64 :line-break :lf` for a PEM body. Breaks go between lines only. Omit `:columns` for one continuous string.

If you specialize `encode`, accept the new `:line-break` keyword or use `&allow-other-keys` in your method.

As [`serdes-protocol`](https://github.com/egao1980/serdes-protocol) formats (`:base64`, `:html` and the rest): load `serdes-protocol/encoding` (0.25.0; it was `encoding-protocol/serdes` here). The core system depends only on Babel (implementation, not a consumer API).

```lisp
(asdf:load-system "encoding-protocol")   ; nick stack-encoding

(stack-encoding:encode "hello")                           ; UTF-8 octets
(stack-encoding:decode #(104 101 108 108 111))            ; "hello"

(stack-encoding:encode #(102 111 111) :encoding :base64)  ; "Zm9v"
(stack-encoding:decode "Zm9v" :encoding :base64)          ; #(102 111 111)
(stack-encoding:encode "f" :encoding :base32)             ; "MY======"
(stack-encoding:encode #(#xff #xef) :encoding :base64url :pad nil) ; "_-8"

(encode #(1 1 1 2) :encoding :rle)            ; #(3 1 1 2)
(rle-runs #(1 1 1 2 2))                       ; ((3 . 1) (2 . 2))
(encode #(61) :encoding :quoted-printable)    ; "=3D"
```

`encode-to-octets` returns byte results unchanged and converts string results to UTF-8. For example, `(encode-to-octets "abc" :encoding :base64)` returns `#(89 87 74 106)`, the bytes for `YWJj`. For quoted-printable, omit `:columns` for the default width of 76 or pass `:columns nil` to disable wrapping.

Decoding reads octet input one character per octet (0.13.0): an octet over `#x7F` in Base16/32/64 is an invalid character (`encoding-decode-error`, with the usual `continue` / `use-value` restarts), and every failure of a transfer decoder is an `encoding-error`. Quoted-printable follows RFC 2045 §6.7: 8-bit octets pass through, space and tab at the end of a line are deleted, `=` followed by blanks and a line break (or by blanks and the end of the input) is a soft line break, and `=` not followed by two hex digits signals `encoding-decode-error` with a `continue` restart that keeps the `=`. `tests/fixtures/quoted-printable.sexp` (`tools/gen-qp-fixtures.py`) holds the RFC answers beside Python's `quopri` (12 of 20 agree), `binascii.a2b_qp` (12 of 20) and Java commons-codec (11 of 20).

On ABCL, `:utf-8`, `:latin-1`, `:ascii` and UTF-16 / UTF-32 (BOM, LE, BE) text goes through `java.nio.charset` (15 MB in well under a second; Babel took ~70 s there). Strings with a surrogate pair encode as one 4-octet UTF-8 sequence. Input Java rejects (a lone surrogate, an unmappable character, ill-formed octets) falls back to Babel, so errors and conditions are the same as on other Lisps.

### Code points past U+FFFF (0.12.0)

ABCL's `char-code-limit` is `#x10000`, so U+1F600 cannot be one character there. ABCL strings hold it as Java does: a UTF-16 surrogate pair of two characters. Every codec here follows that on ABCL: UTF-8/16/32, GB18030, the UTF-8 decoders (`decode-utf-8-strict`, lenient, incremental), `percent-decode` and HTML character references (`&#x1F600;`, `&Afr;`) decode such a code point to its pair, and encode the pair back to the same octets. Nothing is cut to 16 bits. SBCL, CCL and ECL give one character, as before.

```lisp
(code-point-string #x1F600)                   ; 1 character, or 2 on ABCL
(string-code-points (decode (coerce #(#xF0 #x9F #x98 #x80) '(vector (unsigned-byte 8)))))  ; (#x1F600)
```

- Portable code builds such text with `code-point-string` (not `code-char`) and walks it with `string-code-points` (not `char-code`). `length` counts the pair as 2 on ABCL.
- ABCL 1.9.2 reads a 4-octet UTF-8 sequence in a source file as `?` and three U+FFFD: write non-BMP literals as `#.(code-point-string …)`.
- A lone surrogate, or a BMP-only charset (Shift_JIS, Big5, …) given a pair, fails as on other Lisps; the error names the surrogate.
- Under `babel-encodings:*suppress-character-coding-errors*`, ill-formed input to the fast-path charsets decodes with Java's U+FFFD replacement.

`:pad t` (default) is RFC-canonical. Decode ignores `SP` / `HT` / `CR` / `LF` unless `:strict t`. Invalid alphabet characters signal `encoding-decode-error` with `continue` (skip) and `use-value` (alphabet index).

## Base16 (0.9.0)

`encode` / `decode` with `:encoding :base16` (or `:hex`) take a typed fast path: about 57 ns for 32 octets on SBCL 2.6 (was 1.2 µs), 1 ms per MiB. `encode-base16` and `decode-base16` add `:start` / `:end`, and lower-case output:

```lisp
(encode-base16 #(171 205) :case :lower)          ; "abcd", as Python's bytes.hex()
(encode-base16 octets :start 4 :end 8)           ; 8 hex digits for octets 4-7
(decode-base16 "ABcd")                           ; #(171 205)
(decode-base16 "abc" :strict t)                  ; encoding-decode-error: odd digit count
```

Decoding takes either case. Whitespace, odd length and bad characters behave as in `decode`. Timings on SBCL, CCL, ECL and ABCL: `bench/base16.lisp`.

## Percent-encoding and strict UTF-8

RFC 3986 §2.1 over UTF-8 octets. The unreserved set is ASCII `A-Z a-z 0-9 - . _ ~`; every other octet becomes upper-case `%XX`.

```lisp
(percent-encode "ж/a b" :safe "/")   ; "%D0%B6/a%20b" (SigV4 path style)
(percent-decode "%C3%A9")             ; "é"
(percent-decode "%C0%AF")             ; encoding-decode-error: overlong "/"
(percent-decode-octets "%FF")         ; #(255), no text decode
(decode-utf-8-strict octets)          ; RFC 3629: no overlong forms, surrogates or > U+10FFFF
(decode octets :strict t)             ; same, through the GF
```

A malformed escape, a non-ASCII input character or invalid UTF-8 signals `encoding-decode-error`.

Since 0.17.0:

- Every decode error carries `encoding-decode-error-source` (the octets or text) and `encoding-decode-error-position` (where the bad item starts). The message no longer repeats them. `encoding-error-cause` holds a backend's own condition (Babel) under `encoding-transcode-error`.
- `decode-utf-8-strict` offers `continue` (U+FFFD for that maximal subpart, so continuing every time gives `decode-utf-8-lenient`'s answer) and `use-value` (a string or character for it). ASCII input is copied without decoding.
- `percent-decode-octets` offers `continue` (keep the `%`; a non-ASCII character's UTF-8 octets) and `use-value` (an octet or octet sequence). `:lenient t` takes the `continue` path without signalling; `percent-decode :lenient t` also decodes with U+FFFD.
- `encode-utf-8` always writes well-formed UTF-8 (a lone surrogate becomes U+FFFD); `utf-8-length` counts its octets.
- Quoted-printable errors offer `use-value`, and an odd RLE payload `continue` (drop the last octet).
- A `:start` / `:end` range outside the data signals `type-error` in every function that takes one (0.23.0). An `:end` past the fill pointer of a receive buffer used to read the old octets behind it.

```lisp
(percent-decode "100%" :lenient t)                  ; "100%"
(handler-bind ((encoding-decode-error #'continue))
  (decode-utf-8-strict #(97 #xC0 98)))              ; "a�b"
(encode-utf-8 "é")                                  ; #(195 169)
```

## Lenient and incremental UTF-8 (0.8.0)

For process output, terminals and other byte streams that may hold bad bytes or arrive in chunks. Each maximal subpart of an ill-formed sequence becomes one U+FFFD, as the WHATWG Encoding Standard and Python's `errors="replace"` do. Nothing signals.

```lisp
(decode-utf-8-lenient #(97 #xE0 #x80 98))      ; "a\uFFFD\uFFFDb"
(decode-utf-8-lenient octets :replacement nil)  ; drop bad bytes (errors="ignore")

;; A stream in chunks: a character cut by a chunk boundary completes in the next one.
(let ((d (make-utf-8-decoder)))
  (utf-8-decoder-feed d #(97 #xE2 #x82))        ; "a"
  (utf-8-decoder-feed d #(#xAC))                ; "€"
  (utf-8-decoder-finish d))                     ; "" (or "\uFFFD" for an open sequence)

;; Stateless: the caller keeps the cut tail.
(decode-utf-8-chunk #(97 #xE2 #x82))            ; "a", 1  (bytes 1..3 go to the next chunk)
(decode-utf-8-chunk #(97 #xE2 #x82) :final t)   ; "a\uFFFD", 3

;; Byte at a time (terminal parsers): a code point, NIL while a sequence is
;; open, or #xFFFD; REPROCESS true means step the same byte again.
(utf-8-decoder-byte d byte)                     ; => code, reprocess
(utf-8-decoder-flush d)                         ; end of input: #xFFFD or NIL
```

`utf-8-sequence-length` (length of the well-formed sequence at an index, or 0) and `utf-8-incomplete-tail-length` (bytes at the end a chunk cuts short) are the building blocks. Tests check every answer against Python (`tools/gen-utf8-fixtures.py`) and every chunk cut.

## Charsets

`:encoding` takes a keyword or a MIME / IANA charset name. Matching ignores case and punctuation (`"Shift_JIS"`, `"shift-jis"` and `:sjis` are one name), and `normalize-encoding` returns the canonical keyword (a Babel encoding name, except `:cp932` and `:gbk`; see below):

| Babel encoding | Names (with Python's aliases) |
|----------------|-------------------------------|
| `:utf-8` | `utf-8` `utf8` `u8` `cp65001` (also `:utf-8b`, `:utf-16[le/be]`, `:utf-32[le/be]`, `:ucs-2[le/be]`) |
| `:ascii` | `us-ascii` `ascii` `ansi_x3.4-1968` `iso646-us` `us` `cp367` |
| `:iso-8859-1` … `:iso-8859-16` | `iso-8859-N` `iso_8859-N` `latin1`…`latin10` `l1`… `cyrillic` `arabic` `greek` `hebrew` `thai` (no `-12`) |
| `:cp1251` / `:cp1252` | `windows-1251` / `windows-1252` |
| `:koi8-r` / `:koi8-u` / `:koi8-ru` | `koi8-r` `cskoi8r` / `koi8-u` / `koi8-ru` |
| `:ebcdic-us` / `:ebcdic-international` | `ibm-037` |
| `:cp1250` `:cp1253` … `:cp1258` | `windows-125N` `cp125N` `x-cp125N` |
| `:cp437` | `cp437` `ibm437` `437` `cspc8codepage437` (legacy ZIP names) |
| `:cp866` | `cp866` `ibm866` `csibm866` |
| `:mac-roman` | `macintosh` `mac-roman` `macroman` `csmacintosh` |
| `:tis-620` / `:cp874` | `tis-620` `tis620` `iso-ir-166` / `windows-874` `ms874` |

`normalize-encoding` never interns (0.13.0): an unknown name comes back as its keyword when that symbol already exists, else as the upcased, trimmed string, and `encode` / `decode` name that value in `encoding-unknown-encoding`. Before 0.13.0 it interned a new keyword. To test whether a name is known (a MIME `charset` parameter, an HTTP header) use `find-encoding` (0.6.0): the same canonical keyword, or `nil` when no encoding has that name, and it never interns a symbol. It loads an optional charset's system like `normalize-encoding`.

```lisp
(find-encoding "Shift_JIS")        ; => :SHIFT-JIS
(find-encoding "windows-31j")      ; => :CP932
(find-encoding "x-no-such-charset") ; => NIL, nothing interned
```

Each Japanese and Chinese name is the Python codec of that name (0.18.0): `shift_jis` is not `cp932` (Windows-31J), `gb2312` is not `gbk`. `81 60` is `〜` (U+301C) in Shift_JIS and `～` (U+FF5E) in CP932; `①` and the other NEC / IBM rows are CP932 only; `測` is GBK only; `é` is three octets of JIS X 0212 in EUC-JP. Before 0.18.0, `shift_jis` meant Babel's CP932, `gb2312` Babel's GBK and `euc-jp` Babel's EUC-JP, none of which matched Python. Mail and the web label Windows-31J text `shift_jis` and GBK text `gb2312` (WHATWG maps those labels to the supersets): that mapping is the caller's (a MIME or HTTP layer), not this library's. `:cp932` and `:gbk` are this library's encodings, registered with Babel under other names: pass them to `encode` / `decode`. Babel's own `:cp932` and `:gbk` stay as they are for other libraries.

The multibyte charsets below are optional: each lives in its own secondary system, loaded on first use.

| Babel encoding | Names | System | Fasl (SBCL) |
|----------------|-------|--------|-------------|
| `:iso-2022-jp` | `iso-2022-jp` `csiso2022jp` | `encoding-protocol/iso-2022-jp` | 40 KB |
| `:big5` | `big5` `big5-tw` `csbig5` `cn-big5` `x-x-big5` | `encoding-protocol/big5` | 48 KB |
| `:euc-kr` | `euc-kr` `euckr` `cseuckr` | `encoding-protocol/euc-kr` | 95 KB (with cp949) |
| `:cp949` | `ks_c_5601-1987` `ks_c_5601` `uhc` `windows-949` `korean` `ms949` `csksc56011987` | `encoding-protocol/euc-kr` | |
| `:gb18030` | `gb18030` `gb18030-2000` | `encoding-protocol/gb18030` | 73 KB |
| `:shift-jis` | `shift_jis` `shift-jis` `shiftjis` `sjis` `s_jis` `x-sjis` `csshiftjis` | `encoding-protocol/iso-2022-jp` | 160 KB more (shift_jis, cp932, euc-jp) |
| `:cp932` | `cp932` `932` `ms932` `mskanji` `ms_kanji` `windows-31j` `cswindows31j` | `encoding-protocol/iso-2022-jp` | |
| `:euc-jp` | `euc-jp` `eucjp` `x-euc-jp` `ujis` `u-jis` `cseucpkdfmtjapanese` | `encoding-protocol/iso-2022-jp` | |
| `:gb2312` | `gb2312` `csgb2312` `gb2312-80` `gb2312-1980` `euc-cn` `euccn` `x-euc-cn` `eucgb2312_cn` `chinese` `csiso58gb231280` `iso-ir-58` | `encoding-protocol/gb18030` | 90 KB more (gb2312, gbk) |
| `:gbk` | `gbk` `x-gbk` `cp936` `936` `ms936` `windows-936` | `encoding-protocol/gb18030` | |

The Japanese charsets share `encoding-protocol/iso-2022-jp` and the Chinese ones `encoding-protocol/gb18030`, as `cp949` shares `encoding-protocol/euc-kr`: the first use of any of them loads the whole system. `encoding-protocol/cjk` depends on all four systems, for code that wants every charset up front.

### Loading on demand

`encode`, `decode` and `normalize-encoding` load a charset's system the first time they meet one of its names: the first big5 message loads `encoding-protocol/big5` and nothing else. No dependency on the charset systems is needed.

```lisp
(asdf:load-system "encoding-protocol")
(encode "中文" :encoding "big5")    ; loads encoding-protocol/big5, then encodes
```

- Each system loads once per image, under a global lock: threads that meet big5 at the same time wait for the one load, and then all succeed. The load runs before any Babel call and writes nothing to `*standard-output*`. Babel's tables are updated all at once when the load succeeds, so other threads never see a half-registered charset, and a failed load leaves them as they were.
- During that load the loading thread works on private copies of Babel's tables. A Babel encoding that another thread registers at that moment without going through `encoding-protocol` (a direct `babel-encodings` definition) is lost when the copies are published. Load such encodings before or after charset systems, or with `load-charsets` at start-up.
- `*auto-load-charsets*` (default `t`) controls it. Bound to `nil`, nothing loads: `normalize-encoding` returns the system as a second value (`"big5"` → `:big5`, `"encoding-protocol/big5"`), and `encode` / `decode` signal `encoding-unknown-encoding` with that system in `encoding-unknown-encoding-system`.
- The `load-charset-system` restart loads the system and retries, whatever `*auto-load-charsets*` says. The function of the same name invokes it, so it works as a handler:

  ```lisp
  (let ((*auto-load-charsets* nil))
    (handler-bind ((encoding-unknown-encoding #'load-charset-system))
      (decode octets :encoding "big5")))
  ```

- When the load fails (no ASDF in the image, the system not found, a compile error), the caller gets `encoding-unknown-encoding` with the system and the failure in `encoding-unknown-encoding-load-error`, never a raw ASDF error. `normalize-encoding` also offers `continue`: return the name and the system, unloaded.

### Delivered images

An image saved with `save-lisp-and-die` may have no ASDF, or no sources, at run time. Load the charsets it needs before saving:

```lisp
(load-charsets "big5" "ks_c_5601-1987")   ; → ("encoding-protocol/big5" "encoding-protocol/euc-kr")
(load-charsets :all)                       ; every optional charset
(sb-ext:save-lisp-and-die "app" :executable t)
```

`load-charsets` takes any names `normalize-encoding` takes and returns the systems that define them. A charset of the core system needs nothing; an unknown name signals `encoding-unknown-encoding`. In the saved image those charsets are plain Babel encodings, and a charset that was not loaded signals `encoding-unknown-encoding` with the load error. Depending on `encoding-protocol/cjk` (or one charset system) in the application's `.asd` does the same at build time.

### Charset details

These charsets are Babel encodings registered by this library, so `babel:string-to-octets` / `octets-to-string` accept them too (`:cp932` and `:gbk` under `:cp932-python` / `:gbk-python`, since Babel has its own of those names; those two Babel names are not charset names for `find-encoding`, `encode` or `decode`, and error text says `:cp932` / `:gbk`). Each one matches the Python codec of the same name, octet for octet: the tables are generated from Python's codecs by `tools/gen-charsets.py` (`uv run --no-project tools/gen-charsets.py`), which checks its model of each decoder and encoder against Python over every single octet, every two-octet sequence and every code point before it writes anything. Details:

- `iso-2022-jp` is stateful: ASCII, JIS X 0201 Roman (`¥`, `‾`) and JIS X 0208, switched with `ESC ( B`, `ESC ( J` and `ESC $ B`. Encoding switches mode only when it has to and always ends in ASCII. Decoding also takes `ESC $ @`, `ESC $ ( B` and `ESC & @ ESC $ B`, and passes control characters through in every mode, as Python does. Half-width katakana does not encode (Python's `iso2022_jp` refuses it too).
- `euc-kr` is KS X 1001 and encodes the other Hangul syllables as KS X 1001:1998 eight-octet make-up sequences, like Python's `euc_kr`. Mail labelled `ks_c_5601-1987` is really CP949 (Outlook), so those names map to `:cp949`.
- `gb18030` covers all of Unicode: two-octet GBK forms, four-octet BMP ranges and four-octet supplementary planes.
- `shift_jis` is JIS X 0208 plus single-octet half-width katakana (`A1`–`DF`); `¥` and `‾` encode to `5C` and `7E`, which decode as `\` and `~`. `cp932` adds the NEC and IBM rows, user-defined rows `F0`–`F9` and single octets `80`, `A0`, `FD`–`FF`, and encodes each duplicated character to the octets Python picks.
- `euc-jp` is JIS X 0208, `8E` + half-width katakana and `8F` + JIS X 0212. `gb2312` is EUC-CN only; `gbk` is Python's GBK table, which differs from the two-octet part of `gb18030`.
- `cp1258` maps the Windows table only; it does not compose or decompose Vietnamese tone marks.

Not supported: `big5-hkscs`, `hz`, `utf-7`, `iso-2022-jp-2`, `iso-2022-kr`, and anything else Babel lacks.

### Conditions

All are `encoding-error`s:

- `encoding-unknown-encoding` — no such charset, or its system is not loaded; `encoding-unknown-encoding-encoding` is the normalized name, `encoding-unknown-encoding-system` the system that defines it, `encoding-unknown-encoding-load-error` the condition from a failed load. A `use-value` restart takes another encoding, and `load-charset-system` loads the system and retries:

  ```lisp
  (handler-bind ((encoding-unknown-encoding
                   (lambda (c) (use-value :iso-8859-1 c))))
    (decode octets :encoding "utf-7"))
  ```

- `encoding-transcode-error` — a character the charset cannot encode (`cannot encode '€' (U+20AC) at index 2`), or malformed input octets. UTF-8, UTF-16 and UTF-32 refuse a lone surrogate, as Python does (0.22.0). On `encode` the restarts `use-value` (a string to encode in its place) and `continue` (drop the character) encode the rest (0.22.0):

  ```lisp
  (handler-bind ((encoding-transcode-error (lambda (c) (use-value "?" c))))
    (encode "café" :encoding :ascii))   ; => #(99 97 102 63)
  ```

### Replacement characters (0.24.0)

`:replacement` on `decode` and `decode-octets` reads past ill-formed octets in any text charset. A character stands for each bad unit, NIL drops it. Left out, decoding is strict, as above.

```lisp
(decode #(97 #x81 98) :encoding :windows-1252 :replacement +replacement-character+) ; "a", U+FFFD, "b"
(decode #(97 #x81) :encoding :shift_jis :replacement #\?)                           ; "a?"
(decode #(97 200 98) :encoding :ascii :replacement nil)                             ; "ab"
```

- Bad units split as in Python's `errors="replace"`: every row of `tests/fixtures/replace.sexp`, `cjk-replace.sexp` agrees. Java's `REPLACE` gives the same on 10 of 11 named cases; after a high surrogate with no low one, Java also drops the next unit.
- ISO-2022-JP: a lone double-byte lead before an `ESC` is one bad unit and the `ESC` still switches mode, as in WHATWG. Python loses that switch.
- A transfer encoding, or `:html`, with `:replacement` signals `encoding-error`.

## HTML character references (0.10.0)

`decode` with `:encoding :html` reads character references by the WHATWG tokenizer rules: the full named table (2231 names, legacy names without `;` included, longest match first), decimal and hex, C1 controls remapped as windows-1252, out-of-range and surrogates to U+FFFD. `:html-attribute` uses the attribute-value rules: a legacy name followed by `=` or a letter or digit stays as written. `encode` is the escaping counterpart: `& < >` in text, `& " <` in a double-quoted attribute value. `(encode-html s :quotes t)` (0.11.0) also writes `"` and `'` as `&#34;` / `&#39;`: markupsafe's (Jinja's `|e`) output, safe in text and in a quoted attribute. `:quotes :entity` (0.13.0) writes `&quot;` / `&#39;` instead, as mustache/spec and mustache.js do. A numeric reference of any length decodes in linear time (0.13.0).

```lisp
(decode "a &amp; b &notin; &#x41;" :encoding :html)     ; "a & b ∉ A"
(decode "/q?a=1&copy=2" :encoding :html-attribute)      ; "/q?a=1&copy=2"
(encode "<a href=\"x\">" :encoding :html)               ; "&lt;a href=\"x\"&gt;"
(encode "say \"hi\" & go" :encoding :html-attribute)    ; "say &quot;hi&quot; &amp; go"

(decode-html "x&lt;y" :start 1 :end 5)                  ; "<"
(encode-html "<b>" :attribute t :stream out)            ; writes "&lt;b>", returns NIL
(html-character-reference-at "&lt;x" 0)                 ; "<", 4 (NIL: the & is literal)
(html-named-character-reference "lang;")                ; "⟨"
```

`decode` also takes UTF-8 octets or a character stream. WHATWG parse errors are signalled as `html-parse-issue` (`html-parse-issue-code`, a keyword such as `:missing-semicolon-after-character-reference`, and `html-parse-issue-position`). It is a plain `condition`, not an error: with no handler decoding goes on, as a browser does.

```lisp
(handler-bind ((html-parse-issue (lambda (c) (push (html-parse-issue-code c) issues))))
  (decode "&amp" :encoding :html))                      ; "&", one issue
```

Tests: every entry of the WHATWG `entities.json` (2231 of 2231 agree) and the html5lib tokenizer tests `entities`, `numericEntities`, `namedEntities` (4626 of 4626). The data is vendored with its licences (`data/NOTICE`); `tools/gen-entities.py` generates `src/html-entities.lisp`, `tools/gen-html-test-fixtures.py` the `.sexp` files the tests read.

## LEB128 (0.16.0)

Unsigned and signed LEB128 (DWARF, WebAssembly, protobuf-style varints) in the
core system. Encoders write the minimal form and append to INTO (an octet
vector with a fill pointer; a fresh one when NIL):

```lisp
(encode-uleb128 624485)                       ; #(#xE5 #x8E #x26)
(encode-sleb128 -123456)                      ; #(#xC0 #xBB #x78)
(encode-sleb128 -65 :bits 32 :into buffer)    ; appends to BUFFER, returns it
(decode-uleb128 (encode-uleb128 624485) 0)    ; 624485, 3 (any octet vector)
(decode-sleb128 octets start :end end :bits 32)
```

`:bits nil` (the default) reads and writes integers of any size. With `:bits N`
decoding follows the WebAssembly rules: at most ceiling(N/7) octets, and the
unused bits of the last octet are zero (unsigned) or copies of the sign bit
(signed). An encoder given a value out of range for N (or a negative value for
the unsigned form) signals `encoding-encode-error` and appends nothing. Decode
errors are `leb128-decode-error` (an `encoding-decode-error`) with
`leb128-decode-error-position` (the integer's first octet) and
`leb128-decode-error-bits`:

- `leb128-too-long`: more octets than N allows;
- `leb128-too-large`: the value does not fit N bits;
- `leb128-truncated`: input ends inside the integer; it is also an
  `encoding-truncated-input`, so more octets may complete it.

With N up to 56 on 64-bit SBCL decoding runs in fixnum arithmetic, and encoding
a fixnum into a vector with room conses nothing.

## HTTP header compression: HPACK and QPACK

The core system has the two building blocks both use:

```lisp
(encode "www.example.com" :encoding :hpack-huffman)  ; RFC 7541 Appendix B Huffman code
(hpack-huffman-encode "no-cache")                     ; strings stand for their ISO-8859-1 octets
(hpack-huffman-decode octets)                         ; strict: EOS or bad padding is an error
(encode-prefix-integer 1337 5)                        ; RFC 7541 §5.1: #(31 154 10)
(decode-prefix-integer #(31 154 10) 0 5)              ; 1337, 3
```

`encoding-protocol/hpack` (RFC 7541, HTTP/2) and `encoding-protocol/qpack`
(RFC 9204, HTTP/3) are backend objects that keep a dynamic table. Use one per
connection and direction, never shared. A field line is `(name value &key index
huffman)`: `:index nil` keeps it out of the dynamic table, `:index :never` marks
a sensitive value, and decoding gives `:index :never` back.

```lisp
(asdf:load-system "encoding-protocol/hpack")
(let ((encoder (make-hpack-backend))      ; 4096 octets, the HTTP/2 default
      (decoder (make-hpack-backend)))
  (hpack-decode-fields decoder (hpack-encode-fields encoder '((":method" "GET")
                                                              ("authorization" "t" :index :never)))))
;; => ((":method" "GET") ("authorization" "t" :INDEX :NEVER)), NIL

(hpack-change-table-size encoder 0)       ; the peer's SETTINGS_HEADER_TABLE_SIZE
(hpack-decode-fields decoder octets :partial t) ; second value: where a cut-off block stops
```

```lisp
(asdf:load-system "encoding-protocol/qpack")
(let ((encoder (make-qpack-encoder :max-table-capacity 4096 :blocked-streams 16))
      (decoder (make-qpack-decoder :max-table-capacity 4096 :blocked-streams 16)))
  (multiple-value-bind (section encoder-stream) (qpack-encode-field-section encoder 0 fields)
    (qpack-decoder-receive decoder encoder-stream)       ; => streams now unblocked
    (qpack-decode-field-section decoder 0 section)       ; => fields, or NIL :BLOCKED
    (qpack-encoder-receive encoder (qpack-decoder-take-instructions decoder))))
```

The QPACK encoder references entries the decoder has not acknowledged only
while the peer's `SETTINGS_QPACK_BLOCKED_STREAMS` leaves room, and never evicts
an entry still in use.

Errors are `field-compression-error`s with the wire code in
`field-compression-error-code`: `hpack-decode-error` (COMPRESSION_ERROR, 0x9),
`qpack-decompression-failed` (0x200), `qpack-encoder-stream-error` (0x201) and
`qpack-decoder-stream-error` (0x202). After one of them the dynamic tables are
out of step, so the connection has to close.

Tests: RFC 7541 Appendix C and RFC 9204 Appendix B, plus one connection each
from python-hyper `hpack` 4.2.0 and `pylsqpack` 1.1.3 (ls-qpack), frozen by
`tools/gen-header-fixtures.py`. The static and Huffman tables are generated from
the RFC texts by `tools/gen-hpack-tables.py`.

## Text streams over binary streams (0.19.0; multi-octet charsets and UTF-16 / UTF-32 0.21.0)

`encoding-protocol/text-stream` (Gray streams, via `trivial-gray-streams`)
reads and writes characters over any stream of `(unsigned-byte 8)`, such as a
socket. The core system does not need it.

```lisp
(asdf:load-system "encoding-protocol/text-stream")
(let ((s (make-text-stream socket :encoding :iso-8859-1 :line-end :crlf)))
  (write-line "EHLO example.org" s)   ; sends EHLO example.org CR LF
  (finish-output s)
  (read-line s))                      ; CR LF ends the line
```

- `(make-text-stream binary &key encoding line-end replacement)`. The result is an input
  stream, an output stream or both, as BINARY is. `text-stream-underlying` is
  BINARY, `text-stream-encoding` the canonical keyword.
- Defaults come from the current locale (0.23.0; before: `:utf-8`, `:lf`).
  Left out or NIL, ENCODING and LINE-END are `locale-protocol`'s parameters
  `:encoding` and `:line-end`, read when the stream is made. Name both for a
  wire protocol or a file format. The string codecs (`encode`, `decode`, ...)
  stay UTF-8 whatever the locale is.

  ```lisp
  (stack-locale:with-locale-parameters (:encoding :windows-1251 :line-end :crlf)
    (text-stream-encoding (make-text-stream socket)))   ; => :CP1251
  ```

- Encodings: `:utf-8`, `:utf-16le`, `:utf-16be`, `:utf-32le`, `:utf-32be`,
  single-octet charsets (ASCII, ISO-8859-x, cp125x, KOI8-x, cp437, cp866,
  mac-roman, TIS-620, EBCDIC) and the multi-octet charsets Shift_JIS, CP932,
  EUC-JP, GBK, GB2312, GB18030, Big5, EUC-KR and CP949 (their charset systems
  load as for `decode`). An unknown name signals `encoding-unknown-encoding`.
  A transfer encoding and stateful ISO-2022-JP signal `encoding-error`.
- BOM forms `:utf-16` / `:utf-32` (0.22.0), as `decode` and `encode`: the
  first character read takes a byte order mark there and reads in its order,
  big-endian without one. The first character written comes after the BOM
  `FF FE` (`FF FE 00 00`), then little-endian. Octets `read-byte` or
  `write-byte` pass before it do not count; `read-byte` and `unread-char`
  never return the BOM's octets.
- Line ends: `:lf` passes octets through. `:crlf` writes `#\Newline` as CR LF,
  encoded in the charset (UTF-16LE: `0D 00 0A 00`), and reads CR LF, or a
  lone LF, as `#\Newline`. A lone CR reads as `#\Return`.
- Bivalent: `read-byte`, `write-byte` and octet `write-sequence` work beside
  the character operations and keep their order. `read-char` takes exactly
  the octets of one character. After `unread-char`, `read-byte` returns the
  first octet of that character. `listen` and `read-char-no-hang` ask the
  binary stream's `listen` (0.22.0): with nothing there `read-char-no-hang`
  returns NIL and reads nothing, also at end of input when that `listen`
  cannot tell the two apart. A character whose octets have only partly
  arrived can still wait for the rest.
- Errors: octets that do not decode, input ending inside a character, and a
  character the encoding cannot hold signal `encoding-transcode-error`.
  Raised by a text stream it is also a `stream-error` with that stream
  (0.24.0), as Java's `CharacterCodingException` is an `IOException`.
  Characters read are those `decode` gives for the same octets; ill-formed
  input gives one error per U+FFFD of Python's `errors="replace"`, and octets
  that end a bad unit without belonging to it (Shift_JIS `81 20`: the `20`)
  are read again. A bad multi-octet unit may be reported only once the octet
  after it (or end of input) has arrived.
  Restarts: `use-value` (a character to read, or a string to write, in its
  place) and `continue` (skip it). A write error comes from the write call
  itself, before any octet of that call reaches BINARY.
- `:replacement` (0.26.0): a character read in place of each bad unit, as
  `decode` does, and written for each character the encoding cannot hold. NIL
  drops both. Left out, errors are signalled as above. Writing stays strict
  when the encoding cannot hold the replacement either.

  ```lisp
  (read-line (make-text-stream pipe :encoding :utf-8 :replacement #\?)) ; 61 FF 62 → "a?b"
  ```

- `finish-output` and `force-output` reach BINARY. `close` finishes the output
  and closes BINARY with the same `:abort`.

Single-octet charsets use tables built once per charset from Babel's own
mapping. An octet Babel maps to U+FFFD (an undefined slot) does not decode.
Multi-octet charsets read one octet at a time through the charset's own
decoder and write through its encoder. UTF-16 and UTF-32 use their own code
unit readers: a lone surrogate or a value past U+10FFFF is one error, and
lone surrogates are not written.

## Buffers cut mid-character (0.20.0)

Output kept up to a byte limit can end inside a character. Drop that tail and
decode the rest:

```lisp
(decode-octets #(#x61 #xe6 #x97) :encoding :utf-8 :incomplete :drop)
;; => "a", 2
(incomplete-tail-length #(#x61 #x00 #x3d #xd8) :encoding :utf-16le)
;; => 2 (a high surrogate without its low one)
```

- `(incomplete-tail-length octets &key encoding (start 0) end)`: how many
  octets at the end of OCTETS [START, END) begin a well-formed character, or
  escape sequence, that END cuts short. 0 on a character boundary. ENCODING
  is any text encoding `normalize-encoding` takes, left out the current
  default (as `decode-octets`).
- `decode-octets … :incomplete :drop` decodes without that tail and returns
  `(values string dropped)`. `:incomplete :error` (the default) keeps today's
  behaviour. Any other value signals `type-error`.
- Every text encoding: single-octet charsets 0; UTF-8 as
  `utf-8-incomplete-tail-length`; UTF-16 an odd octet and a lone high
  surrogate; UTF-32 length mod 4; Shift_JIS, CP932, EUC-JP, GB2312, GBK,
  GB18030, Big5, EUC-KR, CP949 and ISO-2022-JP from the charset's own
  decoder, scanned from START. ISO-2022-JP ending in double-byte mode without
  the reset escape is complete.
- Ill-formed octets are no cut: such a tail counts 0, so `:drop` still
  signals `encoding-transcode-error`, as do malformed octets before the tail.
- An unknown name signals `encoding-unknown-encoding`. A transfer encoding
  (`:base64`, …) signals `encoding-error`.

## License

MIT
