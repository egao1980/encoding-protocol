(defsystem "encoding-protocol"
  :version "0.24.0"
  :description "Text (UTF-8 default) + transfer encodings for cl-stack (RFC 4648, QP, RLE, RFC 3986 percent, HPACK Huffman, LEB128, HTML character references)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("babel" "alexandria" (:version "concurrency-protocol" "0.1.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "octets")
               (:file "babel-adapter")
               (:file "host-text")
               (:file "codec")
               (:file "rle")
               (:file "quoted-printable")
               (:file "utf-8")
               (:file "percent")
               (:file "prefix-integer")
               (:file "leb128")
               (:file "hpack-tables")
               (:file "hpack-huffman")
               (:file "html-entities")
               (:file "html")
               (:file "protocol")
               (:file "charset-loading")
               (:file "charset-engine")
               (:file "single-byte-tables")
               (:file "single-byte-charsets")
               (:file "incomplete")
               (:file "replace"))
  :in-order-to ((test-op (test-op "encoding-protocol/tests"))))

;;; Charsets Babel lacks, one system each. ENCODE / DECODE / NORMALIZE-ENCODING
;;; load them on first use (*AUTO-LOAD-CHARSETS*); LOAD-CHARSETS loads them
;;; eagerly, e.g. before SAVE-LISP-AND-DIE.

(defsystem "encoding-protocol/iso-2022-jp"
  :description "ISO-2022-JP, Shift_JIS, CP932 and EUC-JP for encoding-protocol (Babel encodings)"
  :depends-on ("encoding-protocol")
  :serial t
  :pathname "src/cjk"
  :components ((:file "jisx0208-table")
               (:file "iso-2022-jp")
               (:file "shift-jis-table")
               (:file "cp932-table")
               (:file "euc-jp-table")
               (:file "japanese")))

(defsystem "encoding-protocol/big5"
  :description "Big5 for encoding-protocol (Babel encoding)"
  :depends-on ("encoding-protocol")
  :serial t
  :pathname "src/cjk"
  :components ((:file "big5-table")
               (:file "big5")))

(defsystem "encoding-protocol/euc-kr"
  :description "EUC-KR and CP949 for encoding-protocol (Babel encodings)"
  :depends-on ("encoding-protocol")
  :serial t
  :pathname "src/cjk"
  :components ((:file "euc-kr-table")
               (:file "cp949-table")
               (:file "euc-kr")))

(defsystem "encoding-protocol/gb18030"
  :description "GB18030, GB2312 and GBK for encoding-protocol (Babel encodings)"
  :depends-on ("encoding-protocol")
  :serial t
  :pathname "src/cjk"
  :components ((:file "gb18030-table")
               (:file "gb18030")
               (:file "gb2312-table")
               (:file "gbk-table")
               (:file "chinese")))

(defsystem "encoding-protocol/cjk"
  :description "ISO-2022-JP, Shift_JIS, CP932, EUC-JP, Big5, EUC-KR, CP949, GB18030, GB2312
   and GBK for encoding-protocol: every on-demand charset system at once"
  :depends-on ("encoding-protocol/iso-2022-jp" "encoding-protocol/big5"
               "encoding-protocol/euc-kr" "encoding-protocol/gb18030"))

(defsystem "encoding-protocol/hpack"
  :description "RFC 7541 HPACK header block encoder / decoder (HTTP/2)"
  :depends-on ("encoding-protocol")
  :serial t
  :pathname "src/hpack"
  :components ((:file "fields")
               (:file "hpack")))

(defsystem "encoding-protocol/qpack"
  :description "RFC 9204 QPACK field section encoder / decoder (HTTP/3)"
  :depends-on ("encoding-protocol/hpack")
  :serial t
  :pathname "src/hpack"
  :components ((:file "qpack")))

(defsystem "encoding-protocol/serdes"
  :depends-on ("encoding-protocol" "serdes-protocol")
  :serial t
  :pathname "src"
  :components ((:file "serdes")))

(defsystem "encoding-protocol/text-stream"
  :description "A character stream over a binary stream in a text encoding (Gray streams)"
  :depends-on ("encoding-protocol" "trivial-gray-streams" (:version "locale-protocol" "0.2.0"))
  :pathname "src"
  :components ((:file "text-stream")))

(defsystem "encoding-protocol/tests"
  :depends-on ("encoding-protocol" "encoding-protocol/cjk" "encoding-protocol/serdes"
               "encoding-protocol/hpack" "encoding-protocol/qpack" "encoding-protocol/text-stream"
               "trivial-gray-streams"
               (:version "locale-protocol" "0.2.0")
               "serdes-protocol" "sexp-protocol" "process-protocol" "process-backend-uiop" (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2")
               ;; html-test reads the WHATWG / html5lib JSON corpora; json-backend-jzon
               ;; 0.3.4 decodes surrogate pairs past plane 1 right (json-protocol#37),
               ;; as the pair of characters on ABCL (json-protocol#43).
               "json-protocol" (:version "json-backend-jzon" "0.3.4"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "codec-test")
               (:file "percent-test")
               (:file "charset-test")
               (:file "more-charsets-test")
               (:file "lazy-charsets-test")
               (:file "serdes-test")
               (:file "hpack-test")
               (:file "qpack-test")
               (:file "utf-8-test")
               (:file "base16-test")
               (:file "html-test")
               (:file "text-fast-path-test")
               (:file "leb128-test")
               (:file "non-bmp-test")
               (:file "quoted-printable-test")
               (:file "babel-adapter-test")
               (:file "strict-cjk-test")
               (:file "text-stream-test")
               (:file "incomplete-test")
               (:file "bounds-test")
               (:file "locale-default-test")
               (:file "replace-test")
               (:file "text-stream-multibyte-test")
               (:static-file "fixtures/single-byte.sexp")
               (:static-file "fixtures/multibyte.sexp")
               (:static-file "fixtures/utf-8-replace.sexp")
               (:static-file "fixtures/base16.sexp")
               (:static-file "fixtures/quoted-printable.sexp")
               (:static-file "fixtures/strict-cjk.sexp")
               (:static-file "fixtures/replace.sexp"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
