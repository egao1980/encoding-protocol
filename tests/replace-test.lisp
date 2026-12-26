(in-package #:encoding-protocol/tests)

;;; Issue #53: DECODE :REPLACEMENT. Expected values: Python 3.12 errors="replace"
;;; (fixtures/replace.sexp, cjk-replace.sexp, utf-8-replace.sexp). Java's REPLACE
;;; gives the same on 10 of the 11 rows of DECODE-REPLACEMENT-NAMED-CASES; the
;;; other one is marked there.

(defparameter *replacement* (code-char #xFFFD))

(defun replace-row-failures (file codec)
  "(count . rows of CODEC in fixture FILE that decode differently)."
  (let ((rows (fixture-entry file codec))
        (encoding (normalize-encoding codec)))
    (cons (length rows)
          (loop for (octets . expected) in rows
                for v = (apply #'octets-of octets)
                for got = (string-code-points
                           (decode v :encoding encoding :replacement *replacement*))
                unless (equal got expected)
                  collect (list octets expected got)))))

(deftest decode-replacement-matches-python
  (loop for (file . codecs)
          in '(("replace" "ascii" "cp1252" "cp1253" "iso8859_7" "koi8_r" "utf_16_le"
                "utf_16_be" "utf_16" "utf_32_le" "utf_32_be" "iso2022_jp")
               ("cjk-replace" "shift_jis" "cp932" "euc_jp" "gbk" "gb2312" "gb18030" "big5"
                "euc_kr" "cp949"))
        do (dolist (codec codecs)
             (destructuring-bind (count . wrong) (replace-row-failures file codec)
               (ok (null wrong)
                   (format nil "~A: ~D of ~D agree~@[, first ~S~]"
                           codec (- count (length wrong)) count (first wrong)))))))

(deftest decode-replacement-named-cases
  ;; (encoding octets code points), the cases named in the issue.
  (loop for (encoding octets expected)
          in '((:us-ascii (97 200 98) (97 #xFFFD 98))
               (:windows-1252 (97 #x81 98) (97 #xFFFD 98))
               (:shift_jis (97 #x81) (97 #xFFFD))
               (:shift_jis (97 #x81 32 98) (97 #xFFFD 32 98))
               (:euc-kr (97 #xB0) (97 #xFFFD))
               (:euc-kr (#xAD #xA1 97) (#xFFFD #xFFFD 97))
               ;; Java drops the b: its UTF-16 decoder takes both units as one error.
               (:utf-16le (97 0 0 #xD8 98 0) (97 #xFFFD 98))
               (:utf-16le (97 0 98) (97 #xFFFD))
               (:utf-16le (0 #xDC 97 0) (#xFFFD 97))
               (:utf-16 (#xFF #xFE 97 0 98) (97 #xFFFD))
               (:utf-32le (1 0 0) (#xFFFD))
               (:iso-2022-jp (#x1B #x24 #x42 #x7C #x1B #x28 #x42 97) (#xFFFD 97))
               ;; ESC $ B, a lone lead, ESC ( B, a: Python takes the ESC as the
               ;; second octet and loses the switch; here as WHATWG.
               (:utf-8 (97 #xE2 #x82 98) (97 #xFFFD 98)))
        do (ok (equal expected
                      (string-code-points (decode (apply #'octets-of octets) :encoding encoding
                                                  :replacement *replacement*)))
               (format nil "~(~A~) ~S" encoding octets))))

(deftest decode-replacement-nil-drops
  (loop for (encoding octets)
          in '((:ascii (97 200 98)) (:windows-1252 (97 #x81 98)) (:utf-8 (97 #xFF 98))
               (:shift_jis (97 #x85 98)) (:utf-16be (0 97 #xDC 0 0 98)) (:iso-2022-jp (97 255 98)))
        do (ok (string= "ab" (decode (apply #'octets-of octets) :encoding encoding
                                     :replacement nil))
               (format nil "~(~A~)" encoding))))

(deftest decode-replacement-is-any-character
  (ok (string= "a?b" (decode (octets-of 97 200 98) :encoding :ascii :replacement #\?)))
  (ok (string= "a?b" (decode (octets-of 97 255 98) :encoding :iso-2022-jp :replacement #\?)))
  (ok (string= "a?" (decode (vector 97 #x81) :encoding :gbk :replacement #\?)))
  (ok (string= "a?" (decode-octets (octets-of 97 #x81) :encoding :gbk :replacement #\?)))
  (ok (string= "" (decode (octets-of) :encoding :utf-16 :replacement #\?)))
  (ok (signals (decode (octets-of 97) :encoding :ascii :replacement "?") 'type-error)))

(deftest decode-replacement-keeps-good-input
  (dolist (sample *cut-samples*)
    (destructuring-bind (encoding text) sample
      (ok (string= text (decode (encode-to-octets text :encoding encoding) :encoding encoding
                                :replacement *replacement*))
          (format nil "~(~A~)" encoding)))))

(deftest decode-replacement-errors
  ;; Left out: strict, as before. It is about characters: a transfer encoding
  ;; refuses it.
  (ok (signals (decode (octets-of 97 200 98) :encoding :ascii) 'encoding-transcode-error))
  (ok (signals (decode "Zm9v" :encoding :base64 :replacement #\?) 'encoding-error))
  (ok (signals (decode "a&b" :encoding :html :replacement #\?) 'encoding-error))
  (ok (signals (decode (octets-of 97) :encoding "x-no-such-charset" :replacement #\?)
          'encoding-unknown-encoding)))
