(in-package #:encoding-protocol/tests)

;;; Code points past U+FFFF (#37). Where CHAR-CODE-LIMIT is #x10000 (ABCL)
;;; such a code point is a UTF-16 surrogate pair of characters, as Java
;;; strings hold it; elsewhere it is one character. Either way every codec
;;; decodes it to that string and encodes the string back to the same
;;; octets. Octets: Python 3 str.encode.

(defparameter *non-bmp-octets*
  '((#x1D11E (:utf-8 #xF0 #x9D #x84 #x9E) (:utf-16le #x34 #xD8 #x1E #xDD)
     (:utf-16be #xD8 #x34 #xDD #x1E) (:utf-32le #x1E #xD1 #x01 #x00)
     (:utf-32be #x00 #x01 #xD1 #x1E) (:gb18030 #x94 #x32 #xBE #x34))
    (#x1F600 (:utf-8 #xF0 #x9F #x98 #x80) (:utf-16le #x3D #xD8 #x00 #xDE)
     (:utf-16be #xD8 #x3D #xDE #x00) (:utf-32le #x00 #xF6 #x01 #x00)
     (:utf-32be #x00 #x01 #xF6 #x00) (:gb18030 #x94 #x39 #xFC #x36))
    (#x10000 (:utf-8 #xF0 #x90 #x80 #x80) (:utf-16le #x00 #xD8 #x00 #xDC)
     (:utf-16be #xD8 #x00 #xDC #x00) (:utf-32le #x00 #x00 #x01 #x00)
     (:utf-32be #x00 #x01 #x00 #x00) (:gb18030 #x90 #x30 #x81 #x30))
    (#x10FFFF (:utf-8 #xF4 #x8F #xBF #xBF) (:utf-16le #xFF #xDB #xFF #xDF)
     (:utf-16be #xDB #xFF #xDF #xFF) (:utf-32le #xFF #xFF #x10 #x00)
     (:utf-32be #x00 #x10 #xFF #xFF) (:gb18030 #xE3 #x32 #x9A #x35))))

(defun non-bmp-octets (code encoding)
  (apply #'octets (rest (assoc encoding (rest (assoc code *non-bmp-octets*))))))

(defun non-bmp-chars ()
  "How many characters CODE-POINT-STRING gives for a code point past U+FFFF."
  (if (<= char-code-limit #x10000) 2 1))

(deftest code-point-string-shape
  (ok (string= "A" (code-point-string 65)))
  (ok (= 1 (length (code-point-string #xFFFD))))
  (let ((s (code-point-string #x1F600)))
    (ok (= (non-bmp-chars) (length s)))
    (ok (equal '(#x1F600) (string-code-points s)))
    (when (= 2 (length s))
      (ok (equal '(#xD83D #xDE00) (map 'list #'char-code s)))))
  (ok (equal '(65 #x1D11E 66 #x10FFFF)
             (string-code-points (concatenate 'string "A" (code-point-string #x1D11E)
                                              "B" (code-point-string #x10FFFF)))))
  (ok (equal '(#x1D11E)
             (string-code-points (concatenate 'string "A" (code-point-string #x1D11E) "B")
                                 :start 1 :end (1+ (non-bmp-chars)))))
  (ok (signals (code-point-string #x110000) 'type-error))
  (ok (signals (code-point-string -1) 'type-error)))

(deftest-parametrize non-bmp-text-codecs
    ((code) (#x1D11E) (#x1F600) (#x10000) (#x10FFFF))
  (let ((string (code-point-string code)))
    (dolist (encoding '(:utf-8 :utf-16le :utf-16be :utf-32le :utf-32be :gb18030))
      (let ((octets (non-bmp-octets code encoding)))
        (ok (string= string (decode octets :encoding encoding))
            (format nil "decode U+~X from ~A" code encoding))
        (ok (equalp octets (encode string :encoding encoding))
            (format nil "encode U+~X to ~A" code encoding))
        (ok (equalp octets (encode (decode octets :encoding encoding) :encoding encoding))
            (format nil "U+~X round trip through ~A" code encoding))))
    ;; BOM forms: no BOM reads as big-endian; output carries a BOM.
    (ok (string= string (decode (non-bmp-octets code :utf-16be) :encoding :utf-16)))
    (ok (string= string (decode (non-bmp-octets code :utf-32be) :encoding :utf-32)))
    (ok (string= string (decode (encode string :encoding :utf-16) :encoding :utf-16)))
    (ok (string= string (decode (encode string :encoding :utf-32) :encoding :utf-32)))
    (ok (= 6 (length (encode string :encoding :utf-16))))
    (ok (= 8 (length (encode string :encoding :utf-32))))))

(deftest non-bmp-issue-37-case
  ;; U+1D11E came back as U+D11E on ABCL.
  (let ((s (decode-octets (octets #x34 #xD8 #x1E #xDD) :encoding :utf-16le)))
    (ok (equal '(#x1D11E) (string-code-points s)))))

(deftest non-bmp-in-mixed-text
  (let ((string (concatenate 'string "a" (code-point-string #x1F600) (string (code-char #xE9))
                             (code-point-string #x1D11E) "z")))
    (dolist (encoding '(:utf-8 :utf-16 :utf-16le :utf-16be :utf-32 :utf-32le :utf-32be :gb18030))
      (ok (string= string (decode (encode string :encoding encoding) :encoding encoding))
          (format nil "mixed text through ~A" encoding)))))

(deftest non-bmp-utf-8-decoders
  (let ((octets (non-bmp-octets #x1F600 :utf-8))
        (string (code-point-string #x1F600)))
    (ok (string= string (decode-utf-8-strict octets)))
    (ok (string= string (decode octets :strict t)))
    (ok (string= string (decode-utf-8-lenient octets)))
    (ok (string= string (percent-decode "%F0%9F%98%80")))
    (ok (string= "%F0%9F%98%80" (percent-encode string)))
    ;; split across two chunks
    (let ((decoder (make-utf-8-decoder)))
      (ok (string= (concatenate 'string string string)
                   (concatenate 'string
                                (utf-8-decoder-feed decoder (concatenate '(vector (unsigned-byte 8)) octets (subseq octets 0 2)))
                                (utf-8-decoder-feed decoder (subseq octets 2) :final t)))))))

(deftest non-bmp-html-references
  (ok (string= (code-point-string #x1D11E) (decode "&#x1D11E;" :encoding :html)))
  (ok (string= (code-point-string #x1F600) (decode "&#128512;" :encoding :html)))
  ;; &Afr; is U+1D504
  (ok (string= (code-point-string #x1D504) (html-named-character-reference "Afr;")))
  (ok (string= (code-point-string #x1D504) (decode "&Afr;" :encoding :html))))
