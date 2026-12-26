(in-package #:encoding-protocol/tests)

;;; RFC 4648 §10 test vectors.

(deftest-parametrize rfc4648-base64
    ((plain b64)
     ("" "")
     ("f" "Zg==")
     ("fo" "Zm8=")
     ("foo" "Zm9v")
     ("foob" "Zm9vYg==")
     ("fooba" "Zm9vYmE=")
     ("foobar" "Zm9vYmFy"))
  (let ((octets (utf8 plain)))
    (ok (string= b64 (encode octets :encoding :base64)))
    (ok (equalp octets (decode b64 :encoding :base64)))))

(deftest-parametrize rfc4648-base32
    ((plain b32)
     ("" "")
     ("f" "MY======")
     ("fo" "MZXQ====")
     ("foo" "MZXW6===")
     ("foob" "MZXW6YQ=")
     ("fooba" "MZXW6YTB")
     ("foobar" "MZXW6YTBOI======"))
  (let ((octets (utf8 plain)))
    (ok (string= b32 (encode octets :encoding :base32)))
    (ok (equalp octets (decode b32 :encoding :base32)))
    (ok (equalp octets (decode (string-downcase b32) :encoding :base32)))))

(deftest-parametrize rfc4648-base32hex
    ((plain b32h)
     ("" "")
     ("f" "CO======")
     ("fo" "CPNG====")
     ("foo" "CPNMU===")
     ("foob" "CPNMUOG=")
     ("fooba" "CPNMUOJ1")
     ("foobar" "CPNMUOJ1E8======"))
  (let ((octets (utf8 plain)))
    (ok (string= b32h (encode octets :encoding :base32hex)))
    (ok (equalp octets (decode b32h :encoding :base32hex)))))

(deftest-parametrize rfc4648-base16
    ((plain hex)
     ("" "")
     ("f" "66")
     ("fo" "666F")
     ("foo" "666F6F")
     ("foob" "666F6F62")
     ("fooba" "666F6F6261")
     ("foobar" "666F6F626172"))
  (let ((octets (utf8 plain)))
    (ok (string= hex (encode octets :encoding :base16)))
    (ok (equalp octets (decode hex :encoding :base16)))
    (ok (equalp octets (decode (string-downcase hex) :encoding :hex)))))

(deftest base64url
  (let ((octets (coerce #(#xff #xef) '(vector (unsigned-byte 8)))))
    (ok (string= "/+8=" (encode octets :encoding :base64)))
    (ok (string= "_-8=" (encode octets :encoding :base64url)))
    (ok (string= "_-8" (encode octets :encoding :base64url :pad nil)))
    (ok (equalp octets (decode "_-8=" :encoding :base64url)))
    (ok (equalp octets (decode "_-8" :encoding :base64url :pad nil)))))

(deftest pad-optional
  (ok (string= "Zg" (encode (utf8 "f") :encoding :base64 :pad nil)))
  (ok (equalp (utf8 "f") (decode "Zg" :encoding :base64)))
  (ok (equalp (utf8 "f") (decode "Zg==" :encoding :base64 :strict t))))

(deftest whitespace
  (ok (equalp (utf8 "foo") (decode (format nil "Zm 9~Cv" #\Newline) :encoding :base64)))
  (ok (signals (decode (format nil "Zm 9v") :encoding :base64 :strict t)
               'encoding-decode-error)))

;;; Strict mode: the final group must hold whole octets and exactly the
;;; padding that completes it (#17). Rejections cross-checked against
;;; Python's binascii.a2b_base64 (strict_mode=True), b32decode, b16decode.

(deftest-parametrize strict-rejects-impossible-final-groups
    ((encoding pad input)
     ;; padding-only groups
     (:base64 t "====")
     (:base64 t "Zm9v====")
     (:base32 t "========")
     ;; digit counts that cannot end on an octet boundary
     (:base64 t "Z===")
     (:base64 t "Zm9vZ===")
     (:base64 nil "Z")
     (:base64 nil "Zm9vZ")
     (:base64url t "_===")
     (:base64url nil "_")
     (:base32 t "M=======")
     (:base32 t "MZX=====")
     (:base32 t "MZXW6Y==")
     (:base32 nil "M")
     (:base32 nil "MZX")
     (:base32 nil "MZXW6Y")
     (:base32hex t "C=======")
     (:base32hex nil "C")
     (:base16 t "6")
     (:base16 t "666")
     (:base16 nil "6")
     (:base16 nil "0")
     ;; ... also when the dangling bits happen to be zero
     (:base64 t "A===")
     (:base64 nil "A")
     (:base64 nil "Zm9vA")
     (:base32 t "AAA=====")
     (:base32 nil "A")
     (:base32 nil "AAAAAA")
     ;; wrong amount of padding for the digits present
     (:base64 t "Zg=")
     (:base64 t "Zg===")
     (:base64 t "Zm8==")
     (:base32 t "MY=====")
     (:base32 t "MY=======")
     (:base32 t "MZXW6YTB========")
     (:base16 t "66==")
     ;; unpadded mode takes no padding
     (:base64 nil "Zg==")
     (:base32 nil "MY======"))
  (ok (signals (decode input :encoding encoding :pad pad :strict t)
               'encoding-decode-error)
      (format nil "~S ~S pad ~S" encoding input pad)))

(deftest-parametrize strict-accepts-legal-final-groups
    ((encoding pad input plain)
     (:base64 t "" "")
     (:base64 t "Zg==" "f")
     (:base64 t "Zm8=" "fo")
     (:base64 t "Zm9v" "foo")
     (:base64 nil "" "")
     (:base64 nil "Zg" "f")
     (:base64 nil "Zm8" "fo")
     (:base64 nil "Zm9vYg" "foob")
     (:base64url nil "Zm8" "fo")
     (:base32 t "MY======" "f")
     (:base32 t "MZXQ====" "fo")
     (:base32 t "MZXW6===" "foo")
     (:base32 t "MZXW6YQ=" "foob")
     (:base32 t "MZXW6YTB" "fooba")
     (:base32 nil "MY" "f")
     (:base32 nil "MZXQ" "fo")
     (:base32 nil "MZXW6" "foo")
     (:base32 nil "MZXW6YQ" "foob")
     (:base32hex nil "CPNMUOG" "foob")
     (:base16 t "666F" "fo")
     (:base16 nil "666F" "fo"))
  (ok (equalp (utf8 plain) (decode input :encoding encoding :pad pad :strict t))))

(deftest non-strict-final-groups-unchanged
  "Lenient decoding still drops a dangling digit and stray padding."
  (ok (equalp (utf8 "") (decode "====" :encoding :base64)))
  (ok (equalp (utf8 "foo") (decode "Zm9vZ" :encoding :base64)))
  (ok (equalp (utf8 "f") (decode "Zg=" :encoding :base64))))

(deftest string-input-utf8
  (ok (string= "Zm9v" (encode "foo" :encoding :base64)))
  (ok (equalp (utf8 "foo") (decode (encode "Zm9v" :encoding :ascii)
                                   :encoding :base64))))

(deftest unknown-encoding
  (ok (signals (encode "hi" :encoding :nope) 'encoding-unknown-encoding))
  (ok (signals (encode #(1)) 'encoding-encode-error)))

(deftest wrap-columns
  (ok (string= (format nil "AB~C~CCD" #\Return #\Newline)
               (encode (coerce #(#xab #xcd) '(vector (unsigned-byte 8)))
                       :encoding :base16 :columns 2))))

(deftest base64-line-breaks
  (let ((crlf (format nil "Zm9v~C~CYmFy" #\Return #\Newline))
        (lf (format nil "Zm9v~CYmFy" #\Newline))
        (bytes (encode "foobar" :encoding :ascii)))
    (ok (string= crlf (encode "foobar" :encoding :base64 :columns 4)))
    (ok (string= crlf (encode bytes :encoding :base64 :columns 4 :line-break :crlf)))
    (ok (string= lf (encode bytes :encoding :base64 :columns 4 :line-break :lf)))
    (ok (equalp (encode lf :encoding :ascii)
                (encode-to-octets "foobar" :encoding :base64 :columns 4 :line-break :lf)))
    (ok (string= lf (with-output-to-string (out)
                      (encode "foobar" :encoding :base64 :columns 4 :line-break :lf :stream out))))
    (ok (string= "Zm9v" (encode "foo" :encoding :base64 :columns 4 :line-break :lf)))
    (ok (string= "Zm9vYmFy" (encode bytes :encoding :base64 :line-break :lf)))
    (ok (signals (encode bytes :encoding :base64 :columns 4 :line-break :cr) 'type-error))))

(deftest rle-byte
  (let* ((raw (coerce #(1 1 1 2 2 3) '(vector (unsigned-byte 8))))
         (wire (encode raw :encoding :rle)))
    (ok (equalp #(3 1 2 2 1 3) wire))
    (ok (equalp raw (decode wire :encoding :rle))))
  (ok (equalp #() (encode #() :encoding :rle)))
  (let* ((long (make-array 300 :element-type '(unsigned-byte 8) :initial-element 7))
         (wire (encode long :encoding :rle)))
    (ok (equalp #(255 7 45 7) wire))
    (ok (equalp long (decode wire :encoding :rle)))))

(deftest rle-runs-api
  (ok (equal '((3 . 1) (2 . :x)) (rle-runs #(1 1 1 :x :x))))
  (ok (equalp #(1 1 1 :x :x) (expand-rle-runs '((3 . 1) (2 . :x))))))

(deftest-parametrize rle-run-lengths
    ((n wire)
     (255 #(255 7))
     (256 #(255 7 1 7))
     (510 #(255 7 255 7))
     (511 #(255 7 255 7 1 7)))
  (let ((raw (make-array n :element-type '(unsigned-byte 8) :initial-element 7)))
    (ok (equalp wire (encode raw :encoding :rle)))
    (ok (equalp raw (decode (coerce wire '(vector (unsigned-byte 8))) :encoding :rle)))))

(deftest rle-edges
  (ok (equalp #() (decode (coerce #() '(vector (unsigned-byte 8))) :encoding :rle)))
  (ok (equalp #(5) (decode (coerce #(0 9 1 5) '(vector (unsigned-byte 8))) :encoding :rle))
      "a zero count adds nothing")
  (ok (equal '((2 . #\a) (1 . #\b)) (rle-runs "aab")))
  (ok (equal '((1 . 1) (2 . 2)) (rle-runs '(1 2 2))) "a list input")
  (ok (null (rle-runs #())))
  (ok (equalp #() (expand-rle-runs '())))
  (ok (signals (encode #(1 300) :encoding :rle) 'encoding-encode-error)))

(deftest not-octets-source-conditions
  ;; #97: ENCODING-ENCODE-ERROR has no SOURCE slot; ABCL rejected the initarg.
  (dolist (encoding '(:rle :base64 :base16 :quoted-printable))
    (ok (signals (encode #(1 300) :encoding encoding) 'encoding-encode-error)
        (format nil "~S encode" encoding)))
  (let ((c (handler-case (decode #(1 300) :encoding :rle)
             (encoding-decode-error (c) c))))
    (ok (typep c 'encoding-decode-error))
    (ok (equalp #(1 300) (encoding-decode-error-source c)))))

(deftest encode-unicode-lone-surrogate
  ;; #95: UTF-8/16/32 refuse a lone surrogate, as Python and MAKE-TEXT-STREAM.
  (let ((lone (format nil "a~Cb" (code-char #xD800))))
    (dolist (encoding '(:utf-8 :utf-16 :utf-16le :utf-16be :utf-32 :utf-32le :utf-32be))
      (let ((c (handler-case (encode lone :encoding encoding)
                 (encoding-transcode-error (c) c))))
        (ok (typep c 'encoding-transcode-error) (format nil "~S refuses" encoding))
        (ok (eq encoding (and (typep c 'encoding-transcode-error)
                              (encoding-transcode-error-encoding c))))))
    (ok (equalp #(97 0 98 0)
                (handler-bind ((encoding-transcode-error #'continue))
                  (encode lone :encoding :utf-16le)))
        "CONTINUE drops it")
    (ok (equalp #(97 0 #xFD #xFF 98 0)
                (handler-bind ((encoding-transcode-error
                                 (lambda (c) (use-value (string (code-char #xFFFD)) c))))
                  (encode lone :encoding :utf-16le)))
        "USE-VALUE encodes the replacement")
    (ok (equalp #(0 0 0 97 0 0 0 98)
                (handler-bind ((encoding-transcode-error #'continue))
                  (encode (format nil "a~C~Cb" (code-char #xDC00) (code-char #xD800))
                          :encoding :utf-32be)))
        "each lone surrogate is one error"))
  ;; A code point past U+FFFF still encodes.
  (ok (equalp #(#x3D #xD8 0 #xDE) (encode (code-point-string #x1F600) :encoding :utf-16le)))
  ;; Other charsets: the same restarts.
  (ok (equalp #(97 63 98)
              (handler-bind ((encoding-transcode-error (lambda (c) (use-value "?" c))))
                (encode (format nil "a~Cb" (code-char #xE9)) :encoding :ascii)))))

(deftest-parametrize decode-error-located
    ((thunk position)
     :ids ("leftover-bits" "trailing-digit" "length" "pad-count" "unexpected-pad"
           "base32-trailing" "huffman-eos" "huffman-padding")
     ;; #107: strict Base-N tail errors and Huffman locate themselves in
     ;; their input.
     ((lambda () (decode "QR==" :encoding :base64 :strict t)) 1)
     ((lambda () (decode "QUJDA" :encoding :base64 :strict t :pad nil)) 4)
     ((lambda () (decode "QQ=" :encoding :base64 :strict t)) 0)
     ((lambda () (decode "QUJD====" :encoding :base64 :strict t)) 4)
     ((lambda () (decode "QQ==" :encoding :base64 :strict t :pad nil)) 2)
     ((lambda () (decode "MZXW6A" :encoding :base32 :strict t :pad nil)) 0)
     ((lambda () (hpack-huffman-decode (octets #xff #xff #xff #xff))) 3)
     ((lambda () (hpack-huffman-decode (octets #x1f #x00))) 1))
  (let ((c (handler-case (progn (funcall thunk) nil)
             (encoding-decode-error (c) c))))
    (ok (typep c 'encoding-decode-error))
    (when c
      (let ((source (encoding-decode-error-source c))
            (at (encoding-decode-error-position c)))
        (ok source "has its source")
        (ok (eql position at) (format nil "at ~D" position))))))

(deftest quoted-printable
  (ok (string= "=3D" (encode #(61) :encoding :quoted-printable :columns nil)))
  (ok (equalp #(61) (decode "=3D" :encoding :quoted-printable)))
  (let* ((raw (encode (format nil "a=~C~%b" #\Space)))
         (qp (encode raw :encoding :qp))
         (back (decode qp :encoding :quoted-printable)))
    (ok (find #\= qp :test #'char=))
    (ok (equalp raw back))))

(deftest encode-to-octets
  (let ((wire (encode-to-octets (utf8 "f") :encoding :base64)))
    (ok (equalp (encode "Zg==" :encoding :ascii) wire))
    (ok (equalp (utf8 "f") (decode-octets wire :encoding :base64)))))

(deftest encode-to-octets-defaults
  ;; The default selects the first codec only (#42).
  (let ((*encoding* :base64)
        (*encoding-backend* nil))
    (let ((wire (encode-to-octets "abc" :encoding :base64)))
      (ok (typep wire '(vector (unsigned-byte 8))))
      (ok (equalp #(89 87 74 106) wire))) ; YWJj
    (ok (equalp #(89 87 74 106) (encode-to-octets "abc")))
    (ok (equalp #(233) (encode-to-octets "é" :encoding :latin-1))))
  (let ((*encoding-backend* (make-encoding-backend :encoding :latin-1)))
    (ok (equalp #(195 169) (encode-to-octets "é" :encoding :html)))))

(deftest encode-to-octets-quoted-printable-columns
  (let ((text (make-string 90 :initial-element #\A)))
    (ok (equalp (encode (encode text :encoding :quoted-printable) :encoding :ascii)
                (encode-to-octets text :encoding :quoted-printable)))
    (ok (equalp (encode text :encoding :ascii)
                (encode-to-octets text :encoding :quoted-printable :columns nil)))
    (ok (equalp (encode (encode text :encoding :quoted-printable :columns 20)
                        :encoding :ascii)
                (encode-to-octets text :encoding :quoted-printable :columns 20)))))

(deftest invalid-char-restarts
  (ok (signals (decode "Zg?=" :encoding :base64) 'encoding-decode-error))
  (let ((out (handler-bind ((encoding-decode-error
                             (lambda (c)
                               (declare (ignore c))
                               (continue))))
               (decode "Zg?=" :encoding :base64))))
    (ok (equalp (utf8 "f") out))))

(deftest decode-error-data
  (let ((e (handler-case (decode "Zg?=" :encoding :base64)
             (encoding-decode-error (e) e))))
    (ok (eql 2 (encoding-decode-error-position e)))
    (ok (equal "Zg?=" (encoding-decode-error-source e))))
  (let* ((wire (coerce #(2 7 9) '(vector (unsigned-byte 8))))
         (e (handler-case (decode wire :encoding :rle) (encoding-decode-error (e) e))))
    (ok (eql 2 (encoding-decode-error-position e)))
    (ok (equalp #(7 7) (handler-bind ((encoding-decode-error #'continue))
                         (decode wire :encoding :rle)))
        "CONTINUE drops the unpaired octet"))
  (let ((e (handler-case (decode "a=zz" :encoding :quoted-printable)
             (encoding-decode-error (e) e))))
    (ok (eql 1 (encoding-decode-error-position e))))
  (ok (equalp (utf8 "a?zz")
              (handler-bind ((encoding-decode-error
                               (lambda (e) (declare (ignore e)) (use-value 63))))
                (decode "a=zz" :encoding :quoted-printable))))
  (let ((e (handler-case (decode-prefix-integer
                          (coerce #(0 31 255) '(vector (unsigned-byte 8))) 1 5)
             (encoding-truncated-input (e) e))))
    (ok (eql 1 (encoding-decode-error-position e)))
    (ok (eql 1 (encoding-truncated-input-position e))))
  (let ((e (handler-case (decode-octets (coerce #(#x82) '(vector (unsigned-byte 8)))
                                        :encoding :shift_jis)
             (encoding-transcode-error (e) e))))
    (ok (typep (encoding-error-cause e) 'condition)
        "a transcode error keeps the backend condition")))

(defun decode-outcome (source encoding)
  "DECODE's result, :ENCODING-ERROR, or the other condition's type."
  (handler-case (decode source :encoding encoding)
    (encoding-error () :encoding-error)
    (error (e) (type-of e))))

(deftest-parametrize every-family-takes-every-source
    ((encoding)
     (:utf-8) (:latin-1) (:base64) (:quoted-printable) (:rle) (:html) (:hpack-huffman))
  ;; "Zm9v" as simple octets, a general vector, a fill-pointer vector, a
  ;; string and a character stream: one outcome for all five.
  (let* ((codes '(90 109 57 118))
         (outcomes
           (mapcar (lambda (source) (decode-outcome source encoding))
                   (list (coerce codes '(simple-array (unsigned-byte 8) (*)))
                         (coerce codes 'vector)
                         (make-array 4 :element-type '(unsigned-byte 8) :fill-pointer 4
                                       :adjustable t :initial-contents codes)
                         "Zm9v"
                         (make-string-input-stream "Zm9v")))))
    (ok (every (lambda (o) (equalp o (first outcomes))) outcomes)
        (format nil "~S: ~S" encoding outcomes))
    (ok (or (eq encoding :hpack-huffman)   ; not a valid Huffman code: an error for all
            (not (typep (first outcomes) 'symbol)))
        (format nil "~S decodes" encoding)))
  (ok (eq :encoding-error (decode-outcome (vector 1 :x) encoding))
      "a vector of non-octets is an encoding error"))

(deftest html-decode-general-vector
  (ok (string= "&" (decode (vector 38 97 109 112 59) :encoding :html))))

(deftest normalize
  (ok (eq :utf-8 (normalize-encoding nil)))
  (ok (eq :utf-8 (normalize-encoding :utf8)))
  (ok (eq :iso-8859-1 (normalize-encoding :latin-1)))
  (ok (eq :ascii (normalize-encoding :us-ascii)))
  (ok (eq :base64 (normalize-encoding "b64")))
  (ok (eq :base64url (normalize-encoding :urlsafe)))
  (ok (eq :base16 (normalize-encoding :hex)))
  (ok (eq :base32hex (normalize-encoding "base32-hex"))))

(deftest find-encoding-resolves-known-names
  (ok (eq :shift-jis (find-encoding "Shift_JIS")))
  (ok (eq :gb2312 (find-encoding "gb2312")))
  (ok (eq :euc-jp (find-encoding "EUC-JP")))
  (ok (eq :cp932 (find-encoding "windows-31j")))
  (ok (eq :utf-8 (find-encoding :utf8)))
  (ok (eq :base64 (find-encoding "b64")))
  (ok (eq :big5 (find-encoding "big5"))))

(deftest find-encoding-never-interns
  (let ((name (format nil "x-no-such-charset-~36R" (random (expt 36 8)))))
    (ok (null (find-encoding name)))
    (ok (null (find-encoding (make-symbol name))))
    (ok (null (find-symbol (string-upcase name) :keyword)))
    (ok (null (find-encoding "")))
    (ok (null (find-encoding nil)))))

(deftest unknown-names-never-interned
  "#50: a charset label from outside (a request's charset parameter) must
   not grow KEYWORD when it names nothing."
  (flet ((fresh () (format nil "zzq-no-such-charset-~36R" (random (expt 36 10))))
         (interned-p (name) (find-symbol (string-upcase name) :keyword)))
    (let ((name (fresh)))
      (ok (signals (decode (coerce #(65) '(vector (unsigned-byte 8))) :encoding name) 'encoding-unknown-encoding))
      (ok (null (interned-p name)) "decode"))
    (let ((name (fresh)))
      (ok (signals (encode "A" :encoding name) 'encoding-unknown-encoding))
      (ok (null (interned-p name)) "encode"))
    (let ((name (fresh)))
      (ok (equal (string-upcase name) (normalize-encoding name)))
      (ok (null (interned-p name)) "normalize-encoding"))
    (let ((name (fresh)))
      (make-encoding-backend :encoding name)
      (ok (null (interned-p name)) "make-encoding-backend"))
    (let ((name (fresh)))
      (handler-case (decode (coerce #(65) '(vector (unsigned-byte 8))) :encoding (format nil "  ~A " name))
        (encoding-unknown-encoding (e)
          (ok (equal (string-upcase name) (encoding-unknown-encoding-encoding e))
              "the condition carries the trimmed, upcased name")))
      (ok (null (interned-p name))))
    (ok (eq :nope (normalize-encoding :nope)) "a keyword stays itself")))

(deftest default-utf-8
  (let ((octets (encode "hello")))
    (ok (equalp #(104 101 108 108 111) octets))
    (ok (string= "hello" (decode octets))))
  (ok (string= "café" (decode (encode "café" :encoding :utf-8))))
  (ok (equalp (encode "café" :encoding :iso-8859-1)
              #(99 97 102 233)))
  (ok (string= "café" (decode #(99 97 102 233) :encoding :iso-8859-1)))
  (ok (signals (encode #(1 2 3)) 'encoding-encode-error)))
