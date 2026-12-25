(in-package #:encoding-protocol/tests)

;;; RFC 3986 percent-encoding and strict UTF-8 (RFC 3629, Unicode Table 3-7).

(deftest-parametrize percent-encode-cases
    ((input safe expected)
     ("abcXYZ019-._~" "" "abcXYZ019-._~")
     ("a b/c" "" "a%20b%2Fc")
     ("a b/c" "/" "a%20b/c")
     ("é" "" "%C3%A9")
     ("ж/日本" "/" "%D0%B6/%E6%97%A5%E6%9C%AC")
     ((code-point-string #x1F600) "" "%F0%9F%98%80")
     ("*+=&" "" "%2A%2B%3D%26"))
  (ok (string= expected (percent-encode input :safe safe))))

(deftest percent-encode-octets-and-plus
  (ok (string= "%00%FF" (percent-encode (coerce #(0 255) '(vector (unsigned-byte 8))))))
  (ok (string= "a+b" (percent-encode "a b" :space-as-plus t))))

(deftest percent-roundtrip
  (dolist (s (list "" "plain" "a b/c?d=e&f"
                   (concatenate 'string "é ж 日本 " (code-point-string #x1F600)) "%"))
    (ok (string= s (percent-decode (percent-encode s))))))

(deftest percent-decode-cases
  (ok (string= "a/b" (percent-decode "a%2fb")))
  (ok (string= "é" (percent-decode "%c3%a9")))
  (ok (string= "a b" (percent-decode "a+b" :plus-as-space t)))
  (ok (string= "a+b" (percent-decode "a+b")))
  (ok (equalp (coerce #(255 0) '(simple-array (unsigned-byte 8) (*)))
              (percent-decode-octets "%FF%00"))))

(deftest-parametrize percent-decode-malformed-escape
    ((input)
     ("%") ("%4") ("%G0") ("a%2") ("ж"))
  (ok (signals (percent-decode input) 'encoding-decode-error)))

(deftest-parametrize percent-decode-invalid-utf-8
    ((input)
     ("%C0%AF")                 ; overlong "/"
     ("%C1%BF")                 ; overlong
     ("%E0%80%AF")              ; 3-byte overlong "/"
     ("%F0%80%80%AF")           ; 4-byte overlong "/"
     ("%ED%A0%80")              ; surrogate U+D800
     ("%ED%BF%BF")              ; surrogate U+DFFF
     ("%F4%90%80%80")           ; > U+10FFFF
     ("%F5%80%80%80")           ; invalid lead
     ("%FF")                    ; invalid lead
     ("%80")                    ; stray continuation
     ("%C3")                    ; truncated
     ("%E6%97")                 ; truncated
     ("%C3%28"))                ; bad continuation
  (ok (signals (percent-decode input) 'encoding-decode-error)))

(deftest strict-utf-8-decode
  ;; Non-BMP text built with CODE-POINT-STRING: ABCL reads a 4-octet UTF-8
  ;; sequence in a source file as "?" and three U+FFFD.
  (let ((s (concatenate 'string "é" (code-point-string #x1F600))))
    (ok (string= s (decode (utf8 s) :strict t)))
    (ok (string= s (decode-utf-8-strict (utf8 s)))))
  (ok (string= (code-point-string #x10FFFF)
               (decode-utf-8-strict (coerce #(#xF4 #x8F #xBF #xBF) '(vector (unsigned-byte 8))))))
  (ok (signals (decode (coerce #(#xC0 #xAF) '(vector (unsigned-byte 8))) :strict t)
               'encoding-decode-error)))

(deftest percent-decode-lenient
  (ok (string= "100%" (percent-decode "100%" :lenient t)))
  (ok (string= "a%zzb" (percent-decode "a%zzb" :lenient t)))
  (ok (string= "%E/" (percent-decode "%E/" :lenient t)))
  (ok (string= "a b" (percent-decode "a+b" :lenient t :plus-as-space t)))
  (ok (equalp (utf8 "aé") (percent-decode-octets "aé" :lenient t))
      "a non-ASCII character becomes its UTF-8 octets")
  (ok (string= (string (code-char #xFFFD)) (percent-decode "%FF" :lenient t))
      "invalid UTF-8 decodes with U+FFFD"))

(deftest percent-decode-error-data-and-restarts
  (let ((e (handler-case (percent-decode-octets "ab%zz")
             (encoding-decode-error (e) e))))
    (ok (eql 2 (encoding-decode-error-position e)))
    (ok (equal "ab%zz" (encoding-decode-error-source e)))
    (ok (eql #\% (encoding-decode-error-character e))))
  (ok (equalp (utf8 "a%zz")
              (handler-bind ((encoding-decode-error #'continue))
                (percent-decode-octets "a%zz"))))
  (ok (equalp (coerce #(97 0 122 122) '(vector (unsigned-byte 8)))
              (handler-bind ((encoding-decode-error
                               (lambda (e) (declare (ignore e)) (use-value 0))))
                (percent-decode-octets "a%zz"))))
  (ok (eql 1 (encoding-decode-error-position
              (handler-case (percent-decode "a%C3%28")
                (encoding-decode-error (e) e))))
      "a UTF-8 error reports the octet position"))

(deftest-parametrize text-to-octets-use-value-checked
    ((decoder input)
     :ids ("percent" "quoted-printable")
     ((lambda (s) (percent-decode-octets s)) "a%zz")
     ((lambda (s) (decode s :encoding :quoted-printable)) "a=zz"))
  ;; #103: USE-VALUE with a value that is not an octet or octet sequence
  ;; signals ENCODING-DECODE-ERROR, not a raw TYPE-ERROR.
  (let ((c (handler-case
               (let ((first t))
                 (handler-bind ((encoding-decode-error
                                  (lambda (e)
                                    (when first
                                      (setf first nil)
                                      (use-value "not octets" e)))))
                   (funcall decoder input)))
             (error (e) e))))
    (ok (typep c 'encoding-decode-error))
    (ok (eql 1 (encoding-decode-error-position c))))
  ;; Valid values: one octet, a sequence.
  (ok (equalp #(97 1 2 122 122)
              (handler-bind ((encoding-decode-error (lambda (e) (use-value '(1 2) e))))
                (funcall decoder input))))
  (ok (equalp #(97 0 122 122)
              (handler-bind ((encoding-decode-error (lambda (e) (use-value 0 e))))
                (funcall decoder input)))))
