(in-package #:encoding-protocol/tests)

(deftest serdes-formats
  (dolist (fmt '(:base64 :base64url :base32 :base32hex :base16 :hex
                 :quoted-printable :rle))
    (ok (serdes-protocol:find-backend fmt) (string fmt))))

(deftest serdes-base64-roundtrip
  (let* ((octets (utf8 "foobar"))
         (text (serdes-protocol:encode octets :format :base64))
         (back (serdes-protocol:decode text :format :base64)))
    (ok (string= "Zm9vYmFy" text))
    (ok (equalp octets back))))

(deftest serdes-stream-coexistence
  ;; The adapter writes raw Base64. Other formats keep their own framing.
  (flet ((write-values (format &rest values)
           (with-output-to-string (raw)
             (let ((out (serdes-protocol:make-output-stream raw :format format)))
               (dolist (value values)
                 (serdes-protocol:stream-encode-value out value)))))
         (input (format text)
           (serdes-protocol:make-input-stream (make-string-input-stream text)
                                              :format format)))
    (let ((octets (utf8 "abc")))
      (ok (string= "YWJj" (write-values :base64 octets)))
      (ok (equalp octets (serdes-protocol:stream-decode-value (input :base64 "YWJj")))))
    (dolist (format '(:json :sexp))
      (let* ((text (format nil "1~%2~%"))
             (in (input format text)))
        (ok (string= text (write-values format 1 2)))
        (ok (eql 1 (serdes-protocol:stream-decode-value in)))
        (ok (eql 2 (serdes-protocol:stream-decode-value in)))
        (ok (eq :eof (serdes-protocol:stream-decode-value in)))))))

(deftest serdes-base32-roundtrip
  (let* ((octets (utf8 "foo"))
         (text (serdes-protocol:encode octets :format :base32)))
    (ok (string= "MZXW6===" text))
    (ok (equalp octets (serdes-protocol:decode text :format :base32)))))

(deftest encode-to-octets
  (let ((wire (encode-to-octets (utf8 "f") :encoding :base64)))
    (ok (equalp (encode "Zg==" :encoding :ascii) wire))
    (ok (equalp (utf8 "f") (decode-octets wire :encoding :base64)))))

(deftest serdes-rle-roundtrip
  (let* ((raw (coerce #(9 9 8) '(vector (unsigned-byte 8))))
         (wire (serdes-protocol:encode raw :format :rle))
         (back (serdes-protocol:decode wire :format :rle)))
    (ok (equalp #(2 9 1 8) wire))
    (ok (equalp raw back))))
