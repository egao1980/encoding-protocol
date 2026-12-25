(in-package #:encoding-protocol/tests)

(deftest-parametrize prefix-pattern-write-flags
    ((pattern args flags width)
     ;; #102: the write side reads the RFC bit patterns; RFC 7541 §6 and
     ;; RFC 9204 §4.3-4.5 give these first-octet flags and prefix widths.
     ("1xxxxxxx" '() #x80 7) ("01xxxxxx" '() #x40 6) ("001xxxxx" '() #x20 5)
     ("000Nxxxx" '(:n t) #x10 4) ("000Nxxxx" '(:n nil) #x00 4)
     ("hxxxxxxx" '() #x00 8) ("xxxxxxxx" '() #x00 8)
     ("1Txxxxxx" '(:t t) #xc0 6) ("1Txxxxxx" '(:t nil) #x80 6)
     ("01hxxxxx" '() #x40 6) ("00xxxxxx" '() #x00 6) ("0001xxxx" '() #x10 4)
     ("01NTxxxx" '(:n t :t t) #x70 4) ("01NTxxxx" '(:n nil :t t) #x50 4)
     ("01NTxxxx" '(:n t :t nil) #x60 4) ("01NTxxxx" '(:n nil :t nil) #x40 4)
     ("0000Nxxx" '(:n t) #x08 3) ("001Nhxxx" '(:n t) #x30 4) ("001Nhxxx" '(:n nil) #x20 4)
     ("Sxxxxxxx" '(:s t) #x80 7) ("Sxxxxxxx" '(:s nil) #x00 7))
  (multiple-value-bind (form w) (encoding-protocol::%prefix-flags-form pattern args)
    (ok (eql flags form) (format nil "~A ~S flags #x~2,'0X" pattern args flags))
    (ok (eql width w))))

(deftest prefix-pattern-write-checks
  ;; A flag letter with no argument, or an argument with no letter, does not expand.
  (ok (signals (encoding-protocol::%prefix-flags-form "01NTxxxx" '(:n t)) 'error))
  (ok (signals (encoding-protocol::%prefix-flags-form "01xxxxxx" '(:n t)) 'error))
  (ok (signals (macroexpand-1 '(encoding-protocol::%write-prefixed out "01hxxxxx" 1)) 'error))
  (ok (signals (macroexpand-1 '(encoding-protocol::%write-prefixed-string out "01xxxxxx" s nil)) 'error))
  (ok (equal '(encode-prefix-integer v 4 :flags (logior #x40 (if never #x20 0)) :into out)
             (macroexpand-1 '(encoding-protocol::%write-prefixed out "01NTxxxx" v :n never :t nil)))))

;;; Prefixed integers, the HPACK Huffman code and HPACK (RFC 7541). Vectors:
;;; RFC 7541 Appendix C, and blocks from python-hyper hpack
;;; (tools/gen-header-fixtures.py).

(defun hex (string)
  "Octets of the hex STRING."
  (let ((out (make-array (floor (length string) 2) :element-type '(unsigned-byte 8))))
    (dotimes (i (length out) out)
      (setf (aref out i) (parse-integer string :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))))

(defun to-hex (octets)
  (format nil "~(~{~2,'0x~}~)" (coerce octets 'list)))

(defun hex-string (string)
  "The hex STRING's octets as an ISO-8859-1 string (a field name or value)."
  (map 'string #'code-char (hex string)))

(defun fixture-forms (name)
  (with-open-file (in (asdf:system-relative-pathname
                       "encoding-protocol" (format nil "tests/fixtures/~A.sexp" name)))
    (let ((*read-eval* nil))
      (read in))))

(defun fixture-fields (hex-fields)
  (loop for (name value) in hex-fields
        collect (list (hex-string name) (hex-string value))))

(defun name-values (fields)
  "FIELDS without options: (NAME VALUE) lists."
  (mapcar (lambda (field) (list (first field) (second field))) fields))

;;; Prefixed integers (RFC 7541 C.1)

(deftest prefix-integer-rfc7541-c1
  (ok (equalp #(10) (encode-prefix-integer 10 5)))
  (ok (equalp #(31 154 10) (encode-prefix-integer 1337 5)))
  (ok (equalp #(42) (encode-prefix-integer 42 8)))
  (ok (equal '(10 1) (multiple-value-list (decode-prefix-integer #(10) 0 5))))
  (ok (equal '(1337 3) (multiple-value-list (decode-prefix-integer #(31 154 10) 0 5))))
  (ok (equal '(42 1) (multiple-value-list (decode-prefix-integer #(42) 0 8)))))

(deftest-parametrize prefix-integer-round-trip
    ((value bits)
     (0 1) (1 1) (0 8) (254 8) (255 8) (256 8) (30 5) (31 5) (32 5)
     (127 7) (128 7) (16383 4) (4096 5) ((1- (expt 2 62)) 6) ((1- (expt 2 62)) 1))
  (let ((octets (encode-prefix-integer value bits :flags (logand #xff (ash #xff bits)))))
    (ok (= (ldb (byte (- 8 bits) bits) #xff) (ash (aref octets 0) (- bits)))
        "flags keep the high bits")
    (ok (equal (list value (length octets))
               (multiple-value-list (decode-prefix-integer octets 0 bits))))))

(deftest prefix-integer-errors
  (ok (signals (decode-prefix-integer #() 0 5) 'encoding-truncated-input))
  (ok (signals (decode-prefix-integer #(31 154) 0 5) 'encoding-truncated-input))
  (ok (signals (decode-prefix-integer #(31 255 255 255 255 255 255 255 255 255 127) 0 5)
               'encoding-decode-error)
      "above 2^62 - 1")
  (ok (signals (decode-prefix-integer #(31 128 128 128 128 128 128 128 128 128 128 128 0) 0 5)
               'encoding-decode-error)
      "endless zero continuation octets")
  (ok (signals (decode-prefix-integer #(31 200 1) 0 5 :limit 100) 'encoding-decode-error)))

;;; Huffman code

(deftest huffman-rfc7541-vectors
  ;; C.4.1 / C.4.2 / C.6.1 string literals
  (loop for (plain coded) in '(("www.example.com" "f1e3c2e5f23a6ba0ab90f4ff")
                               ("no-cache" "a8eb10649cbf")
                               ("custom-key" "25a849e95ba97d7f")
                               ("custom-value" "25a849e95bb8e8b4bf")
                               ("302" "6402")
                               ("private" "aec3771a4b")
                               ("Mon, 21 Oct 2013 20:13:21 GMT"
                                "d07abe941054d444a8200595040b8166e082a62d1bff")
                               ("https://www.example.com" "9d29ad171863c78f0b97c8e9ae82ae43d3"))
        do (ok (string= coded (to-hex (hpack-huffman-encode plain))) plain)
           (ok (= (length (hex coded)) (hpack-huffman-encoded-length plain)))
           (ok (string= plain (map 'string #'code-char (hpack-huffman-decode (hex coded)))))))

(deftest huffman-python-hyper
  (loop for (plain coded) in (fixture-forms "hpack-huffman")
        do (ok (string= coded (to-hex (hpack-huffman-encode (hex plain)))))
           (ok (string= plain (to-hex (hpack-huffman-decode (hex coded)))))))

(deftest huffman-all-octets
  (let ((all (make-array 256 :element-type '(unsigned-byte 8))))
    (dotimes (i 256) (setf (aref all i) i))
    (ok (equalp all (hpack-huffman-decode (hpack-huffman-encode all))))))

(deftest huffman-through-encode
  (let ((octets (encode "www.example.com" :encoding :hpack-huffman)))
    (ok (typep octets '(simple-array (unsigned-byte 8) (*))))
    (ok (string= "f1e3c2e5f23a6ba0ab90f4ff" (to-hex octets)))
    (ok (equalp (utf8 "www.example.com") (decode octets :encoding "HPACK-Huffman")))))

(deftest huffman-decode-errors
  ;; "a" is 00011: padding 111 is fine, 000 is not the EOS prefix.
  (ok (equalp #(97) (hpack-huffman-decode #(#x1f))))
  (ok (signals (hpack-huffman-decode #(#x18)) 'encoding-decode-error))
  (ok (signals (hpack-huffman-decode #(#x1f #xff)) 'encoding-decode-error) "8 bits of padding")
  (ok (signals (hpack-huffman-decode #(#xff #xff #xff #xfc)) 'encoding-decode-error) "EOS")
  (ok (signals (hpack-huffman-decode #(#x18) :error-type 'hpack-decode-error) 'hpack-decode-error))
  (ok (equalp #() (hpack-huffman-decode #()))))

(deftest huffman-encode-rejects-wide-characters
  (ok (signals (hpack-huffman-encode (string (code-char 1078))) 'encoding-encode-error)))

;;; HPACK

(defun check-block (encoder decoder hex-block fields &key (entries nil entries-p))
  "ENCODER gives HEX-BLOCK for FIELDS; DECODER gives FIELDS back."
  (when encoder
    (ok (string= hex-block (to-hex (hpack-encode-fields encoder fields))) hex-block))
  (ok (equal fields (hpack-decode-fields decoder (hex hex-block))))
  (when entries-p
    (ok (equal entries (hpack-backend-entries decoder)))
    (when encoder
      (ok (equal entries (hpack-backend-entries encoder))))))

(deftest hpack-rfc7541-c2
  (let ((decoder (make-hpack-backend)))
    (check-block nil decoder "400a637573746f6d2d6b65790d637573746f6d2d686561646572"
                 '(("custom-key" "custom-header"))
                 :entries '(("custom-key" "custom-header"))))
  (let ((decoder (make-hpack-backend)))
    (check-block nil decoder "040c2f73616d706c652f70617468" '((":path" "/sample/path"))
                 :entries '()))
  (let ((decoder (make-hpack-backend)))
    (check-block nil decoder "100870617373776f726406736563726574"
                 '(("password" "secret" :index :never)) :entries '()))
  (check-block nil (make-hpack-backend) "82" '((":method" "GET")) :entries '()))

(deftest hpack-encode-c2-representations
  (let ((encoder (make-hpack-backend :huffman nil)))
    (ok (string= "040c2f73616d706c652f70617468"
                 (to-hex (hpack-encode-fields encoder '((":path" "/sample/path" :index nil))))))
    (ok (string= "100870617373776f726406736563726574"
                 (to-hex (hpack-encode-fields encoder '(("password" "secret" :index :never))))))
    (ok (null (hpack-backend-entries encoder)))))

(deftest hpack-rfc7541-c3
  (let ((encoder (make-hpack-backend :huffman nil))
        (decoder (make-hpack-backend)))
    (check-block encoder decoder "828684410f7777772e6578616d706c652e636f6d"
                 '((":method" "GET") (":scheme" "http") (":path" "/")
                   (":authority" "www.example.com"))
                 :entries '((":authority" "www.example.com")))
    (check-block encoder decoder "828684be58086e6f2d6361636865"
                 '((":method" "GET") (":scheme" "http") (":path" "/")
                   (":authority" "www.example.com") ("cache-control" "no-cache"))
                 :entries '(("cache-control" "no-cache") (":authority" "www.example.com")))
    (check-block encoder decoder "828785bf400a637573746f6d2d6b65790c637573746f6d2d76616c7565"
                 '((":method" "GET") (":scheme" "https") (":path" "/index.html")
                   (":authority" "www.example.com") ("custom-key" "custom-value"))
                 :entries '(("custom-key" "custom-value") ("cache-control" "no-cache")
                            (":authority" "www.example.com")))))

(deftest hpack-rfc7541-c4
  (let ((encoder (make-hpack-backend :huffman t))
        (decoder (make-hpack-backend)))
    (check-block encoder decoder "828684418cf1e3c2e5f23a6ba0ab90f4ff"
                 '((":method" "GET") (":scheme" "http") (":path" "/")
                   (":authority" "www.example.com")))
    (check-block encoder decoder "828684be5886a8eb10649cbf"
                 '((":method" "GET") (":scheme" "http") (":path" "/")
                   (":authority" "www.example.com") ("cache-control" "no-cache")))
    (check-block encoder decoder "828785bf408825a849e95ba97d7f8925a849e95bb8e8b4bf"
                 '((":method" "GET") (":scheme" "https") (":path" "/index.html")
                   (":authority" "www.example.com") ("custom-key" "custom-value"))
                 :entries '(("custom-key" "custom-value") ("cache-control" "no-cache")
                            (":authority" "www.example.com")))))

(defparameter *c5-fields*
  '(((":status" "302") ("cache-control" "private") ("date" "Mon, 21 Oct 2013 20:13:21 GMT")
     ("location" "https://www.example.com"))
    ((":status" "307") ("cache-control" "private") ("date" "Mon, 21 Oct 2013 20:13:21 GMT")
     ("location" "https://www.example.com"))
    ((":status" "200") ("cache-control" "private") ("date" "Mon, 21 Oct 2013 20:13:22 GMT")
     ("location" "https://www.example.com") ("content-encoding" "gzip")
     ("set-cookie" "foo=ASDJKHQKBZXOQWEOPIUAXQWEOIU; max-age=3600; version=1"))))

(defparameter *c5-final-entries*
  '(("set-cookie" "foo=ASDJKHQKBZXOQWEOPIUAXQWEOIU; max-age=3600; version=1")
    ("content-encoding" "gzip") ("date" "Mon, 21 Oct 2013 20:13:22 GMT")))

(deftest hpack-rfc7541-c5
  (let ((encoder (make-hpack-backend :max-table-size 256 :huffman nil))
        (decoder (make-hpack-backend :max-table-size 256)))
    (check-block encoder decoder
                 "4803333032580770726976617465611d4d6f6e2c203231204f637420323031332032303a31333a323120474d546e1768747470733a2f2f7777772e6578616d706c652e636f6d"
                 (first *c5-fields*)
                 :entries '(("location" "https://www.example.com")
                            ("date" "Mon, 21 Oct 2013 20:13:21 GMT")
                            ("cache-control" "private") (":status" "302")))
    (check-block encoder decoder "4803333037c1c0bf" (second *c5-fields*)
                 :entries '((":status" "307") ("location" "https://www.example.com")
                            ("date" "Mon, 21 Oct 2013 20:13:21 GMT")
                            ("cache-control" "private")))
    (check-block encoder decoder
                 "88c1611d4d6f6e2c203231204f637420323031332032303a31333a323220474d54c05a04677a69707738666f6f3d4153444a4b48514b425a584f5157454f50495541585157454f49553b206d61782d6167653d333630303b2076657273696f6e3d31"
                 (third *c5-fields*) :entries *c5-final-entries*)))

(deftest hpack-rfc7541-c6
  (let ((encoder (make-hpack-backend :max-table-size 256 :huffman t))
        (decoder (make-hpack-backend :max-table-size 256)))
    (check-block encoder decoder
                 "488264025885aec3771a4b6196d07abe941054d444a8200595040b8166e082a62d1bff6e919d29ad171863c78f0b97c8e9ae82ae43d3"
                 (first *c5-fields*))
    (check-block encoder decoder "4883640effc1c0bf" (second *c5-fields*))
    (check-block encoder decoder
                 "88c16196d07abe941054d444a8200595040b8166e084a62d1bffc05a839bd9ab77ad94e7821dd7f2e6c7b335dfdfcd5b3960d5af27087f3672c1ab270fb5291f9587316065c003ed4ee5b1063d5007"
                 (third *c5-fields*) :entries *c5-final-entries*)))

(deftest hpack-partial-blocks
  ;; Any split of a block: the first part decodes up to the cut representation,
  ;; the rest finishes it, and the table ends where a whole decode leaves it.
  (let* ((block (hex "828684410f7777772e6578616d706c652e636f6d"))
         (whole (make-hpack-backend))
         (expected (hpack-decode-fields whole block)))
    (loop for cut from 0 to (length block)
          do (let ((decoder (make-hpack-backend)))
               (multiple-value-bind (first next)
                   (hpack-decode-fields decoder (subseq block 0 cut) :partial t)
                 (let ((rest (hpack-decode-fields decoder block :start (or next cut))))
                   (ok (equal expected (append first rest)) (format nil "cut at ~D" cut))
                   (ok (equal (hpack-backend-entries whole) (hpack-backend-entries decoder)))))))))

(deftest hpack-decode-function
  (let ((seen '()))
    (multiple-value-bind (fields next)
        (hpack-decode-fields (make-hpack-backend) (hex "8286")
                             :function (lambda (name value) (push (cons name value) seen)))
      (ok (null fields))
      (ok (null next))
      (ok (equal '((":scheme" . "http") (":method" . "GET")) seen)))))

(deftest-parametrize hpack-decode-errors
    ((hex-block why)
     ("80" "index 0")
     ("be" "index past the dynamic table")
     ("ff8001" "index past the static table, empty dynamic table")
     ("3fe21f" "table size update above the limit")
     ("823f00" "table size update after a field")
     ("0f" "cut off")
     ("00ffd4d18c6318c6318c6318" "string longer than the limit")
     ("0ffd4d18c6318c6318c63180" "huge name index")
     ("0081ff" "bad Huffman"))
  (ok (signals (hpack-decode-fields (make-hpack-backend) (hex hex-block)) 'hpack-decode-error)
      why))

(deftest hpack-decode-error-is-typed
  (handler-case (hpack-decode-fields (make-hpack-backend) (hex "80"))
    (hpack-decode-error (e)
      (ok (= #x9 (field-compression-error-code e)))
      (ok (typep e 'encoding-decode-error)))))

(deftest hpack-max-string-length
  ;; The limit is on the octets on the wire (RFC 7541 §7.4), Huffman or not.
  (let ((block (hpack-encode-fields nil `(("x-long" ,(make-string 300 :initial-element #\a)
                                                    :huffman nil)))))
    (ok (signals (hpack-decode-fields (make-hpack-backend :max-string-length 256) block)
                 'hpack-decode-error))
    (ok (= 1 (length (hpack-decode-fields (make-hpack-backend :max-string-length 256) block
                                          :max-string-length 300))))))

(deftest hpack-table-size-change
  (let ((encoder (make-hpack-backend :huffman nil))
        (decoder (make-hpack-backend)))
    (hpack-decode-fields decoder (hpack-encode-fields encoder '(("x-a" "1"))))
    (ok (equal '(("x-a" "1")) (hpack-backend-entries decoder)))
    ;; The peer lowers SETTINGS_HEADER_TABLE_SIZE to 0, then raises it again.
    (hpack-change-table-size encoder 0)
    (hpack-change-table-size encoder 4096)
    (let ((block (hpack-encode-fields encoder '(("x-b" "2")))))
      (ok (string= "203fe11f" (to-hex (subseq block 0 4))) "update to 0, then to 4096")
      (ok (equal '(("x-b" "2")) (hpack-decode-fields decoder block))))
    (ok (equal '(("x-b" "2")) (hpack-backend-entries decoder)))
    (ok (equal (hpack-backend-entries encoder) (hpack-backend-entries decoder)))
    (ok (string= "be" (to-hex (hpack-encode-fields encoder '(("x-b" "2"))))) "no update now")
    ;; A change to the size in use queues nothing.
    (hpack-change-table-size encoder 4096)
    (ok (string= "be" (to-hex (hpack-encode-fields encoder '(("x-b" "2"))))))))

(deftest hpack-entry-larger-than-table
  (let ((encoder (make-hpack-backend :max-table-size 64))
        (decoder (make-hpack-backend :max-table-size 64)))
    (hpack-decode-fields decoder (hpack-encode-fields encoder '(("x-a" "1"))))
    (hpack-decode-fields decoder (hpack-encode-fields encoder `(("x-big" ,(make-string 64)))))
    (ok (null (hpack-backend-entries encoder)) "RFC 7541 §4.4: the table empties")
    (ok (null (hpack-backend-entries decoder)))))

(deftest hpack-stateless-encode
  (let* ((block (hpack-encode-fields nil '((":method" "GET") ("x-a" "1") ("x-a" "1"))))
         (decoder (make-hpack-backend)))
    (ok (equal '((":method" "GET") ("x-a" "1") ("x-a" "1")) (hpack-decode-fields decoder block)))
    (ok (null (hpack-backend-entries decoder)))))

(deftest hpack-octet-values
  (let* ((value (map 'string #'code-char '(0 9 127 128 200 255)))
         (encoder (make-hpack-backend))
         (decoder (make-hpack-backend)))
    (ok (equal `(("x-bin" ,value))
               (hpack-decode-fields decoder (hpack-encode-fields encoder `(("x-bin" ,value))))))
    (ok (signals (hpack-encode-fields encoder `(("x-wide" ,(string (code-char 1078)))))
                 'encoding-encode-error))))

(deftest hpack-python-hyper-interop
  (let ((decoder (make-hpack-backend))
        (encoder (make-hpack-backend))
        (decoder-2 (make-hpack-backend)))
    (loop for (hex-block hex-fields) in (fixture-forms "hpack-interop")
          for fields = (fixture-fields hex-fields)
          for i from 0
          do (ok (equal fields (name-values (hpack-decode-fields decoder (hex hex-block))))
                 (format nil "python-hyper block ~D" i))
             ;; Our encoder against our decoder, on the same connection shape.
             (ok (equal fields (hpack-decode-fields decoder-2 (hpack-encode-fields encoder fields))))
             (ok (equal (hpack-backend-entries encoder) (hpack-backend-entries decoder-2))))))
