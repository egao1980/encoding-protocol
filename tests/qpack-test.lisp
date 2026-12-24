(in-package #:encoding-protocol/tests)

;;; QPACK (RFC 9204). Vectors: RFC 9204 Appendix B, and one connection from
;;; pylsqpack / ls-qpack (tools/gen-header-fixtures.py).

(defun rfc9204-decoder ()
  "Decoder as in RFC 9204 Appendix B: 220 octets (6 entries) and room to block."
  (make-qpack-decoder :max-table-capacity 220 :blocked-streams 1))

(deftest qpack-rfc9204-b1-b2-b3-decoder
  (let ((decoder (rfc9204-decoder)))
    ;; B.1
    (ok (equal '((":path" "/index.html"))
               (qpack-decode-field-section decoder 0 (hex "0000510b2f696e6465782e68746d6c"))))
    (ok (string= "" (to-hex (qpack-decoder-take-instructions decoder))))
    ;; B.2
    (ok (null (qpack-decoder-receive
               decoder (hex "3fbd01c00f7777772e6578616d706c652e636f6dc10c2f73616d706c652f70617468"))))
    (ok (equal '((":authority" "www.example.com") (":path" "/sample/path"))
               (qpack-decode-field-section decoder 4 (hex "03811011"))))
    (ok (string= "84" (to-hex (qpack-decoder-take-instructions decoder))) "Section Acknowledgment")
    ;; B.3
    (qpack-decoder-receive decoder (hex "4a637573746f6d2d6b65790c637573746f6d2d76616c7565"))
    (ok (string= "01" (to-hex (qpack-decoder-take-instructions decoder))) "Insert Count Increment")
    (ok (equal '(("custom-key" "custom-value") (":path" "/sample/path")
                 (":authority" "www.example.com"))
               (qpack-decoder-entries decoder)))))

(defun rfc9204-decoder-at-b4 ()
  (let ((decoder (rfc9204-decoder)))
    (qpack-decoder-receive
     decoder (hex "3fbd01c00f7777772e6578616d706c652e636f6dc10c2f73616d706c652f70617468"))
    (qpack-decoder-receive decoder (hex "4a637573746f6d2d6b65790c637573746f6d2d76616c7565"))
    (qpack-decoder-take-instructions decoder)
    decoder))

(deftest qpack-rfc9204-b4-blocked-then-cancelled
  (let ((decoder (rfc9204-decoder-at-b4)))
    ;; The section for stream 8 arrives before the Duplicate: it blocks.
    (ok (equal '(nil :blocked) (multiple-value-list
                                (qpack-decode-field-section decoder 8 (hex "050080c181")))))
    (qpack-decoder-cancel-stream decoder 8)
    (ok (string= "48" (to-hex (qpack-decoder-take-instructions decoder))) "Stream Cancellation")
    (ok (null (qpack-decoder-receive decoder (hex "02"))) "the cancelled stream stays out")
    (ok (string= "01" (to-hex (qpack-decoder-take-instructions decoder))))))

(deftest qpack-rfc9204-b4-unblocked
  (let ((decoder (rfc9204-decoder-at-b4)))
    (ok (eq :blocked (nth-value 1 (qpack-decode-field-section decoder 8 (hex "050080c181")))))
    (ok (equal '(8) (qpack-decoder-receive decoder (hex "02"))))
    (ok (equal '((":authority" "www.example.com") (":path" "/")
                 ("custom-key" "custom-value"))
               (qpack-decode-field-section decoder 8 (hex "050080c181"))))
    (ok (string= "88" (to-hex (qpack-decoder-take-instructions decoder)))
        "the acknowledgment covers the duplicate: no increment")))

(deftest qpack-rfc9204-b5-eviction
  (let ((decoder (rfc9204-decoder-at-b4)))
    (qpack-decoder-receive decoder (hex "02"))
    (qpack-decoder-receive decoder (hex "810d637573746f6d2d76616c756532"))
    (ok (equal '(("custom-key" "custom-value2") (":authority" "www.example.com")
                 ("custom-key" "custom-value") (":path" "/sample/path"))
               (qpack-decoder-entries decoder))
        "the oldest entry is gone")))

(deftest qpack-rfc9204-encoder
  (let ((encoder (make-qpack-encoder :max-table-capacity 220 :table-capacity 0
                                     :blocked-streams 1 :huffman nil)))
    ;; B.1: no dynamic table yet.
    (multiple-value-bind (section instructions)
        (qpack-encode-field-section encoder 0 '((":path" "/index.html")))
      (ok (string= "0000510b2f696e6465782e68746d6c" (to-hex section)))
      (ok (string= "" (to-hex instructions))))
    ;; B.2
    (qpack-encoder-set-capacity encoder 220)
    (multiple-value-bind (section instructions)
        (qpack-encode-field-section encoder 4 '((":authority" "www.example.com")
                                                (":path" "/sample/path")))
      (ok (string= "03811011" (to-hex section)))
      (ok (string= "3fbd01c00f7777772e6578616d706c652e636f6dc10c2f73616d706c652f70617468"
                   (to-hex instructions))))
    (ok (= 0 (qpack-encoder-known-received-count encoder)))
    (qpack-encoder-receive encoder (hex "84"))
    (ok (= 2 (qpack-encoder-known-received-count encoder)))
    ;; Acknowledged entries are referenced without blocking.
    (multiple-value-bind (section instructions)
        (qpack-encode-field-section encoder 8 '((":authority" "www.example.com")))
      ;; Required Insert Count 1 (encoded 2), Base 2: relative index 1.
      (ok (string= "020181" (to-hex section)))
      (ok (string= "" (to-hex instructions))))))

(deftest qpack-encoder-respects-blocked-streams
  ;; With no blocked streams allowed, new entries are inserted but not referenced
  ;; until the decoder acknowledges them.
  (let ((encoder (make-qpack-encoder :max-table-capacity 4096 :blocked-streams 0))
        (decoder (make-qpack-decoder :max-table-capacity 4096 :blocked-streams 0))
        (fields '(("x-a" "1") ("x-b" "2"))))
    (multiple-value-bind (section instructions) (qpack-encode-field-section encoder 0 fields)
      (ok (string= "0000" (to-hex (subseq section 0 2))) "no dynamic references")
      ;; The section decodes before the encoder stream arrives.
      (ok (equal fields (qpack-decode-field-section decoder 0 section)))
      (qpack-decoder-receive decoder instructions))
    (qpack-encoder-receive encoder (qpack-decoder-take-instructions decoder))
    (ok (= 2 (qpack-encoder-known-received-count encoder)))
    (multiple-value-bind (section instructions) (qpack-encode-field-section encoder 4 fields)
      (ok (string= "030081" (to-hex (subseq section 0 3))) "two dynamic references")
      (ok (string= "" (to-hex instructions)))
      (ok (equal fields (qpack-decode-field-section decoder 4 section))))))

(deftest qpack-never-indexed
  (let ((encoder (make-qpack-encoder :max-table-capacity 4096 :blocked-streams 4))
        (decoder (make-qpack-decoder :max-table-capacity 4096 :blocked-streams 4)))
    (multiple-value-bind (section instructions)
        (qpack-encode-field-section encoder 0 '(("authorization" "secret" :index :never)
                                                ("x-token" "t" :index :never)
                                                ("x-plain" "p" :index nil)))
      (ok (string= "3fe11f" (to-hex instructions)) "capacity only: nothing inserted")
      (qpack-decoder-receive decoder instructions)
      (ok (equal '(("authorization" "secret" :index :never)
                   ("x-token" "t" :index :never)
                   ("x-plain" "p"))
                 (qpack-decode-field-section decoder 0 section))))
    (ok (null (qpack-encoder-entries encoder)))))

(deftest qpack-ls-qpack-interop
  (let ((in-order (make-qpack-decoder :max-table-capacity 4096 :blocked-streams 16))
        (late (make-qpack-decoder :max-table-capacity 4096 :blocked-streams 16)))
    (loop for (stream-id hex-instructions hex-section hex-fields) in (fixture-forms "qpack-interop")
          for fields = (fixture-fields hex-fields)
          for instructions = (hex hex-instructions)
          for section = (hex hex-section)
          do (qpack-decoder-receive in-order instructions)
             (ok (equal fields (name-values (qpack-decode-field-section in-order stream-id section)))
                 (format nil "ls-qpack stream ~D" stream-id))
             ;; The same octets with the encoder stream late: block, then resume.
             (multiple-value-bind (decoded status) (qpack-decode-field-section late stream-id section)
               (when (eq status :blocked)
                 (ok (member stream-id (qpack-decoder-receive late instructions)))
                 (setf instructions #()
                       decoded (qpack-decode-field-section late stream-id section)))
               (qpack-decoder-receive late instructions)
               (ok (equal fields (name-values decoded)))))
    (ok (equal (qpack-decoder-entries in-order) (qpack-decoder-entries late)))))

(defun qpack-round-trip (fields-list &key (capacity 4096) (blocked 16) (lag 0) huffman)
  "Encode FIELDS-LIST on streams 0, 4, 8, ...; the encoder stream reaches the
   decoder LAG sections late. Every section must decode to its fields."
  (let ((encoder (make-qpack-encoder :max-table-capacity capacity :blocked-streams blocked
                                     :huffman (or huffman :shorter)))
        (decoder (make-qpack-decoder :max-table-capacity capacity :blocked-streams blocked))
        (in-flight '())                 ; encoder stream chunks not delivered yet
        (waiting '()))                  ; (stream-id section fields) blocked
    (flet ((deliver ()
             (let ((unblocked (qpack-decoder-receive decoder (pop in-flight))))
               (dolist (stream-id unblocked)
                 (destructuring-bind (section fields) (cdr (assoc stream-id waiting))
                   (ok (equal fields (qpack-decode-field-section decoder stream-id section)))
                   (setf waiting (remove stream-id waiting :key #'car))))
               (qpack-encoder-receive encoder (qpack-decoder-take-instructions decoder)))))
      (loop for fields in fields-list
            for stream-id from 0 by 4
            do (multiple-value-bind (section instructions)
                   (qpack-encode-field-section encoder stream-id fields)
                 (setf in-flight (append in-flight (list instructions)))
                 (when (> (length in-flight) lag)
                   (deliver))
                 (multiple-value-bind (decoded status)
                     (qpack-decode-field-section decoder stream-id section)
                   (if (eq status :blocked)
                       (push (list stream-id section fields) waiting)
                       (ok (equal fields decoded))))
                 (qpack-encoder-receive encoder (qpack-decoder-take-instructions decoder))))
      (loop while in-flight do (deliver))
      (ok (null waiting) "every blocked section was decoded")
      (ok (equal (qpack-encoder-entries encoder) (qpack-decoder-entries decoder))))))

(defun interop-fields ()
  (loop for (nil nil nil hex-fields) in (fixture-forms "qpack-interop")
        collect (fixture-fields hex-fields)))

(deftest qpack-round-trip-in-order
  (qpack-round-trip (interop-fields)))

(deftest qpack-round-trip-lagging-encoder-stream
  (qpack-round-trip (interop-fields) :lag 3)
  (qpack-round-trip (interop-fields) :lag 3 :blocked 0)
  (qpack-round-trip (interop-fields) :lag 2 :blocked 1 :huffman t))

(deftest qpack-round-trip-small-table
  ;; Constant eviction pressure, and a wrapping Required Insert Count
  ;; (MaxEntries 4, so it wraps every 8 inserts).
  (qpack-round-trip (interop-fields) :capacity 128 :lag 1 :blocked 2)
  (qpack-round-trip (interop-fields) :capacity 0))

(deftest qpack-split-encoder-stream
  (let ((encoder (make-qpack-encoder :max-table-capacity 4096 :blocked-streams 4))
        (decoder (make-qpack-decoder :max-table-capacity 4096 :blocked-streams 4)))
    (multiple-value-bind (section instructions)
        (qpack-encode-field-section encoder 0 '(("x-split" "a longer value to cut up")))
      (loop for octet across instructions
            do (qpack-decoder-receive decoder (vector octet)))
      (ok (equal '(("x-split" "a longer value to cut up"))
                 (qpack-decode-field-section decoder 0 section))))
    ;; Decoder stream octets one at a time too.
    (loop for octet across (qpack-decoder-take-instructions decoder)
          do (qpack-encoder-receive encoder (vector octet)))
    (ok (= 1 (qpack-encoder-known-received-count encoder)))))

(deftest-parametrize qpack-encoder-stream-errors
    ((hex-octets why)
     ("3fbe01" "capacity above the maximum (221 > 220)")
     ("ff2400" "static index 99 in an insert")
     ("8000" "dynamic name reference into an empty table")
     ("00" "duplicate in an empty table"))
  (ok (signals (qpack-decoder-receive (rfc9204-decoder) (hex hex-octets))
               'qpack-encoder-stream-error)
      why))

(deftest qpack-insert-larger-than-capacity
  (let ((decoder (rfc9204-decoder)))
    (qpack-decoder-receive decoder (hex "2a"))  ; capacity 10
    (ok (signals (qpack-decoder-receive decoder (hex "c000")) 'qpack-encoder-stream-error))))

(deftest-parametrize qpack-decompression-errors
    ((hex-section why)
     ("0000ff24" "static index 99")
     ("0e00" "encoded Required Insert Count above 2 * MaxEntries")
     ("0281" "Required Insert Count 1 with a negative Base")
     ("000080" "dynamic reference with Required Insert Count 0")
     ("0000" "fine: empty section")
     ("00005f" "cut off"))
  (let ((decoder (rfc9204-decoder)))
    (if (string= why "fine: empty section")
        (ok (equal '(nil nil) (multiple-value-list
                               (qpack-decode-field-section decoder 0 (hex hex-section)))))
        (ok (signals (qpack-decode-field-section decoder 0 (hex hex-section))
                     'qpack-decompression-failed)
            why))))

(deftest qpack-too-many-blocked-streams
  (let ((decoder (rfc9204-decoder)))
    (ok (eq :blocked (nth-value 1 (qpack-decode-field-section decoder 4 (hex "0200c0")))))
    (ok (eq :blocked (nth-value 1 (qpack-decode-field-section decoder 4 (hex "0200c0"))))
        "the same stream again is fine")
    (ok (signals (qpack-decode-field-section decoder 8 (hex "0200c0")) 'qpack-decompression-failed))))

(deftest qpack-decoder-stream-errors
  (let ((encoder (make-qpack-encoder :max-table-capacity 220 :blocked-streams 1)))
    (ok (signals (qpack-encoder-receive encoder (hex "84")) 'qpack-decoder-stream-error)
        "acknowledgment with no section pending")
    (ok (signals (qpack-encoder-receive (make-qpack-encoder) (hex "00")) 'qpack-decoder-stream-error)
        "increment 0")
    (ok (signals (qpack-encoder-receive (make-qpack-encoder) (hex "01")) 'qpack-decoder-stream-error)
        "increment past the inserts")
    (handler-case (qpack-encoder-receive (make-qpack-encoder) (hex "01"))
      (qpack-decoder-stream-error (e)
        (ok (= #x202 (field-compression-error-code e)))))))

(defun overlong-integer (first)
  "FIRST (all prefix bits set) and more continuation octets than any limit."
  (apply #'octets first (append (make-list 10 :initial-element #xFF) (list #x01))))

(deftest-parametrize field-entries-signal-their-own-class
    ;; #66: helpers signal plain decode errors; each public entry names its class.
    ((entry class input)
     ;; bad integer
     (:hpack 'hpack-decode-error (overlong-integer #xFF))
     (:field-section 'qpack-decompression-failed (concatenate '(vector (unsigned-byte 8))
                                                              (octets 0 0) (overlong-integer #xFF)))
     (:encoder-stream 'qpack-encoder-stream-error (overlong-integer #x3F))
     (:decoder-stream 'qpack-decoder-stream-error (overlong-integer #xFF))
     ;; bad Huffman: 8 one bits of padding
     (:hpack 'hpack-decode-error (octets #x00 #x81 #xFF))
     (:field-section 'qpack-decompression-failed (octets 0 0 #x29 #xFF))
     (:encoder-stream 'qpack-encoder-stream-error (octets #x61 #xFF))
     ;; string longer than :max-string-length 2
     (:hpack 'hpack-decode-error (octets #x00 #x03 97 98 99))
     (:field-section 'qpack-decompression-failed (octets 0 0 #x23 97 98 99))
     (:encoder-stream 'qpack-encoder-stream-error (octets #x43 97 98 99)))
  (let ((decoder (make-qpack-decoder :max-table-capacity 4096 :max-string-length 2))
        (encoder (make-qpack-encoder :max-table-capacity 4096)))
    (handler-case
        (progn
          (ecase entry
            (:hpack (hpack-decode-fields (make-hpack-backend :max-string-length 2) input))
            (:field-section (qpack-decode-field-section decoder 0 input))
            (:encoder-stream (qpack-decoder-receive decoder input))
            (:decoder-stream (qpack-encoder-receive encoder input)))
          (fail "no error"))
      (encoding-decode-error (e)
        (ok (eq class (type-of e)) (format nil "~A: ~A" entry e))
        (ok (typep (encoding-error-cause e) 'encoding-decode-error) "cause kept")))))

(deftest qpack-encoder-settings
  (let ((encoder (make-qpack-encoder)))
    (ok (string= "0000" (to-hex (subseq (qpack-encode-field-section encoder 0 '(("x-a" "1"))) 0 2))))
    (ok (signals (qpack-encoder-set-capacity encoder 100) 'encoding-encode-error)
        "above the peer's maximum of 0")
    (qpack-encoder-apply-settings encoder :max-table-capacity 4096 :blocked-streams 8)
    (ok (= 4096 (qpack-encoder-table-capacity encoder)))
    (ok (string= "3fe11f" (to-hex (qpack-encoder-take-instructions encoder))))
    (ok (signals (qpack-encoder-apply-settings encoder :max-table-capacity 100)
                 'encoding-encode-error)
        "the maximum is fixed once set")))

(deftest qpack-capacity-reduction-keeps-entries-in-use
  (let ((encoder (make-qpack-encoder :max-table-capacity 4096 :blocked-streams 4)))
    (qpack-encode-field-section encoder 0 '(("x-a" "1")))
    (ok (signals (qpack-encoder-set-capacity encoder 0) 'encoding-encode-error)
        "the entry is not acknowledged")
    (qpack-encoder-receive encoder (hex "80"))
    (qpack-encoder-set-capacity encoder 0)
    (ok (null (qpack-encoder-entries encoder)))))
