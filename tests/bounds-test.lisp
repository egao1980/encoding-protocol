(in-package #:encoding-protocol/tests)

;;; Issue #104: :START / :END outside the data signal TYPE-ERROR. The case
;;; that gave wrong output is a buffer with a fill pointer (a receive buffer):
;;; an END past the fill pointer read the stale elements behind it.

(defun stale-buffer (element-type live stale)
  "LIVE behind a fill pointer, with STALE left over after it."
  (let ((all (concatenate 'vector live stale)))
    (make-array (length all) :element-type element-type :initial-contents all
                             :fill-pointer (length live))))

(defun octet-buffer () (stale-buffer '(unsigned-byte 8) #(97 98 99 100) #(97 97 97 97)))
(defun untyped-buffer () (stale-buffer t #(97 98 99 100) #(97 97 97 97)))
(defun char-buffer () (stale-buffer 'character "abcd" "6162"))

(defparameter *range-functions*
  (list (list 'decode-utf-8-strict #'octet-buffer #'decode-utf-8-strict)
        (list 'decode-utf-8-lenient #'octet-buffer #'decode-utf-8-lenient)
        (list 'decode-utf-8-lenient #'untyped-buffer #'decode-utf-8-lenient)
        (list 'decode-utf-8-chunk #'octet-buffer #'decode-utf-8-chunk)
        (list 'utf-8-decoder-feed #'untyped-buffer
              (lambda (data &rest range)
                (apply #'utf-8-decoder-feed (make-utf-8-decoder) data range)))
        (list 'utf-8-incomplete-tail-length #'octet-buffer #'utf-8-incomplete-tail-length)
        (list 'incomplete-tail-length #'octet-buffer #'incomplete-tail-length)
        (list 'utf-8-length #'char-buffer #'utf-8-length)
        (list 'encode-utf-8 #'char-buffer #'encode-utf-8)
        (list 'string-code-points #'char-buffer #'string-code-points)
        (list 'encode-base16 #'octet-buffer #'encode-base16)
        (list 'decode-base16 #'char-buffer #'decode-base16)
        (list 'decode-html #'char-buffer #'decode-html)
        (list 'hpack-huffman-encoded-length #'octet-buffer #'hpack-huffman-encoded-length)
        (list 'hpack-huffman-encoded-length #'char-buffer #'hpack-huffman-encoded-length)
        (list 'hpack-huffman-encode #'octet-buffer #'hpack-huffman-encode)
        (list 'hpack-huffman-decode #'octet-buffer #'hpack-huffman-decode)
        (list 'hpack-decode-fields #'octet-buffer
              (lambda (data &rest range)
                (apply #'hpack-decode-fields (make-hpack-backend) data range)))
        (list 'qpack-encoder-receive #'octet-buffer
              (lambda (data &rest range)
                (apply #'qpack-encoder-receive (make-qpack-encoder) data range)))
        (list 'qpack-decoder-receive #'octet-buffer
              (lambda (data &rest range)
                (apply #'qpack-decoder-receive (make-qpack-decoder) data range)))
        (list 'qpack-decode-field-section #'octet-buffer
              (lambda (data &rest range)
                (apply #'qpack-decode-field-section (make-qpack-decoder) 0 data range))))
  "(NAME MAKE-DATA FUNCTION): four live elements, four stale ones.")

(deftest range-outside-the-data-is-a-type-error
  (loop for (name make-data function) in *range-functions*
        do (loop for range in '((:end 6) (:start 3 :end 2) (:start -1 :end 3) (:start 5))
                 do (ok (signals (apply function (funcall make-data) range) 'type-error)
                        (format nil "~(~A~) ~S" name range)))))

(deftest reader-end-outside-the-data-is-a-type-error
  ;; The functions that read one item at an index: START at END has its own
  ;; answer (truncated, 0), an END past the data does not.
  (let ((octets (stale-buffer '(unsigned-byte 8) #(255 255) #(1 1)))
        (cut (stale-buffer '(unsigned-byte 8) #(#xE2 #x82) #(#xAC 0)))
        (reference (stale-buffer 'character "&l" "t;")))
    (ok (signals (decode-prefix-integer octets 0 8 :end 3) 'type-error))
    (ok (signals (decode-uleb128 octets 0 :end 3) 'type-error))
    (ok (signals (decode-uleb128 octets 0 :end 3 :bits 32) 'type-error))
    (ok (signals (decode-sleb128 octets 0 :end 3) 'type-error))
    (ok (signals (utf-8-sequence-length cut 0 3) 'type-error))
    (ok (signals (html-character-reference-at reference 0 :end 4) 'type-error))
    (ok (signals (decode-prefix-integer octets 2 8) 'encoding-truncated-input))
    (ok (signals (decode-uleb128 octets 2) 'leb128-truncated))
    (ok (eql 0 (utf-8-sequence-length cut 2)))
    (ok (null (html-character-reference-at reference 2)))))

(deftest qpack-bad-range-leaves-the-input-alone
  ;; The octets before a bad END used to stay in the decoder's input.
  (let ((decoder (make-qpack-decoder :max-table-capacity 220))
        (cut (octets-of #x3f)))
    (ok (signals (qpack-decoder-receive decoder cut :end 2) 'type-error))
    ;; Set Dynamic Table Capacity 220: 3F BD 01 (RFC 9204 B.2).
    (ok (null (qpack-decoder-receive decoder (octets-of #x3f #xbd #x01))))))
