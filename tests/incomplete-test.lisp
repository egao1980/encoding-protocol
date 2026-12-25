(in-package #:encoding-protocol/tests)

;;; Issue #79: decode a buffer cut in the middle of a character
;;; (process-backend-uiop#55: output cut at :output-limit).

(defun octets-of (&rest bytes)
  (make-array (length bytes) :element-type '(unsigned-byte 8) :initial-contents bytes))

;;; (encoding text): TEXT's characters encode one by one to the lengths that
;;; make the character boundaries of (encode-to-octets text).
(defparameter *cut-samples*
  '((:utf-8 "aé日😀")
    (:utf-16le "a日😀")
    (:utf-16be "a日😀")
    (:utf-32le "a日")
    (:utf-32be "a日")
    (:shift_jis "aｱ日本")
    (:euc-jp "aｱ日本")
    (:gb18030 "a中😀€")
    (:big5 "a中文")
    (:euc-kr "a한국")
    (:gbk "a中")
    (:iso-8859-1 "aé")
    (:windows-1251 "aЖ")))

(defun boundaries (encoding text)
  "Octet offsets where a character of TEXT starts or the text ends."
  (let ((at 0) (bounds (list 0)))
    (loop for ch across text
          do (incf at (length (encode-to-octets (string ch) :encoding encoding)))
             (push at bounds))
    (nreverse bounds)))

(defun expected-tail (bounds k)
  (- k (loop for b in bounds when (<= b k) maximize b)))

(deftest incomplete-tail-length-every-cut
  (loop for (encoding text) in *cut-samples*
        do (let* ((octets (encode-to-octets text :encoding encoding))
                  (bounds (boundaries encoding text)))
             (ok (= (length octets) (car (last bounds)))
                 (format nil "~(~s~): per-character lengths add up" encoding))
             (loop for k from 0 to (length octets)
                   do (ok (eql (expected-tail bounds k)
                               (incomplete-tail-length (subseq octets 0 k) :encoding encoding))
                           (format nil "~(~s~) cut at ~d" encoding k))))))

(deftest decode-octets-incomplete-drop-every-cut
  (loop for (encoding text) in *cut-samples*
        do (let* ((octets (encode-to-octets text :encoding encoding))
                  (bounds (boundaries encoding text)))
             (loop for k from 0 to (length octets)
                   for whole = (loop for b in bounds for i from 0
                                     when (<= b k) maximize i)
                   do (multiple-value-bind (string dropped)
                          (decode-octets (subseq octets 0 k) :encoding encoding :incomplete :drop)
                        (ok (equal (subseq text 0 whole) string)
                            (format nil "~(~s~) cut at ~d decodes the whole characters" encoding k))
                        (ok (eql (expected-tail bounds k) dropped)
                            (format nil "~(~s~) cut at ~d: second value counts the dropped octets"
                                    encoding k)))))))

(deftest decode-octets-incomplete-default-is-error
  (let ((cut (octets-of #x61 #xe6 #x97)))
    (ok (signals (decode-octets cut :encoding :utf-8) 'encoding-transcode-error))
    (ok (signals (decode-octets cut :encoding :utf-8 :incomplete :error)
                 'encoding-transcode-error))
    (ok (equal "a" (decode-octets cut :encoding :utf-8 :incomplete :drop)))))

(deftest decode-octets-whole-buffer-unchanged
  (loop for (encoding text) in *cut-samples*
        do (let ((octets (encode-to-octets text :encoding encoding)))
             (ok (equal text (decode-octets octets :encoding encoding :incomplete :drop)))
             (ok (eql 0 (nth-value 1 (decode-octets octets :encoding encoding :incomplete :drop)))))))

;;; ISO-2022-JP is stateful: a tail is a cut escape sequence or a cut
;;; double-byte character. Ending in JIS X 0208 mode without the reset escape
;;; is complete. "a日本" = a ESC $ B 46 7C 4B 5C ESC ( B.
(deftest incomplete-iso-2022-jp
  (let ((octets (encode-to-octets "a日本" :encoding :iso-2022-jp)))
    (ok (equalp (octets-of 97 27 36 66 70 124 75 92 27 40 66) octets))
    (loop for (k tail text) in '((1 0 "a") (2 1 "a") (3 2 "a") (4 0 "a") (5 1 "a")
                                 (6 0 "a日") (7 1 "a日") (8 0 "a日本") (9 1 "a日本")
                                 (10 2 "a日本") (11 0 "a日本"))
          do (ok (eql tail (incomplete-tail-length (subseq octets 0 k) :encoding :iso-2022-jp))
                 (format nil "iso-2022-jp cut at ~d: tail ~d" k tail))
             (ok (equal text (decode-octets (subseq octets 0 k) :encoding :iso-2022-jp
                                                                :incomplete :drop))
                 (format nil "iso-2022-jp cut at ~d decodes ~s" k text)))))

(deftest incomplete-tail-length-agrees-with-utf-8-function
  (loop for bytes in '((#x61 #xe3) (#x61 #xe3 #x81) (#x61 #xe3 #x81 #x82) (#x61 #xf0 #x9f #x98)
                       (#x61 #xc3) (#x61 #x80) (#xe3 #x81 #xe3) (#xf8 #x80) ())
        do (let ((o (apply #'octets-of bytes)))
             (ok (eql (utf-8-incomplete-tail-length o) (incomplete-tail-length o :encoding :utf-8))
                 (format nil "~s" bytes)))))

(deftest incomplete-tail-length-start-end
  (let ((o (octets-of #x61 #xe6 #x97 #xa5 #x62)))
    (ok (eql 2 (incomplete-tail-length o :encoding :utf-8 :end 3)))
    (ok (eql 0 (incomplete-tail-length o :encoding :utf-8 :end 4)))
    (ok (eql 1 (incomplete-tail-length o :encoding :utf-8 :start 0 :end 2)))
    (ok (eql 0 (incomplete-tail-length o :encoding :utf-8 :start 4)))))

(deftest incomplete-bad-range-is-a-type-error
  ;; #87: a bad START / END is a TYPE-ERROR, as for CL's sequence functions.
  (let ((o (octets-of #x93 #xfa #x93)))
    (dolist (args '((:end 4) (:start 4) (:start 3 :end 2) (:start -1) (:end -1)))
      (ok (signals (apply #'incomplete-tail-length o :encoding :shift-jis args) 'type-error)
          (format nil "incomplete-tail-length ~S" args))
      (ok (signals (apply #'utf-8-incomplete-tail-length o args) 'type-error)
          (format nil "utf-8-incomplete-tail-length ~S" args)))))

(deftest incomplete-ignores-babel-suppress-mode
  ;; #89: Babel's replacement mode does not hide the cut.
  (dolist (case '((:shift_jis (#x61 #x93) 1)
                  (:gb18030 (#x61 #x81 #x30) 2)
                  (:euc-kr (#x61 #xb0) 1)
                  (:iso-2022-jp (#x61 27 36) 2)))
    (destructuring-bind (encoding bytes tail) case
      (let ((o (apply #'octets-of bytes))
            (babel-encodings:*suppress-character-coding-errors* t))
        (ok (eql tail (incomplete-tail-length o :encoding encoding))
            (format nil "~S ~S" encoding bytes))
        (ok (equal '("a" t) (multiple-value-bind (s dropped)
                                (decode-octets o :encoding encoding :incomplete :drop)
                              (list s (eql dropped tail))))
            (format nil "~S ~S :drop" encoding bytes))))))

(deftest incomplete-cut-tail-in-babel-replacement-mode
  ;; #88: a cut tail is one U+FFFD to the end, as Python's errors="replace"
  ;; (gb18030, iso2022_jp; checked 2026-12-25).
  (dolist (case '((:gb18030 (#x61 #x81 #x30))
                  (:gb18030 (#x61 #x81 #x30 #x81))
                  (:gb18030 (#x61 #x81))
                  (:iso-2022-jp (#x61 27 36))
                  (:iso-2022-jp (#x61 27))
                  (:iso-2022-jp (#x61 27 36 66 #x30))))
    (destructuring-bind (encoding bytes) case
      (let ((babel-encodings:*suppress-character-coding-errors* t))
        (ok (equal (coerce (list #\a (code-char #xfffd)) 'string)
                   (babel:octets-to-string (apply #'octets-of bytes) :encoding encoding))
            (format nil "~S ~S" encoding bytes))))))

;;; Ill-formed input is not a cut character: the tail counts 0 and :DROP
;;; still signals.
(deftest incomplete-ill-formed-tail-still-signals
  (loop for (encoding bytes) in '((:utf-8 (#x61 #x80))
                                  (:utf-16le (#x61 #x00 #x00 #xdc))   ; lone low surrogate
                                  (:shift_jis (#x61 #x80)))
        do (let ((o (apply #'octets-of bytes)))
             (ok (eql 0 (incomplete-tail-length o :encoding encoding))
                 (format nil "~(~s~) ~s: tail 0" encoding bytes))
             (ok (signals (decode-octets o :encoding encoding :incomplete :drop)
                          'encoding-transcode-error)
                 (format nil "~(~s~) ~s: :drop signals" encoding bytes)))))

(deftest incomplete-drop-malformed-before-the-tail-signals
  ;; An invalid byte before a cut tail: dropping the tail does not hide it.
  (ok (signals (decode-octets (octets-of #x61 #xff #x62 #xe6 #x97) :encoding :utf-8 :incomplete :drop)
               'encoding-transcode-error))
  ;; UTF-16LE: a high surrogate followed by a non-surrogate, then a cut unit.
  (ok (signals (decode-octets (octets-of #x3d #xd8 #x61 #x00 #x62) :encoding :utf-16le :incomplete :drop)
               'encoding-transcode-error)))

(deftest incomplete-surrogate-pair-cut
  ;; 😀 in UTF-16LE is 3D D8 00 DE: the high surrogate alone is 2 octets of tail.
  (ok (eql 2 (incomplete-tail-length (octets-of #x61 #x00 #x3d #xd8) :encoding :utf-16le)))
  (ok (eql 3 (incomplete-tail-length (octets-of #x61 #x00 #x3d #xd8 #x00) :encoding :utf-16le)))
  (ok (eql 3 (incomplete-tail-length (octets-of #x00 #x61 #xd8 #x3d #xde) :encoding :utf-16be))))

(deftest incomplete-transfer-encoding-refused
  (ok (signals (incomplete-tail-length (octets-of 1 2 3) :encoding :base64) 'encoding-error))
  (ok (signals (decode-octets (octets-of 65 65) :encoding :base64 :incomplete :drop)
               'encoding-error)))

(deftest incomplete-bad-option-and-unknown-encoding
  (ok (signals (decode-octets (octets-of 97) :encoding :utf-8 :incomplete :keep) 'type-error))
  (ok (signals (incomplete-tail-length (octets-of 97) :encoding "x-no-such-charset")
               'encoding-unknown-encoding)))

(deftest incomplete-default-encoding
  ;; ENCODING left out: the current default, as DECODE-OCTETS.
  (let ((*encoding* :utf-16le))
    (ok (eql 1 (incomplete-tail-length (octets-of #x61 #x00 #x62))))
    (ok (equal "a" (decode-octets (octets-of #x61 #x00 #x62) :incomplete :drop)))))
