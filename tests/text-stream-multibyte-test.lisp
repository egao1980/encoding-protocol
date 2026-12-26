(in-package #:encoding-protocol/tests)

;;; Issue #91: MAKE-TEXT-STREAM over multi-byte charsets and UTF-16 / UTF-32
;;; (process-backend-uiop#65). Expected octets come from ENCODE, which matches
;;; Python's codecs; ill-formed input splits as Python's errors="replace".

(defparameter *multibyte-samples*
  (let ((astral (string (code-char #x1F600))))
    `((:shift_jis . "a日本語b")
      (:cp932 . "a日本語①b")
      (:euc-jp . "a日本語b")
      (:gbk . "a中文測b")
      (:gb2312 . "a中文b")
      (:gb18030 . ,(concatenate 'string "a中文" astral "b"))
      (:big5 . "a中文b")
      (:euc-kr . "a한국어b")
      (:cp949 . "a한국어똠b")
      (:utf-16le . ,(concatenate 'string "aé日" astral "b"))
      (:utf-16be . ,(concatenate 'string "aé日" astral "b"))
      (:utf-32le . ,(concatenate 'string "aé日" astral "b"))
      (:utf-32be . ,(concatenate 'string "aé日" astral "b"))))
  "Encoding → a string it can encode, with multi-octet characters.")

(defun stream-over (octets &rest args)
  (apply #'make-text-stream (apply #'octet-stream (coerce octets 'list)) args))

(defun read-all-chars (stream)
  (with-output-to-string (out)
    (loop for c = (read-char stream nil :eof)
          until (eq c :eof)
          do (write-char c out))))

(defun lcg-state (n)
  "State of LCG: a list holding N."
  (list n))

(defun lcg (state limit)
  "The next pseudo-random integer below LIMIT, the same on every Lisp."
  (setf (first state) (mod (+ (* 1103515245 (first state)) 12345) (expt 2 31)))
  (mod (ash (first state) -8) limit))

(deftest text-stream-multibyte-accepted
  (loop for (encoding . nil) in *multibyte-samples*
        do (ok (eq (normalize-encoding encoding)
                   (text-stream-encoding (make-text-stream (octet-stream) :encoding encoding)))
               (format nil "~S accepted" encoding))))

(deftest text-stream-multibyte-refused
  ;; Stateful ISO-2022-JP stays refused (the BOM forms are taken since #94).
  (ok (signals (make-text-stream (octet-stream) :encoding :iso-2022-jp) 'encoding-error)
      ":ISO-2022-JP refused"))

(deftest-parametrize text-stream-bom-read
    ((encoding octets text)
     :ids ("utf-16-le-bom" "utf-16-be-bom" "utf-16-no-bom" "utf-16-second-bom"
           "utf-32-le-bom" "utf-32-be-bom" "utf-32-no-bom" "utf-16-empty")
     (:utf-16 '(#xff #xfe #x61 0 #x3d #xd8 0 #xde) '("a" #x1F600))
     (:utf-16 '(#xfe #xff 0 #x61) '("a"))
     (:utf-16 '(0 #x61 0 #x62) '("ab"))
     (:utf-16 '(#xff #xfe #xff #xfe #x61 0) '(#xFEFF "a"))
     (:utf-32 '(#xff #xfe 0 0 #x61 0 0 0) '("a"))
     (:utf-32 '(0 0 #xfe #xff 0 0 0 #x61) '("a"))
     (:utf-32 '(0 0 0 #x61) '("a"))
     (:utf-16 '() '()))
  ;; #94: a leading BOM picks the order and is not read; big-endian without
  ;; one, as DECODE.
  (let ((expected (apply #'concatenate 'string
                         (mapcar (lambda (x) (if (stringp x) x (code-point-string x))) text)))
        (bytes (apply #'octets octets)))
    (ok (string= expected (read-all-chars (stream-over bytes :encoding encoding :line-end :lf))))
    (ok (string= expected (decode bytes :encoding encoding)) "as DECODE")))

(deftest text-stream-bom-octets
  ;; READ-BYTE and UNREAD-CHAR never see the BOM; TEXT-STREAM-ENCODING keeps
  ;; the BOM form.
  (let ((s (stream-over (octets #xff #xfe #x61 0 #x62 0) :encoding "UTF-16" :line-end :lf)))
    (ok (eq :utf-16 (text-stream-encoding s)))
    (ok (char= #\a (read-char s)))
    (unread-char #\a s)
    (ok (eql #x61 (read-byte s)) "the unread character's first octet")
    (ok (eql 0 (read-byte s)))
    (ok (char= #\b (read-char s))))
  ;; Octets read before the first character do not count.
  (let ((s (stream-over (octets 7 #xfe #xff 0 #x61) :encoding :utf-16 :line-end :lf)))
    (ok (eql 7 (read-byte s)))
    (ok (string= "a" (read-all-chars s))))
  ;; One octet: input ends inside a character.
  (ok (signals (read-char (stream-over (octets #xff) :encoding :utf-16 :line-end :lf))
               'encoding-transcode-error)))

(deftest text-stream-bom-write
  ;; #94: the BOM before the first character, then little-endian, as ENCODE.
  (dolist (encoding '(:utf-16 :utf-32))
    (let* ((binary (octet-stream))
           (s (make-text-stream binary :encoding encoding :line-end :crlf)))
      (write-byte 7 s)
      (write-string (format nil "a~%") s)
      (write-char #\b s)
      (finish-output s)
      (ok (equal (cons 7 (coerce (encode (format nil "a~C~Cb" #\Return #\Newline)
                                         :encoding encoding)
                                 'list))
                 (written binary))
          (format nil "~S: BOM once, after the octet written first" encoding))))
  ;; A write call that fails writes no BOM; the next one does.
  ;; A low surrogate is invalid here even on ABCL, which buffers a high
  ;; surrogate until it sees the next character.
  (let* ((binary (octet-stream))
         (s (make-text-stream binary :encoding :utf-16 :line-end :lf)))
    (ok (signals (write-char (code-char #xDC00) s) 'encoding-transcode-error))
    (ok (null (written binary)))
    (write-char #\a s)
    (ok (equal '(#xff #xfe #x61 0) (written binary))))
  ;; Read and write orders are separate on a bidirectional stream.
  (let* ((binary (octet-stream 0 #x61))
         (s (make-text-stream binary :encoding :utf-16 :line-end :lf)))
    (ok (char= #\a (read-char s)))
    (write-char #\b s)
    (ok (equal '(#xff #xfe #x62 0) (written binary)))))

(deftest text-stream-multibyte-read
  (loop for (encoding . sample) in *multibyte-samples*
        do (ok (string= sample (read-all-chars (stream-over (encode sample :encoding encoding)
                                                            :encoding encoding :line-end :lf)))
               (format nil "~S reads ~S" encoding sample))))

(deftest text-stream-multibyte-write
  (loop for (encoding . sample) in *multibyte-samples*
        do (let* ((binary (octet-stream))
                  (s (make-text-stream binary :encoding encoding :line-end :lf)))
             (write-string sample s)
             (finish-output s)
             (ok (equal (coerce (encode sample :encoding encoding) 'list) (written binary))
                 (format nil "~S writes ~S" encoding sample)))))

(deftest text-stream-multibyte-octet-position
  ;; READ-CHAR takes exactly one character's octets; READ-BYTE gets the next.
  (let ((s (stream-over (encode "日a" :encoding :gb18030) :encoding :gb18030 :line-end :lf)))
    (ok (char= #\日 (read-char s)))
    (ok (eql 97 (read-byte s))))
  (let ((s (stream-over (encode "日a" :encoding :utf-16le) :encoding :utf-16le :line-end :lf)))
    (ok (char= #\日 (read-char s)))
    (ok (eql 97 (read-byte s)))
    (ok (eql 0 (read-byte s))))
  ;; CODE-POINT-STRING: one character, or a surrogate pair where
  ;; CHAR-CODE-LIMIT is #x10000 (ABCL, #98).
  (let* ((text (code-point-string #x1F600))
         (s (stream-over (encode text :encoding :utf-16be)
                         :encoding :utf-16be :line-end :lf))
         (read (coerce (loop repeat (length text) collect (read-char s)) 'string)))
    (ok (equal '(#x1F600) (string-code-points read)))
    (ok (eq :eof (read-byte s nil :eof)))))

(deftest text-stream-multibyte-unread
  ;; UNREAD-CHAR puts the character's octets back.
  (let ((s (stream-over (encode "日a" :encoding :gb18030) :encoding :gb18030 :line-end :lf)))
    (let ((c (read-char s)))
      (unread-char c s)
      (ok (eql #xc8 (read-byte s)))
      (ok (eql #xd5 (read-byte s)))
      (ok (char= #\a (read-char s)))))
  (let ((s (stream-over (encode "中x" :encoding :big5) :encoding :big5 :line-end :lf)))
    (ok (char= #\中 (peek-char nil s)))
    (ok (char= #\中 (read-char s)))
    (ok (char= #\x (read-char s)))))

(deftest text-stream-multibyte-ill-formed
  ;; Each error is ENCODING-TRANSCODE-ERROR; USE-VALUE gives the character to
  ;; read in its place. Characters and errors as Python's errors="replace".
  (dolist (case '((:shift_jis (#x61 #x81 #x20 #x62) "a? b")
                  (:gb18030 (#x61 #x81 #x30 #x7a #x62) "a?0zb")
                  (:gb18030 (#x61 #x81 #x30) "a?")
                  (:euc-kr (#x61 #xb0 #xa1 #xff #x62) "a가?b")
                  (:big5 (#x61 #xa4) "a?")
                  (:utf-16le (#x61 0 0 #xd8 #x62 0) "a?b")
                  (:utf-16be (0 #x61 0) "a?")
                  (:utf-32le (#x61 0 0 0 0 0 #x11 0 #x62 0 0 0) "a?b")))
    (destructuring-bind (encoding bytes expected) case
      (let ((errors 0))
        (ok (string= expected
                     (handler-bind ((encoding-transcode-error
                                      (lambda (e)
                                        (declare (ignore e))
                                        (incf errors)
                                        (use-value #\?))))
                       (read-all-chars (stream-over bytes :encoding encoding :line-end :lf))))
            (format nil "~S ~S reads ~S" encoding bytes expected))
        (ok (eql 1 errors) (format nil "~S ~S: one error" encoding bytes))))))

(deftest-parametrize text-stream-multibyte-replace-split
    ((codec)
     ("shift_jis") ("cp932") ("euc_jp") ("gbk") ("gb2312") ("gb18030")
     ("big5") ("euc_kr") ("cp949"))
  ;; #93: errors split as Python's errors="replace" splits them: a bad unit
  ;; owns its lead octet; input ending inside a sequence Python waits for is
  ;; one error. Expected values: fixtures/cjk-replace.sexp.
  (let ((rows (fixture-entry "cjk-replace" codec))
        (encoding (normalize-encoding codec))
        (wrong '()))
    (dolist (row rows)
      (destructuring-bind (octets &rest expected) row
        (let ((got (handler-bind ((encoding-transcode-error
                                    (lambda (e) (use-value (code-char #xFFFD) e))))
                     (string-code-points
                      (read-all-chars (stream-over (apply #'octets octets)
                                                   :encoding encoding :line-end :lf))))))
          (unless (equal got expected)
            (push (list octets expected got) wrong)))))
    (ok (null wrong)
        (format nil "~A: ~D of ~D agree~@[, first ~S~]" codec
                (- (length rows) (length wrong)) (length rows) (car (last wrong))))))

(deftest text-stream-multibyte-continue-skips
  (ok (string= "a b"
               (handler-bind ((encoding-transcode-error #'continue))
                 (read-all-chars (stream-over '(#x61 #x81 #x20 #x62)
                                              :encoding :shift_jis :line-end :lf))))))

;;; #119: :REPLACEMENT.

(deftest-parametrize text-stream-replacement-reads-as-decode
    ((encoding)
     (:utf-8) (:utf-16) (:utf-16le) (:utf-16be) (:utf-32) (:utf-32le) (:utf-32be)
     (:ascii) (:windows-1252) (:shift_jis) (:cp932) (:euc-jp) (:gbk) (:gb2312)
     (:gb18030) (:big5) (:euc-kr) (:cp949))
  (let ((state (lcg-state 119))
        (wrong '()))
    (dotimes (i 200)
      (let ((octets (apply #'octets (loop repeat (lcg state 12) collect (lcg state 256)))))
        (dolist (replacement (list #\? (code-char #xFFFD) nil))
          (let ((got (read-all-chars (stream-over octets :encoding encoding :line-end :lf
                                                         :replacement replacement)))
                (expected (decode octets :encoding encoding :replacement replacement)))
            (unless (string= got expected)
              (push (list octets replacement expected got) wrong))))))
    (ok (null wrong)
        (format nil "~A: ~D of 600 agree with DECODE~@[, first ~S~]" encoding
                (- 600 (length wrong)) (car (last wrong))))))

(deftest text-stream-multibyte-unencodable
  ;; A character the charset cannot hold signals from the write call, before
  ;; any of its octets reach BINARY.
  (let* ((binary (octet-stream))
         (s (make-text-stream binary :encoding :shift_jis :line-end :lf)))
    (write-char #\a s)
    (ok (signals (write-char (code-char #x1F600) s) 'encoding-transcode-error))
    (ok (signals (write-char #\한 s) 'encoding-transcode-error))
    (finish-output s)
    (ok (equal '(97) (written binary)))))

(deftest text-stream-multibyte-crlf
  ;; Line ends are characters: CR LF encoded in the charset.
  (let* ((binary (octet-stream))
         (s (make-text-stream binary :encoding :gb18030 :line-end :crlf)))
    (write-line "中" s)
    (finish-output s)
    (ok (equal (append (coerce (encode "中" :encoding :gb18030) 'list) '(13 10))
               (written binary))))
  (let* ((binary (octet-stream))
         (s (make-text-stream binary :encoding :utf-16le :line-end :crlf)))
    (write-line "a" s)
    (finish-output s)
    (ok (equal '(97 0 13 0 10 0) (written binary))))
  (let ((s (stream-over '(97 0 13 0 10 0 98 0) :encoding :utf-16le :line-end :crlf)))
    (ok (string= "a" (read-line s)))
    (ok (string= "b" (read-line s nil)))))
