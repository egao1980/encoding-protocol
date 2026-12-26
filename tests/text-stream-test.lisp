(in-package #:encoding-protocol/tests)

;;; Issue #54: MAKE-TEXT-STREAM (system encoding-protocol/text-stream), a
;;; bivalent character stream over a binary stream. mail-backend-smtp reads
;;; and writes SMTP through it in ISO-8859-1 in place of flexi-streams.

;;; An in-memory binary stream that records what the text stream passes on.
(defclass octet-test-stream (trivial-gray-streams:fundamental-binary-input-stream
                             trivial-gray-streams:fundamental-binary-output-stream)
  ((input :initarg :input :initform #() :reader test-input)
   (index :initform 0 :accessor test-index)
   (output :initform (make-array 0 :element-type '(unsigned-byte 8)
                                   :adjustable t :fill-pointer 0)
           :reader test-output)
   (finishes :initform 0 :accessor test-finishes)
   (closed :initform nil :accessor test-closed)))

(defmethod stream-element-type ((s octet-test-stream)) '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-read-byte ((s octet-test-stream))
  (if (< (test-index s) (length (test-input s)))
      (prog1 (aref (test-input s) (test-index s)) (incf (test-index s)))
      :eof))

(defmethod trivial-gray-streams:stream-listen ((s octet-test-stream))
  (< (test-index s) (length (test-input s))))

(defmethod trivial-gray-streams:stream-write-byte ((s octet-test-stream) byte)
  (vector-push-extend byte (test-output s))
  byte)

(defmethod trivial-gray-streams:stream-finish-output ((s octet-test-stream))
  (incf (test-finishes s))
  nil)

(defmethod trivial-gray-streams:stream-force-output ((s octet-test-stream))
  (incf (test-finishes s))
  nil)

(defmethod close ((s octet-test-stream) &key abort)
  (setf (test-closed s) (list :abort abort))
  (call-next-method))

(defun octet-stream (&rest bytes)
  (make-instance 'octet-test-stream
                 :input (coerce bytes '(vector (unsigned-byte 8)))))

(defun ascii-octets (string)
  (map 'list #'char-code string))

(defun written (binary)
  (coerce (test-output binary) 'list))

(deftest text-stream-latin-1-lines
  (let* ((binary (apply #'octet-stream
                        (append (ascii-octets "EHLO caf") '(#xE9 10)
                                (ascii-octets "250 ok") '(10))))
         (s (make-text-stream binary :encoding :iso-8859-1)))
    (ok (typep s 'text-stream))
    (ok (input-stream-p s))
    (ok (output-stream-p s))
    (ok (subtypep (stream-element-type s) 'character))
    (ok (eq binary (text-stream-underlying s)))
    (ok (eq :iso-8859-1 (text-stream-encoding s)))
    (ok (string= (format nil "EHLO caf~C" (code-char #xE9)) (read-line s)))
    (ok (string= "250 ok" (read-line s)))
    (ok (eq :eof (read-line s nil :eof)))))

(deftest text-stream-encoding-names
  ;; Any name NORMALIZE-ENCODING knows; the slot holds the canonical keyword.
  (ok (eq :iso-8859-1 (text-stream-encoding (make-text-stream (octet-stream) :encoding "latin-1"))))
  (ok (eq :utf-8 (stack-locale:with-locale-parameters (:encoding :utf-8 :line-end :lf)
                   (text-stream-encoding (make-text-stream (octet-stream))))))
  (ok (eq :cp1252 (text-stream-encoding (make-text-stream (octet-stream) :encoding "windows-1252"))))
  (ok (signals (make-text-stream (octet-stream) :encoding "x-no-such-charset")
          'encoding-unknown-encoding))
  ;; Transfer encodings and multibyte charsets other than UTF-8 are refused.
  (ok (signals (make-text-stream (octet-stream) :encoding :base64) 'encoding-error))
  (ok (signals (make-text-stream (octet-stream) :encoding "iso-2022-jp") 'encoding-error)))

(deftest text-stream-latin-1-is-octet-transparent
  (let* ((all (loop for i below 256 collect i))
         (in (make-text-stream (apply #'octet-stream all) :encoding :iso-8859-1 :line-end :lf))
         (binary (octet-stream))
         (out (make-text-stream binary :encoding :iso-8859-1 :line-end :lf)))
    (ok (equal all (loop repeat 256 collect (char-code (read-char in)))))
    (ok (eq :eof (read-char in nil :eof)))
    (write-string (coerce (mapcar #'code-char all) 'string) out)
    (finish-output out)
    (ok (equal all (written binary)))))

(deftest text-stream-write-and-finish-output
  (let* ((binary (octet-stream))
         (s (make-text-stream binary :encoding :iso-8859-1 :line-end :lf)))
    (write-string "MAIL FROM:<a@b>" s)
    (write-char #\Return s)
    (terpri s)
    (format s "~A~C" "caf" (code-char #xE9))
    (finish-output s)
    (ok (equal (append (ascii-octets "MAIL FROM:<a@b>") '(13 10) (ascii-octets "caf") '(#xE9))
               (written binary)))
    (ok (<= 1 (test-finishes binary)) "finish-output reaches the binary stream")
    (let ((before (test-finishes binary)))
      (force-output s)
      (ok (< before (test-finishes binary)) "force-output reaches the binary stream"))))

(deftest text-stream-unencodable-character
  (let ((s (make-text-stream (octet-stream) :encoding :iso-8859-1)))
    (ok (signals (progn (write-char (code-char #x20AC) s) (finish-output s))
            'encoding-transcode-error)))
  (let ((s (make-text-stream (octet-stream) :encoding :ascii)))
    (ok (signals (progn (write-string (string (code-char #xE9)) s) (finish-output s))
            'encoding-transcode-error)))
  (let ((s (make-text-stream (octet-stream 97 200 98) :encoding :ascii)))
    (ok (eql #\a (read-char s)))
    (ok (signals (read-char s) 'encoding-transcode-error))))

;;; #119: :REPLACEMENT.

(deftest text-stream-replacement-read
  (flet ((over (replacement &rest bytes)
           (make-text-stream (apply #'octet-stream bytes) :encoding :utf-8 :line-end :lf
                                                          :replacement replacement)))
    (let ((s (over #\? #x61 #xFF #x62)))
      (ok (equal '(#\a #\? #\b :eof) (loop repeat 4 collect (read-char s nil :eof))) "READ-CHAR"))
    (ok (equal "a?b" (read-line (over #\? #x61 #xFF #x62 #x0A))) "READ-LINE")
    (let ((buffer (make-string 8)))
      (ok (= 3 (read-sequence buffer (over #\? #x61 #xFF #x62))) "READ-SEQUENCE")
      (ok (equal "a?b" (subseq buffer 0 3))))
    (testing "NIL drops"
      (ok (equal "ab" (read-line (over nil #x61 #xFF #x62 #x0A))))
      (ok (eql :eof (read-char (over nil #xFF #xC3) nil :eof)) "up to end of input"))
    (testing "input ending inside a character is one bad unit"
      (ok (equal "a?" (read-line (over #\? #x61 #xC3)))))
    (testing "UNREAD-CHAR of a replacement puts its octets back"
      (let ((s (over #\? #xFF #x62)))
        (unread-char (read-char s) s)
        (ok (eql #xFF (read-byte s)))
        (ok (eql #\b (read-char s)))))
    (testing "many dropped octets in a row"
      (let ((bytes (make-array 200000 :element-type '(unsigned-byte 8) :initial-element #xFF)))
        (ok (eql :eof (read-char (make-text-stream (make-instance 'octet-test-stream :input bytes)
                                                   :encoding :utf-8 :replacement nil)
                                 nil :eof)))))
    (testing "left out: strict"
      (ok (signals (read-line (make-text-stream (octet-stream #xFF) :encoding :utf-8))
                   'encoding-transcode-error)))
    (ok (signals (over "?" #x61) 'type-error) "a character or NIL")))

(deftest text-stream-replacement-read-char-no-hang
  (let* ((binary (make-instance 'silent-test-stream
                                :input (make-array 3 :element-type '(unsigned-byte 8)
                                                     :initial-contents '(#xFF #xFF #x62))))
         (s (make-text-stream binary :encoding :utf-8 :replacement nil)))
    (setf (test-ready binary) 2)
    (ok (null (read-char-no-hang s)) "dropped octets, then nothing there: NIL, no blocking read")
    (setf (test-ready binary) 3)
    (ok (eql #\b (read-char-no-hang s)))))

(deftest text-stream-replacement-write
  (let ((euro (string (code-char #x20AC))))
    (flet ((sent (string encoding replacement &optional (line-end :lf))
             (let* ((binary (octet-stream))
                    (s (make-text-stream binary :encoding encoding :line-end line-end
                                                :replacement replacement)))
               (write-string string s)
               (finish-output s)
               (written binary))))
      (ok (equalp (ascii-octets "a?b") (sent (format nil "a~Ab" euro) :iso-8859-1 #\?)))
      (ok (equalp (ascii-octets "ab") (sent (format nil "a~Ab" euro) :iso-8859-1 nil)) "NIL drops")
      (ok (equalp (ascii-octets "a?b") (sent (format nil "a~Ab" euro) :shift_jis #\?))
          "a multi-octet charset")
      (ok (equalp '(13 10) (sent euro :ascii #\Newline :crlf)) "line ends apply to the replacement")
      (let ((c (handler-case (sent euro :ascii (code-char #xFFFD))
                 (encoding-transcode-error (c) c))))
        (ok (typep c 'encoding-transcode-error) "a replacement the encoding lacks: strict")
        (ok (search "U+20AC" (princ-to-string c)) "the error names the character written")))))

(deftest text-stream-is-bivalent
  ;; READ-CHAR takes exactly the octets of one character: READ-BYTE then
  ;; gets the next octet. Writes keep their order across the two.
  (let ((s (make-text-stream (octet-stream 65 1 2 66) :encoding :iso-8859-1)))
    (ok (eql #\A (read-char s)))
    (ok (eql 1 (read-byte s)))
    (ok (eql 2 (read-byte s)))
    (ok (eql #\B (read-char s)))
    (ok (eq :eof (read-byte s nil :eof))))
  (let ((s (make-text-stream (octet-stream #xC3 #xA9 7 #xE2 #x82 #xAC) :encoding :utf-8)))
    (ok (eql (code-char #xE9) (read-char s)))
    (ok (eql 7 (read-byte s)))
    (ok (eql (code-char #x20AC) (read-char s))))
  (let* ((binary (octet-stream))
         (s (make-text-stream binary :encoding :iso-8859-1)))
    (write-string "BDAT 2" s)
    (write-byte 0 s)
    (write-char #\x s)
    (write-sequence (coerce '(1 2) '(vector (unsigned-byte 8))) s)
    (finish-output s)
    (ok (equal (append (ascii-octets "BDAT 2") '(0) (ascii-octets "x") '(1 2))
               (written binary)))))

(deftest text-stream-peek-and-unread
  (let ((s (make-text-stream (octet-stream #xE2 #x82 #xAC 97 98) :encoding :utf-8)))
    (ok (eql (code-char #x20AC) (peek-char nil s)))
    (ok (eql (code-char #x20AC) (read-char s)))
    (unread-char (code-char #x20AC) s)
    (ok (eql (code-char #x20AC) (read-char s)))
    (ok (eql #\a (read-char s)))
    (ok (eql #\b (read-char-no-hang s)))
    (ok (eq :eof (read-char s nil :eof)))))

;;; #96: a binary stream with nothing to read yet, as a silent pipe.
(defclass silent-test-stream (octet-test-stream)
  ((ready :initform 0 :accessor test-ready)))

(defmethod trivial-gray-streams:stream-listen ((s silent-test-stream))
  (< (test-index s) (test-ready s)))

(defmethod trivial-gray-streams:stream-read-byte ((s silent-test-stream))
  (if (< (test-index s) (test-ready s))
      (call-next-method)
      (error "READ-BYTE would block")))

(deftest text-stream-read-char-no-hang
  (let* ((binary (make-instance 'silent-test-stream
                                :input (coerce (encode "a€b" :encoding :utf-8)
                                               '(vector (unsigned-byte 8)))))
         (s (make-text-stream binary :encoding :utf-8)))
    (ok (null (listen s)) "nothing to read")
    (ok (null (read-char-no-hang s)) "NIL, no read on BINARY")
    (setf (test-ready binary) 4)
    (ok (listen s))
    (ok (eql #\a (read-char-no-hang s)))
    (ok (eql (code-char #x20AC) (read-char-no-hang s)))
    (ok (null (read-char-no-hang s)))
    (unread-char (code-char #x20AC) s)
    (ok (eql (code-char #x20AC) (read-char-no-hang s)) "pushback first")
    (setf (test-ready binary) 5)
    (ok (eql #\b (read-char-no-hang s)))))

(deftest text-stream-utf-8
  (let* ((text (format nil "caf~C ~C ~C~%" (code-char #xE9) (code-char #x20AC)
                       (code-char #x1F600)))
         (octets (coerce (encode text :encoding :utf-8) 'list))
         (in (make-text-stream (apply #'octet-stream octets) :encoding :utf-8))
         (binary (octet-stream))
         (out (make-text-stream binary :encoding :utf-8 :line-end :lf)))
    (ok (string= (subseq text 0 (1- (length text))) (read-line in)))
    (write-string text out)
    (finish-output out)
    (ok (equal octets (written binary))))
  ;; A malformed sequence is a transcode error; the stream stays usable.
  (let ((s (make-text-stream (octet-stream 97 #xFF 98) :encoding :utf-8)))
    (ok (eql #\a (read-char s)))
    (ok (signals (read-char s) 'encoding-transcode-error)))
  ;; Input that ends inside a character.
  (let ((s (make-text-stream (octet-stream 97 #xE2 #x82) :encoding :utf-8)))
    (ok (eql #\a (read-char s)))
    (ok (signals (read-char s) 'encoding-transcode-error))))

(deftest text-stream-crlf-line-end
  ;; :LINE-END :CRLF writes #\Newline as CR LF and reads CR LF as one
  ;; #\Newline. A lone CR stays #\Return; a lone LF is #\Newline.
  (let* ((binary (octet-stream))
         (s (make-text-stream binary :encoding :iso-8859-1 :line-end :crlf)))
    (write-line "EHLO x" s)
    (finish-output s)
    (ok (equal (append (ascii-octets "EHLO x") '(13 10)) (written binary))))
  (let ((s (make-text-stream (apply #'octet-stream
                                    (append (ascii-octets "a") '(13 10)
                                            (ascii-octets "b") '(13) (ascii-octets "c") '(10)
                                            (ascii-octets "d")))
                             :encoding :iso-8859-1 :line-end :crlf)))
    (ok (string= "a" (read-line s)))
    (ok (string= (format nil "b~Cc" #\Return) (read-line s)))
    (multiple-value-bind (line missing-newline-p) (read-line s)
      (ok (string= "d" line))
      (ok missing-newline-p)))
  ;; :LF (the default) passes both octets through as they are.
  (stack-locale:with-locale-parameters (:encoding :utf-8 :line-end :lf)
    (let ((s (make-text-stream (octet-stream 97 13 10) :encoding :iso-8859-1)))
      (ok (string= (format nil "a~C" #\Return) (read-line s)))))
  (ok (signals (make-text-stream (octet-stream) :line-end :cr-lf-typo) 'error)))

(deftest text-stream-transcode-error-is-a-stream-error
  ;; #99: a reader that handles stream errors sees ill-formed input too.
  (flet ((caught (stream function)
           (handler-case (progn (funcall function stream) nil)
             (stream-error (e)
               (and (typep e 'encoding-transcode-error)
                    (eq stream (stream-error-stream e))
                    (text-stream-encoding stream)
                    (encoding-transcode-error-encoding e))))))
    (ok (eq :utf-8 (caught (make-text-stream (octet-stream #xff #xfe #x41 #x0a) :encoding :utf-8)
                           #'read-line)))
    (ok (eq :shift-jis (caught (make-text-stream (octet-stream #x81) :encoding :shift_jis)
                               #'read-char)))
    (ok (eq :ascii (caught (make-text-stream (octet-stream) :encoding :ascii)
                           (lambda (s) (write-char (code-char #xe9) s)))))))

(deftest text-stream-close-passes-through
  (let* ((binary (octet-stream))
         (s (make-text-stream binary :encoding :iso-8859-1)))
    (write-string "QUIT" s)
    (close s)
    (ok (not (open-stream-p s)))
    (ok (equal (ascii-octets "QUIT") (written binary)) "close finishes pending output")
    (ok (equal '(:abort nil) (test-closed binary))))
  (let* ((binary (octet-stream))
         (s (make-text-stream binary :encoding :iso-8859-1)))
    (close s :abort t)
    (ok (equal '(:abort t) (test-closed binary)))))
