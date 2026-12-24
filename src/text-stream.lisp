(in-package #:encoding-protocol)

;;; Issue #54: a character stream over a binary stream in a text encoding.
;;; Contract in .team-solve/task.md, tests in tests/text-stream-test.lisp.

;;; Encodings: single-octet charsets through tables built once from Babel's
;;; answers, and :UTF-8 through the incremental decoder and ENCODE-UTF-8.
;;; Invariants: the read position is an octet position of BINARY (the only
;;; read-ahead is the PUSHBACK octet queue), and every write call hands its
;;; octets to BINARY before it returns. Exceptions on +UTF-16-STRINGS+ hosts:
;;; one low surrogate waiting to be read, one high surrogate waiting to be
;;; written.

;;; Single-octet tables

(defvar *text-stream-tables* '()
  "Alist: encoding → (DECODE . ENCODE). DECODE is a simple-vector of 256
   characters or NIL (octet does not decode), ENCODE an EQL hash table code →
   octet. Entries are never mutated after they are published; the list is
   replaced, not changed, so a lost race only builds a table twice.")

(defun %octet-char (octet encoding)
  "The character OCTET decodes to in ENCODING, or NIL when it does not decode:
   Babel refuses it, or maps it to U+FFFD (an undefined slot in some tables)."
  (let ((string (handler-case
                    (%babel-octets-to-string
                     (make-array 1 :element-type '(unsigned-byte 8) :initial-element octet)
                     encoding)
                  (encoding-transcode-error () nil))))
    (and string
         (= 1 (length string))
         (/= #xFFFD (char-code (char string 0)))
         (char string 0))))

(defun %build-single-octet-tables (encoding)
  "(DECODE . ENCODE) for the single-octet ENCODING, from Babel's own answers.
   A character maps to the octet Babel encodes it to when that octet decodes
   back to it, else to the first octet that decodes to it: the stream stays
   octet-exact where Babel's encoder and decoder disagree."
  (let ((decode (make-array 256 :initial-element nil))
        (encode (make-hash-table)))
    (dotimes (i 256)
      (setf (svref decode i) (%octet-char i encoding)))
    (dotimes (i 256)
      (let ((char (svref decode i)))
        (when (and char (not (gethash (char-code char) encode)))
          (let* ((octets (handler-case (%babel-string-to-octets (string char) encoding)
                           (encoding-transcode-error () nil)))
                 (j (and octets (= 1 (length octets)) (aref octets 0))))
            (setf (gethash (char-code char) encode)
                  (if (and j (eql char (svref decode j))) j i))))))
    (cons decode encode)))

(defun %single-octet-tables (encoding)
  (let ((entry (assoc encoding *text-stream-tables*)))
    (if entry
        (cdr entry)
        (let ((tables (%build-single-octet-tables encoding)))
          (setf *text-stream-tables* (acons encoding tables *text-stream-tables*))
          tables))))

(defun %single-octet-encoding-p (encoding)
  "True when the Babel ENCODING takes one 8-bit unit per character."
  (let ((e (babel-encodings:get-character-encoding encoding)))
    (and (= 1 (babel-encodings:enc-max-units-per-char e))
         (= 8 (babel-encodings:enc-code-unit-size e)))))

(defun %text-stream-encoding (encoding)
  "The canonical keyword of ENCODING when a text stream can use it."
  (let ((name (normalize-encoding encoding)))
    ;; Before %TEXT-ENCODING: it would call :BASE64 an unknown charset.
    (unless (eq :text (%encoding-family name))
      (error 'encoding-error
             :message (format nil "~S is a transfer encoding; a text stream needs a character set"
                              name)))
    (let ((name (%text-encoding name)))
      (unless (or (eq name :utf-8) (%single-octet-encoding-p name))
        (error 'encoding-error
               :message (format nil "text streams support single-octet charsets and :UTF-8, not ~S"
                                name)))
      name)))

;;; The stream

(defclass text-stream (trivial-gray-streams:fundamental-character-stream)
  ((underlying :initarg :underlying :reader text-stream-underlying
               :documentation "The binary stream of (UNSIGNED-BYTE 8).")
   (encoding :initarg :encoding :reader text-stream-encoding
             :documentation "The canonical encoding keyword.")
   (crlf-p :initarg :crlf-p :initform nil)
   (decode :initarg :decode :initform nil)   ; single-octet: octet → character | NIL
   (encode :initarg :encode :initform nil)   ; single-octet: code → octet
   (decoder :initarg :decoder :initform nil) ; :UTF-8: a UTF-8-DECODER
   (pushback :initform (make-array 8 :element-type '(unsigned-byte 8)
                                     :adjustable t :fill-pointer 0)) ; LIFO, read first
   (last :initform (make-array 4 :element-type '(unsigned-byte 8)
                                 :adjustable t :fill-pointer 0)) ; octets of the last character read
   (low :initform nil)       ; +UTF-16-STRINGS+: low surrogate still to read
   (high :initform nil)      ; +UTF-16-STRINGS+: high surrogate still to write
   (scratch :initform (make-array 64 :element-type '(unsigned-byte 8)
                                     :adjustable t :fill-pointer 0)) ; one write call's octets
   (column :initform 0))
  (:documentation "A character stream over a binary stream (see MAKE-TEXT-STREAM).
   Bivalent: READ-BYTE, WRITE-BYTE and octet WRITE-SEQUENCE work beside the
   character operations and keep their order."))

(defclass %text-input-stream (text-stream trivial-gray-streams:fundamental-character-input-stream) ())
(defclass %text-output-stream (text-stream trivial-gray-streams:fundamental-character-output-stream) ())
(defclass %text-io-stream (%text-input-stream %text-output-stream) ())

(defun make-text-stream (binary &key (encoding :utf-8) (line-end :lf))
  "A TEXT-STREAM reading and writing characters in ENCODING over BINARY, a
   stream of (UNSIGNED-BYTE 8). It is an input stream, an output stream or
   both, as BINARY is.

   ENCODING: any name NORMALIZE-ENCODING takes, naming :UTF-8 or a
   single-octet charset (ASCII, ISO-8859-x, cp125x, KOI8-x, cp437, cp866,
   mac-roman, TIS-620, …). An unknown name signals ENCODING-UNKNOWN-ENCODING;
   a transfer encoding or another multibyte charset an ENCODING-ERROR.

   LINE-END: :LF (no translation) or :CRLF (#\\Newline is written as CR LF;
   CR LF and a lone LF read as #\\Newline, a lone CR as #\\Return).

   Octets that do not decode, input ending inside a character, and a
   character ENCODING cannot hold signal ENCODING-TRANSCODE-ERROR, with
   restarts USE-VALUE (a character to read, or a string to write, in its
   place) and CONTINUE (skip it). A write error comes from the write call,
   before any of its octets reach BINARY; on hosts whose strings hold
   UTF-16, a lone high surrogate is reported at the latest by FINISH-OUTPUT.

   READ-CHAR takes exactly the octets of one character; READ-BYTE then gets
   the next octet. After UNREAD-CHAR, READ-BYTE returns the first octet of
   the unread character. READ-CHAR-NO-HANG may block: a binary stream has no
   portable non-blocking read. FINISH-OUTPUT and FORCE-OUTPUT reach BINARY;
   CLOSE closes BINARY with the same :ABORT."
  (check-type binary stream)
  (check-type line-end (member :lf :crlf))
  (let ((name (%text-stream-encoding encoding))
        (in (input-stream-p binary))
        (out (output-stream-p binary)))
    (unless (or in out)
      (error "~S is neither an input nor an output stream." binary))
    (apply #'make-instance
           (cond ((and in out) '%text-io-stream)
                 (in '%text-input-stream)
                 (t '%text-output-stream))
           :underlying binary :encoding name :crlf-p (eq line-end :crlf)
           (if (eq name :utf-8)
               (list :decoder (make-utf-8-decoder))
               (destructuring-bind (decode . encode) (%single-octet-tables name)
                 (list :decode decode :encode encode))))))

(defmethod stream-element-type ((s text-stream))
  'character)

;;; Input

(defun %ts-octet (s)
  "The next octet (pushback first, then BINARY), or :EOF."
  (let ((pushback (slot-value s 'pushback)))
    (if (plusp (fill-pointer pushback))
        (vector-pop pushback)
        (read-byte (text-stream-underlying s) nil :eof))))

(defun %ts-unread-octets (s octets)
  "Put OCTETS (in reading order) back in front of the input."
  (let ((pushback (slot-value s 'pushback)))
    (loop for i from (1- (length octets)) downto 0
          do (vector-push-extend (aref octets i) pushback))))

(defun %ts-read-error (s octets problem)
  "Signal ENCODING-TRANSCODE-ERROR for OCTETS, already consumed. Restarts:
   USE-VALUE (a character to return in their place) and CONTINUE (skip them
   and read the next character). → what STREAM-READ-CHAR returns."
  (let ((encoding (text-stream-encoding s)))
    (restart-case
        (error 'encoding-transcode-error
               :encoding encoding
               :message (format nil "~A: ~{~2,'0X~^ ~}" problem (coerce octets 'list)))
      (use-value (char)
        :report "Return a character in place of these octets."
        :interactive (lambda ()
                       (format *query-io* "Character: ")
                       (force-output *query-io*)
                       (list (read-char *query-io*)))
        (check-type char character)
        char)
      (continue ()
        :report "Skip these octets and read the next character."
        (trivial-gray-streams:stream-read-char s)))))

(defun %ts-read-code (s)
  "The code point of the next character, :EOF, or a character a restart of
   %TS-READ-ERROR returned. Records the octets taken in LAST."
  (with-slots (decode decoder last pushback) s
    (setf (fill-pointer last) 0)
    (if decode
        (let ((octet (%ts-octet s)))
          (if (eq octet :eof)
              :eof
              (let ((char (svref decode octet)))
                (vector-push-extend octet last)
                (if char
                    (char-code char)
                    (%ts-read-error s last "octet does not decode")))))
        (loop
          (let ((octet (%ts-octet s)))
            (when (eq octet :eof)
              (return (if (plusp (utf-8-decoder-pending decoder))
                          (progn (utf-8-decoder-reset decoder)
                            (%ts-read-error s last "input ends inside a UTF-8 character"))
                          :eof)))
            (let ((pending (utf-8-decoder-pending decoder)))
              (multiple-value-bind (code reprocess) (utf-8-decoder-byte decoder octet)
                (cond (reprocess
                       ;; OCTET ended the bad subpart without belonging to it.
                       (vector-push-extend octet pushback)
                       (return (%ts-read-error s last "ill-formed UTF-8")))
                      (t
                       (vector-push-extend octet last)
                       (cond ((null code))
                             ;; #xFFFD from a lone octet is the error mark; a
                             ;; real U+FFFD (EF BF BD) completes with PENDING 2.
                             ((and (= code #xFFFD) (zerop pending))
                              (return (%ts-read-error s last "ill-formed UTF-8")))
                             (t (return code))))))))))))

(defun %ts-linefeed-octet-p (s octet)
  (let ((decode (slot-value s 'decode)))
    (if decode
        (eql #\Newline (svref decode octet))
        (= octet 10))))

(defun %ts-after-cr (s)
  "Under :CRLF, after a CR: #\\Newline when an LF follows, else #\\Return
   with the octet looked at left unread."
  (let ((octet (%ts-octet s)))
    (cond ((eq octet :eof) #\Return)
          ((%ts-linefeed-octet-p s octet)
           (vector-push-extend octet (slot-value s 'last))
           #\Newline)
          (t (vector-push-extend octet (slot-value s 'pushback))
             #\Return))))

(defmethod trivial-gray-streams:stream-read-char ((s %text-input-stream))
  (with-slots (low crlf-p) s
    (if low
        (prog1 low (setf low nil))
        (let ((code (%ts-read-code s)))
          (cond ((or (characterp code) (eq code :eof)) code)
                ((and crlf-p (= code 13)) (%ts-after-cr s))
                ((and +utf-16-strings+ (>= code #x10000))
                 (let ((units '()))
                   (%with-code-point-units (unit code) (push unit units))
                   (setf low (code-char (first units)))
                   (code-char (second units))))
                (t (code-char code)))))))

(defmethod trivial-gray-streams:stream-unread-char ((s %text-input-stream) char)
  "Puts back the octets of the last character read, so READ-BYTE then returns
   its first octet. On +UTF-16-STRINGS+ hosts unreading the low half of a
   pair keeps it pending; unreading the high half puts back all its octets."
  (with-slots (low last) s
    (if (and +utf-16-strings+ (null low) (%low-surrogate-p (char-code char))
             (= 4 (fill-pointer last)))
        (setf low char)
        (progn (%ts-unread-octets s last)
          (setf (fill-pointer last) 0
                low nil)))
    nil))

(defmethod trivial-gray-streams:stream-read-byte ((s %text-input-stream))
  (with-slots (low last) s
    (when low
      (error 'encoding-transcode-error
             :encoding (text-stream-encoding s)
             :message "READ-BYTE between the two halves of a surrogate pair"))
    (setf (fill-pointer last) 0)
    (%ts-octet s)))

(defmethod trivial-gray-streams:stream-listen ((s %text-input-stream))
  (with-slots (low pushback) s
    (or (and low t)
        (plusp (fill-pointer pushback))
        (listen (text-stream-underlying s)))))

(defmethod trivial-gray-streams:stream-clear-input ((s %text-input-stream))
  (with-slots (low last pushback decoder) s
    (setf low nil
          (fill-pointer last) 0
          (fill-pointer pushback) 0)
    (when decoder (utf-8-decoder-reset decoder))
    (clear-input (text-stream-underlying s))
    nil))

(defmethod trivial-gray-streams:stream-read-sequence
    ((s %text-input-stream) sequence start end &key)
  "Octets into an (UNSIGNED-BYTE 8) vector, characters into anything else."
  (let ((end (or end (length sequence)))
        (octets-p (typep sequence '(vector (unsigned-byte 8)))))
    (do ((i start (1+ i)))
        ((>= i end) i)
      (let ((item (if octets-p
                      (trivial-gray-streams:stream-read-byte s)
                      (trivial-gray-streams:stream-read-char s))))
        (when (eq item :eof)
          (return i))
        (setf (elt sequence i) item)))))

;;; Output

(defun %ts-write-error (s code)
  "Signal ENCODING-TRANSCODE-ERROR for the code point CODE. Restarts:
   USE-VALUE (a string to encode in its place) and CONTINUE (drop it)."
  (let ((encoding (text-stream-encoding s))
        (char (and (< code char-code-limit) (code-char code))))
    (restart-case
        (error 'encoding-transcode-error
               :encoding encoding
               :message (format nil "cannot encode ~@['~C' ~](U+~4,'0X) in ~S"
                                char code encoding))
      (use-value (string)
        :report "Encode another string in its place."
        :interactive (lambda ()
                       (format *query-io* "String: ")
                       (force-output *query-io*)
                       (list (read-line *query-io*)))
        (loop for c across (string string) do (%ts-encode-char s c)))
      (continue ()
        :report "Drop this character."
        nil))))

(defun %ts-encode-code (s code)
  "Append the octets of the code point CODE to SCRATCH."
  (with-slots (encode scratch) s
    (cond (encode
           (let ((octet (gethash code encode)))
             (if octet
                 (vector-push-extend octet scratch)
                 (%ts-write-error s code))))
          ((< code #x80) (vector-push-extend code scratch))
          ;; ENCODE-UTF-8 would turn a lone surrogate into U+FFFD.
          ((<= #xD800 code #xDFFF) (%ts-write-error s code))
          (t (loop for octet across (encode-utf-8 (code-point-string code))
                   do (vector-push-extend octet scratch))))))

(defun %ts-encode-char (s char)
  "Append the octets of CHAR to SCRATCH (line ends, surrogate pairs)."
  (with-slots (high crlf-p column) s
    (let ((code (char-code char)))
      (cond ((and +utf-16-strings+ high)
             (let ((h high))
               (setf high nil)
               (if (%low-surrogate-p code)
                   (%ts-encode-code s (%combine-surrogates h code))
                   (progn (%ts-write-error s h)
                     (%ts-encode-char s char)))))
            ((and +utf-16-strings+ (%high-surrogate-p code))
             (setf high code))
            ((and crlf-p (char= char #\Newline))
             (%ts-encode-code s 13)
             (%ts-encode-code s 10))
            (t (%ts-encode-code s code)))
      (if (char= char #\Newline)
          (setf column 0)
          (when column (incf column))))))

(defun %ts-begin (s)
  (setf (fill-pointer (slot-value s 'scratch)) 0))

(defun %ts-emit (s)
  "Hand SCRATCH to BINARY."
  (let ((scratch (slot-value s 'scratch))
        (binary (text-stream-underlying s)))
    (unwind-protect
         (loop for octet across scratch do (write-byte octet binary))
      (setf (fill-pointer scratch) 0))))

(defun %ts-check-high (s)
  "Report a high surrogate still waiting for its low half, then write what a
   USE-VALUE restart put in its place."
  (with-slots (high) s
    (when high
      (let ((h high))
        (setf high nil)
        (%ts-begin s)
        (%ts-write-error s h)
        (%ts-emit s)))))

(defmethod trivial-gray-streams:stream-write-char ((s %text-output-stream) char)
  (%ts-begin s)
  (%ts-encode-char s char)
  (%ts-emit s)
  char)

(defmethod trivial-gray-streams:stream-write-string
    ((s %text-output-stream) string &optional (start 0) end)
  (%ts-begin s)
  (loop for i from start below (or end (length string))
        do (%ts-encode-char s (char string i)))
  (%ts-emit s)
  string)

(defmethod trivial-gray-streams:stream-write-byte ((s %text-output-stream) byte)
  (%ts-check-high s)
  (setf (slot-value s 'column) nil)
  (write-byte byte (text-stream-underlying s))
  byte)

(defmethod trivial-gray-streams:stream-write-sequence
    ((s %text-output-stream) sequence start end &key)
  "A string as characters; other sequences element by element: characters
   encoded, integers written as octets."
  (let ((end (or end (length sequence))))
    (if (stringp sequence)
        (trivial-gray-streams:stream-write-string s sequence start end)
        (do ((i start (1+ i)))
            ((>= i end))
          (let ((item (elt sequence i)))
            (if (characterp item)
                (trivial-gray-streams:stream-write-char s item)
                (trivial-gray-streams:stream-write-byte s item))))))
  sequence)

(defmethod trivial-gray-streams:stream-line-column ((s %text-output-stream))
  (slot-value s 'column))

(defmethod trivial-gray-streams:stream-finish-output ((s %text-output-stream))
  (%ts-check-high s)
  (finish-output (text-stream-underlying s)))

(defmethod trivial-gray-streams:stream-force-output ((s %text-output-stream))
  (%ts-check-high s)
  (force-output (text-stream-underlying s)))

(defmethod trivial-gray-streams:stream-clear-output ((s %text-output-stream))
  (setf (slot-value s 'high) nil)
  (clear-output (text-stream-underlying s)))

(defmethod close ((s text-stream) &key abort)
  "Unless ABORT, report a pending high surrogate and finish BINARY's output;
   then close BINARY with the same ABORT. A second CLOSE does nothing."
  (when (open-stream-p s)
    (let ((binary (text-stream-underlying s)))
      (unwind-protect
           (unless abort
             (when (output-stream-p s)
               (%ts-check-high s)
               (finish-output binary)))
        (close binary :abort abort)
        (call-next-method)))
    t))
