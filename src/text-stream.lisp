(in-package #:encoding-protocol)

;;; Issue #54: a character stream over a binary stream in a text encoding.
;;; Contract in .team-solve/task.md, tests in tests/text-stream-test.lisp.

;;; Encodings: single-octet charsets through tables built once from Babel's
;;; answers, :UTF-8 through the incremental decoder and ENCODE-UTF-8, the
;;; multi-octet charsets of *TEXT-STREAM-CHARSETS* through the charset's own
;;; Babel decoder and encoder (one character at a time, octet by octet;
;;; issue #91), and UTF-16LE/BE / UTF-32LE/BE through code-unit readers here
;;; (Babel's replacement mode loses octets after a lone surrogate, #53).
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
  (multiple-value-bind (unit-size units) (%babel-encoding-shape encoding)
    (and (= 1 units) (= 8 unit-size))))

(defparameter *text-stream-charsets*
  '(:shift-jis :cp932 :euc-jp :gbk :gb2312 :gb18030 :big5 :euc-kr :cp949)
  "Canonical names of the multi-octet charsets a text stream reads and writes
   through the charset's own Babel decoder and encoder. Stateful ISO-2022-JP
   is not one of them.")

(defun %text-stream-encoding (encoding)
  "The canonical keyword of ENCODING and a fresh codec for one text stream
   (see %MAKE-TEXT-STREAM-CODEC) when a text stream can use it."
  (let ((name (normalize-encoding encoding)))
    ;; Before %TEXT-ENCODING: it would call :BASE64 an unknown charset.
    (unless (eq :text (%encoding-family name))
      (error 'encoding-error
             :message (format nil "~S is a transfer encoding; a text stream needs a character set"
                              name)))
    (let* ((name (%text-encoding name))
           (codec (%make-text-stream-codec name)))
      (unless codec
        (error 'encoding-error
               :message (format nil "text streams support single-octet charsets, :UTF-8, ~
                                     :UTF-16(LE/BE), :UTF-32(LE/BE) and ~{~S~^ ~}, not ~S"
                                *text-stream-charsets* name)))
      (values name codec))))

(defstruct (%ts-codec (:constructor nil) (:copier nil) (:predicate nil))
  "How one text stream reads and writes its family of encodings: see
   %CODEC-READ-CODE and %CODEC-PUT. One per stream: it may hold state.")

(defstruct (%single-octet-codec (:include %ts-codec) (:conc-name %soc-) (:copier nil)
                                (:constructor %make-single-octet-codec (decode encode)))
  "A single-octet charset, through tables built from Babel's answers."
  (decode nil :type simple-vector :read-only t) ; octet → character | NIL
  (encode nil :type hash-table :read-only t))   ; code → octet

(defstruct (%utf-8-codec (:include %ts-codec) (:conc-name %u8c-) (:copier nil)
                         (:constructor %make-utf-8-codec ()))
  "UTF-8, through the incremental decoder and ENCODE-UTF-8."
  (decoder (make-utf-8-decoder) :read-only t))

(defstruct (%unit-codec (:include %ts-codec) (:constructor nil) (:copier nil) (:predicate nil))
  "A family read one unit at a time by %CODEC-STEP, its octets in the
   stream's UNIT.")

(defstruct (%charset-codec (:include %unit-codec) (:conc-name %cc-) (:copier nil)
                           (:constructor %make-charset-codec (counter decoder encoder max)))
  "The Babel functions of one multi-octet charset, and buffers for one character."
  (counter nil :type function :read-only t) ; code-point counter: whole / cut / ill-formed
  (decoder nil :type function :read-only t)
  (encoder nil :type function :read-only t)
  (max 1 :type (integer 1 8) :read-only t) ; octets of the longest character; UNIT holds 8
  (chars (make-string 2) :read-only t)     ; one character, or a pair on +UTF-16-STRINGS+
  (out (make-array 16 :element-type '(unsigned-byte 8)) :read-only t))

(defstruct (%unicode-codec (:include %unit-codec) (:conc-name %uc-) (:constructor nil)
                           (:copier nil) (:predicate nil))
  "UTF-16 or UTF-32 through code-unit readers here (Babel's replacement mode
   loses octets after a lone surrogate, #53)."
  (size 2 :type (member 2 4) :read-only t) ; octets per code unit
  (big-endian nil)                       ; read byte order
  (write-big-endian nil :read-only t)    ; write byte order
  (bom-read nil)                         ; BOM form: the first character read looks for a BOM
  (bom-write nil))                       ; BOM form: octets to write before the first character

(defstruct (%utf-16-codec (:include %unicode-codec (size 2)) (:copier nil)
                          (:constructor %make-utf-16-codec
                                        (big-endian write-big-endian &optional bom-read bom-write))))

(defstruct (%utf-32-codec (:include %unicode-codec (size 4)) (:copier nil)
                          (:constructor %make-utf-32-codec
                                        (big-endian write-big-endian &optional bom-read bom-write))))

(defun %text-stream-codec (name)
  "The %CHARSET-CODEC of the loaded charset NAME. The functions are looked up
   once: later LOAD-CHARSETS calls copy Babel's tables, not the functions."
  (multiple-value-call #'%make-charset-codec (%babel-coders (%babel-name name))))

(defun %make-text-stream-codec (name)
  "A fresh codec for one text stream in the canonical, loaded encoding NAME;
   NIL when a text stream cannot use it."
  (case name
    (:utf-8 (%make-utf-8-codec))
    ;; BOM forms (#94): read order from a BOM, big-endian without one (as
    ;; DECODE); written little-endian after FF FE (as ENCODE).
    (:utf-16 (%make-utf-16-codec t nil t '(#xff #xfe)))
    (:utf-16le (%make-utf-16-codec nil nil))
    (:utf-16be (%make-utf-16-codec t t))
    (:utf-32 (%make-utf-32-codec t nil t '(#xff #xfe 0 0)))
    (:utf-32le (%make-utf-32-codec nil nil))
    (:utf-32be (%make-utf-32-codec t t))
    (t (cond ((member name *text-stream-charsets*) (%text-stream-codec name))
             ((%single-octet-encoding-p name)
              (destructuring-bind (decode . encode) (%single-octet-tables name)
                (%make-single-octet-codec decode encode)))))))

(defgeneric %codec-read-code (codec s)
  (:documentation "The code point of the next character of the text stream S,
   :EOF, or a character a restart of %TS-READ-ERROR returned. LAST is empty
   on entry; the octets taken go there."))

(defgeneric %codec-step (codec s)
  (:documentation "The next unit of S: (values :CHAR code), :BAD, :CUT (input
   ends inside a character) or :EOF, its octets in UNIT [0, UNIT-END);
   octets read past it are back in PUSHBACK. Never signals."))

(defgeneric %codec-after-cr (codec s)
  (:documentation "Under :CRLF, after a CR: #\\Newline when an LF follows, else
   #\\Return with what was looked at left unread. Never signals: ill-formed
   or cut octets after the CR are reported by the next READ-CHAR."))

(defgeneric %codec-reset (codec)
  (:documentation "Forget a character partly read (CLEAR-INPUT).")
  (:method ((codec %ts-codec)) nil)
  (:method ((codec %utf-8-codec)) (utf-8-decoder-reset (%u8c-decoder codec))))

(defgeneric %codec-put (codec s code)
  (:documentation "Append the octets of the code point CODE to the SCRATCH of S;
   one the encoding cannot hold goes to %TS-WRITE-ERROR."))

(defgeneric %codec-take-preamble (codec)
  (:documentation "Octets to write before the first character, once: the BOM
   of a BOM form.")
  (:method ((codec %ts-codec)) nil)
  (:method ((codec %unicode-codec)) (shiftf (%uc-bom-write codec) nil)))

;;; The stream

(defclass text-stream (trivial-gray-streams:fundamental-character-stream)
  ((underlying :initarg :underlying :reader text-stream-underlying
               :documentation "The binary stream of (UNSIGNED-BYTE 8).")
   (encoding :initarg :encoding :reader text-stream-encoding
             :documentation "The canonical encoding keyword.")
   (codec :initarg :codec)   ; a %TS-CODEC: how the encoding's family reads and writes
   (crlf-p :initarg :crlf-p :initform nil)
   (unit :initform (make-array 8 :element-type '(unsigned-byte 8))) ; 8: %PYTHON-CJK-NEED
   (unit-end :initform 0)    ; UNIT [0, UNIT-END): octets of the unit %CODEC-STEP read
   (pushback :initform (make-array 8 :element-type '(unsigned-byte 8)
                                     :adjustable t :fill-pointer 0)) ; LIFO, read first
   (last :initform (make-array 4 :element-type '(unsigned-byte 8)
                                 :adjustable t :fill-pointer 0)) ; octets of the last character read
   (low :initform nil)       ; +UTF-16-STRINGS+: low surrogate still to read
   (pair :initform nil)      ; +UTF-16-STRINGS+: LAST is a code point read as two halves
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

   ENCODING: any name NORMALIZE-ENCODING takes, naming :UTF-8, :UTF-16LE,
   :UTF-16BE, :UTF-32LE, :UTF-32BE, the BOM forms :UTF-16 and :UTF-32, a
   single-octet charset (ASCII, ISO-8859-x, cp125x, KOI8-x, cp437, cp866,
   mac-roman, TIS-620, …) or one of the multi-octet charsets Shift_JIS,
   CP932, EUC-JP, GBK, GB2312, GB18030, Big5, EUC-KR, CP949 (their charset
   systems load as for DECODE). TEXT-STREAM-ENCODING returns the canonical
   keyword. An unknown name signals ENCODING-UNKNOWN-ENCODING; a transfer
   encoding, stateful ISO-2022-JP or another multibyte encoding an
   ENCODING-ERROR.

   BOM forms, as DECODE and ENCODE: the first character read takes a byte
   order mark there and reads in its order, big-endian without one. The
   first character written comes after the BOM FF FE (FF FE 00 00), in
   little-endian. Octets READ-BYTE or WRITE-BYTE pass before it do not
   count; READ-BYTE and UNREAD-CHAR never return the BOM's octets.

   LINE-END: :LF (no translation) or :CRLF (#\\Newline is written as CR LF,
   both encoded in ENCODING; CR LF and a lone LF read as #\\Newline, a lone
   CR as #\\Return).

   Characters read are those DECODE gives for the same octets. Octets that
   do not decode, input ending inside a character, and a character ENCODING
   cannot hold signal ENCODING-TRANSCODE-ERROR, with restarts USE-VALUE (a
   character to read, or a string to write, in its place) and CONTINUE
   (skip it). Ill-formed input gives one error per U+FFFD that Python's
   errors=\"replace\" gives; octets that end a bad unit without belonging to
   it are read again. A write error comes from the write call, before any
   of its octets reach BINARY; on hosts whose strings hold UTF-16, a lone
   high surrogate is reported at the latest by FINISH-OUTPUT.

   READ-CHAR takes exactly the octets of one character; READ-BYTE then gets
   the next octet. After UNREAD-CHAR, READ-BYTE returns the first octet of
   the unread character. An ill-formed multi-octet unit may be reported only
   once the octet after it (or end of input) has arrived; that octet is
   read again. LISTEN and READ-CHAR-NO-HANG ask BINARY's LISTEN: with
   nothing there READ-CHAR-NO-HANG returns NIL without reading; a character
   whose octets have only partly arrived may still wait for the rest.
   FINISH-OUTPUT and FORCE-OUTPUT reach BINARY; CLOSE closes BINARY with the
   same :ABORT."
  (check-type binary stream)
  (check-type line-end (member :lf :crlf))
  (multiple-value-bind (name codec) (%text-stream-encoding encoding)
    (let ((in (input-stream-p binary))
          (out (output-stream-p binary)))
      (unless (or in out)
        (error "~S is neither an input nor an output stream." binary))
      (make-instance (cond ((and in out) '%text-io-stream)
                           (in '%text-input-stream)
                           (t '%text-output-stream))
                     :underlying binary :encoding name :codec codec
                     :crlf-p (eq line-end :crlf)))))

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

(defun %ts-probe (codec unit n)
  "What UNIT [0, N) starts with, by the charset's own Babel decoder:
   (values :WHOLE STOP CODE), :CUT (a proper prefix of a character) or
   (values :BAD STOP), the ill-formed unit owning [0, STOP). Never signals:
   the verdict comes from the decoder's conditions, never from the value, so
   a real U+FFFD is a character."
  (multiple-value-bind (stop cut bad) (%babel-count-code-points (%cc-counter codec) unit 0 n 1)
    (cond (cut :cut)
          (bad (values :bad stop))
          (t (let* ((chars (%cc-chars codec))
                    (end (funcall (%cc-decoder codec) unit 0 stop chars 0)))
               (values :whole stop
                       (if (= end 2)
                           (%combine-surrogates (char-code (char chars 0))
                                                (char-code (char chars 1)))
                           (char-code (char chars 0)))))))))

(defun %python-cjk-need (name unit n)
  "How many octets Python's CJK decoder for NAME wants before it judges the
   unit UNIT [0, N) starts (N >= 1, UNIT[0] >= #x80): at end of input, fewer
   are one error. EUC-JP #x8F (JIS X 0212) three; GB18030 with a digit
   second four; EUC-KR #xA4 #xD4 (the KS X 1001 composition filler) eight;
   else two."
  (flet ((second-is (test)
           (and (>= n 2) (funcall test (aref unit 1)))))
    (case name
      (:euc-jp (if (= (aref unit 0) #x8f) 3 2))
      (:gb18030 (if (second-is (lambda (b) (<= #x30 b #x39))) 4 2))
      (:euc-kr (if (and (= (aref unit 0) #xa4) (second-is (lambda (b) (= b #xd4)))) 8 2))
      (t 2))))

(defmethod %codec-step ((codec %charset-codec) s)
  "One unit of a multi-octet charset, octet by octet.
   Ill-formed input splits as Python's CJK codecs split it (#93): a bad unit
   owns its first octet only and the rest is read again, unless input ends
   before the octets Python waits for (%PYTHON-CJK-NEED): then one unit owns
   them all."
  (with-slots (unit unit-end pushback) s
    (let ((name (text-stream-encoding s))
          (max (%cc-max codec))
          (n 0)
          (bad nil)) ; known bad, reading on to Python's need
      (setf unit-end 0)
      (flet ((settle (owned kind)
               (loop for i from (1- n) downto owned
                     do (vector-push-extend (aref unit i) pushback))
               (setf unit-end owned)
               kind))
        (loop
          (let ((octet (%ts-octet s)))
            (when (eq octet :eof)
              (return (cond ((zerop n) :eof)
                            (bad (settle (if (< n (%python-cjk-need name unit n)) n 1) :bad))
                            (t (settle n :cut)))))
            (setf (aref unit n) octet)
            (incf n)
            ;; Below #x80 an octet is itself in all of *TEXT-STREAM-CHARSETS*.
            (when (and (= n 1) (< octet #x80))
              (setf unit-end 1)
              (return (values :char octet)))
            (let ((need (%python-cjk-need name unit n)))
              (if bad
                  (when (>= n need)
                    (return (settle 1 :bad)))
                  (multiple-value-bind (kind stop code) (%ts-probe codec unit n)
                    ;; A cut as long as the longest character is bad.
                    (when (and (eq kind :cut) (>= n max))
                      (setf kind :bad))
                    (ecase kind
                      (:whole (return (values (settle stop :char) code)))
                      (:cut)
                      (:bad (if (>= n need)
                                (return (settle 1 :bad))
                                (setf bad t)))))))))))))

(defun %ts-unit-octets (s count)
  "Read COUNT more octets into UNIT at UNIT-END. NIL when input ends first."
  (with-slots (unit unit-end) s
    (loop repeat count
          do (let ((octet (%ts-octet s)))
               (when (eq octet :eof)
                 (return-from %ts-unit-octets nil))
               (setf (aref unit unit-end) octet)
               (incf unit-end)))
    t))

(defun %ts-code-unit (octets start size big-endian)
  "The SIZE-octet code unit at OCTETS [START, START + SIZE), in that byte order."
  (let ((code 0))
    (dotimes (i size code)
      (let ((octet (aref octets (+ start i))))
        (setf code (if big-endian
                       (logior (ash code 8) octet)
                       (logior code (ash octet (* 8 i)))))))))

(defmethod %codec-step ((codec %utf-16-codec) s)
  "One UTF-16 unit. A lone low surrogate owns its two octets; a high
   surrogate followed by anything but a low one owns its two, and the next
   unit is read again."
  (%ts-read-bom codec s)
  (with-slots (unit unit-end pushback) s
    (let ((big (%uc-big-endian codec)))
      (setf unit-end 0)
      (cond ((%ts-unit-octets s 2)
             (let ((u1 (%ts-code-unit unit 0 2 big)))
               (cond ((%low-surrogate-p u1) :bad)
                     ((not (%high-surrogate-p u1)) (values :char u1))
                     ((not (%ts-unit-octets s 2)) :cut)
                     (t (let ((u2 (%ts-code-unit unit 2 2 big)))
                          (if (%low-surrogate-p u2)
                              (values :char (%combine-surrogates u1 u2))
                              (progn (vector-push-extend (aref unit 3) pushback)
                                (vector-push-extend (aref unit 2) pushback)
                                (setf unit-end 2)
                                :bad)))))))
            ((zerop unit-end) :eof)
            (t :cut)))))

(defmethod %codec-step ((codec %utf-32-codec) s)
  "One UTF-32 unit. A surrogate or a value past U+10FFFF owns its four octets."
  (%ts-read-bom codec s)
  (with-slots (unit unit-end) s
    (setf unit-end 0)
    (cond ((%ts-unit-octets s 4)
           (let ((code (%ts-code-unit unit 0 4 (%uc-big-endian codec))))
             (if (or (<= #xd800 code #xdfff) (> code #x10ffff))
                 :bad
                 (values :char code))))
          ((zerop unit-end) :eof)
          (t :cut))))

(defun %ts-read-bom (codec s)
  "BOM forms, before the first character: take a byte order mark and read in
   its order; without one read big-endian and leave the octets, as DECODE."
  (when (%uc-bom-read codec)
    (setf (%uc-bom-read codec) nil)
    (let* ((size (%uc-size codec))
           (octets (make-array size :element-type '(unsigned-byte 8) :fill-pointer 0)))
      (loop repeat size
            for octet = (%ts-octet s)
            until (eq octet :eof)
            do (vector-push octet octets))
      (flet ((mark-p (big-endian)
               (and (= size (fill-pointer octets))
                    (= #xfeff (%ts-code-unit octets 0 size big-endian)))))
        (cond ((mark-p nil) (setf (%uc-big-endian codec) nil))
              ((mark-p t) (setf (%uc-big-endian codec) t))
              (t (%ts-unread-octets s octets)))))))

(defun %ts-keep-unit (s)
  "Append the octets of the unit %TS-STEP read to LAST."
  (with-slots (unit unit-end last) s
    (dotimes (i unit-end)
      (vector-push-extend (aref unit i) last))))

(defun %ts-unread-unit (s)
  "Put the octets of the unit %TS-STEP read back in front of the input."
  (with-slots (unit unit-end pushback) s
    (loop for i from (1- unit-end) downto 0
          do (vector-push-extend (aref unit i) pushback))
    (setf unit-end 0)))

(defun %ts-read-code (s)
  "The code point of the next character, :EOF, or a character a restart of
   %TS-READ-ERROR returned. Records the octets taken in LAST."
  (with-slots (codec last pair) s
    (setf (fill-pointer last) 0
          pair nil)
    (%codec-read-code codec s)))

(defmethod %codec-read-code ((codec %single-octet-codec) s)
  (let ((octet (%ts-octet s))
        (last (slot-value s 'last)))
    (if (eq octet :eof)
        :eof
        (let ((char (svref (%soc-decode codec) octet)))
          (vector-push-extend octet last)
          (if char
              (char-code char)
              (%ts-read-error s last "octet does not decode"))))))

(defmethod %codec-read-code ((codec %utf-8-codec) s)
  (let ((decoder (%u8c-decoder codec)))
    (with-slots (last pushback) s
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

(defmethod %codec-read-code ((codec %unit-codec) s)
  (multiple-value-bind (kind code) (%codec-step codec s)
    (%ts-keep-unit s)
    (let ((last (slot-value s 'last)))
      (ecase kind
        (:eof :eof)
        (:char code)
        (:bad (%ts-read-error s last "octets do not decode"))
        (:cut (%ts-read-error s last "input ends inside a character"))))))

(defun %ts-after-cr-octet (s linefeed-p)
  "%CODEC-AFTER-CR for a family whose LF is one octet: LINEFEED-P tells it."
  (let ((octet (%ts-octet s)))
    (cond ((eq octet :eof) #\Return)
          ((funcall linefeed-p octet)
           (vector-push-extend octet (slot-value s 'last))
           #\Newline)
          (t (vector-push-extend octet (slot-value s 'pushback))
             #\Return))))

(defmethod %codec-after-cr ((codec %single-octet-codec) s)
  (let ((decode (%soc-decode codec)))
    (%ts-after-cr-octet s (lambda (octet) (eql #\Newline (svref decode octet))))))

(defmethod %codec-after-cr ((codec %utf-8-codec) s)
  (%ts-after-cr-octet s (lambda (octet) (= octet 10))))

(defmethod %codec-after-cr ((codec %unit-codec) s)
  (multiple-value-bind (kind code) (%codec-step codec s)
    (cond ((and (eq kind :char) (= code 10))
           (%ts-keep-unit s)            ; LAST: the CR's octets, then the LF's
           #\Newline)
          (t (%ts-unread-unit s)
             #\Return))))

(defmethod trivial-gray-streams:stream-read-char ((s %text-input-stream))
  (with-slots (low pair crlf-p) s
    (if low
        (prog1 low (setf low nil))
        (let ((code (%ts-read-code s)))
          (cond ((or (characterp code) (eq code :eof)) code)
                ((and crlf-p (= code 13)) (%codec-after-cr (slot-value s 'codec) s))
                ((and +utf-16-strings+ (>= code #x10000))
                 (let ((units '()))
                   (%with-code-point-units (unit code) (push unit units))
                   (setf low (code-char (first units))
                         pair t)
                   (code-char (second units))))
                (t (code-char code)))))))

(defmethod trivial-gray-streams:stream-unread-char ((s %text-input-stream) char)
  "Puts back the octets of the last character read, so READ-BYTE then returns
   its first octet. On +UTF-16-STRINGS+ hosts unreading the low half of a
   pair keeps it pending; unreading the high half puts back all its octets."
  (with-slots (low pair last) s
    (if (and +utf-16-strings+ pair (null low) (%low-surrogate-p (char-code char)))
        (setf low char)
        (progn (%ts-unread-octets s last)
          (setf (fill-pointer last) 0
                low nil
                pair nil)))
    nil))

(defmethod trivial-gray-streams:stream-read-byte ((s %text-input-stream))
  (with-slots (low pair last) s
    (when low
      (error 'encoding-transcode-error
             :encoding (text-stream-encoding s)
             :message "READ-BYTE between the two halves of a surrogate pair"))
    (setf (fill-pointer last) 0
          pair nil)
    (%ts-octet s)))

(defmethod trivial-gray-streams:stream-listen ((s %text-input-stream))
  (with-slots (low pushback) s
    (or (and low t)
        (plusp (fill-pointer pushback))
        (listen (text-stream-underlying s)))))

(defmethod trivial-gray-streams:stream-read-char-no-hang ((s %text-input-stream))
  ;; #96: the default method reads, and blocks on a silent pipe. LISTEN on
  ;; BINARY decides; a character cut short may still wait for its octets.
  (when (trivial-gray-streams:stream-listen s)
    (trivial-gray-streams:stream-read-char s)))

(defmethod trivial-gray-streams:stream-clear-input ((s %text-input-stream))
  (with-slots (low pair last pushback codec) s
    (setf low nil
          pair nil
          (fill-pointer last) 0
          (fill-pointer pushback) 0)
    (%codec-reset codec)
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

(defmethod %codec-put ((codec %charset-codec) s code)
  "Through the charset's own Babel encoder; a code point it cannot hold goes
   to %TS-WRITE-ERROR after the Babel condition has unwound."
  (let ((scratch (slot-value s 'scratch)))
    (if (< code #x80)
        (vector-push-extend code scratch)
        (let* ((chars (%cc-chars codec))
               (out (%cc-out codec))
               (n (%babel-encode-code-point (%cc-encoder codec) chars (%ts-fill-chars chars code) out)))
          (if n
              (dotimes (i n) (vector-push-extend (aref out i) scratch))
              (%ts-write-error s code))))))

(defun %ts-fill-chars (chars code)
  "Put the code point CODE at the start of the string CHARS: one character,
   or its two halves on +UTF-16-STRINGS+ hosts. → how many."
  (let ((i 0))
    (%with-code-point-units (unit code)
      (setf (char chars i) (code-char unit))
      (incf i))
    i))

(defun %ts-put-unit (scratch value size big-endian)
  "Append the SIZE-octet code unit VALUE to SCRATCH in that byte order."
  (dotimes (i size)
    (vector-push-extend (ldb (byte 8 (* 8 (if big-endian (- size 1 i) i))) value)
                        scratch)))

(defmethod %codec-put ((codec %utf-16-codec) s code)
  "A lone surrogate goes to %TS-WRITE-ERROR."
  (let ((scratch (slot-value s 'scratch))
        (big (%uc-write-big-endian codec)))
    (cond ((<= #xd800 code #xdfff) (%ts-write-error s code))
          ((< code #x10000) (%ts-put-unit scratch code 2 big))
          (t (let ((offset (- code #x10000)))
               (%ts-put-unit scratch (+ #xd800 (ash offset -10)) 2 big)
               (%ts-put-unit scratch (+ #xdc00 (ldb (byte 10 0) offset)) 2 big))))))

(defmethod %codec-put ((codec %utf-32-codec) s code)
  "A lone surrogate goes to %TS-WRITE-ERROR."
  (if (<= #xd800 code #xdfff)
      (%ts-write-error s code)
      (%ts-put-unit (slot-value s 'scratch) code 4 (%uc-write-big-endian codec))))

(defmethod %codec-put ((codec %single-octet-codec) s code)
  (let ((octet (gethash code (%soc-encode codec))))
    (if octet
        (vector-push-extend octet (slot-value s 'scratch))
        (%ts-write-error s code))))

(defmethod %codec-put ((codec %utf-8-codec) s code)
  (let ((scratch (slot-value s 'scratch)))
    (cond ((< code #x80) (vector-push-extend code scratch))
          ;; ENCODE-UTF-8 would turn a lone surrogate into U+FFFD.
          ((<= #xD800 code #xDFFF) (%ts-write-error s code))
          (t (loop for octet across (encode-utf-8 (code-point-string code))
                   do (vector-push-extend octet scratch))))))

(defun %ts-encode-char (s char)
  "Append the octets of CHAR to SCRATCH (line ends, surrogate pairs)."
  (with-slots (codec high crlf-p column) s
    (let ((code (char-code char)))
      (cond ((and +utf-16-strings+ high)
             (let ((h high))
               (setf high nil)
               (if (%low-surrogate-p code)
                   (%codec-put codec s (%combine-surrogates h code))
                   (progn (%ts-write-error s h)
                     (%ts-encode-char s char)))))
            ((and +utf-16-strings+ (%high-surrogate-p code))
             (setf high code))
            ((and crlf-p (char= char #\Newline))
             (%codec-put codec s 13)
             (%codec-put codec s 10))
            (t (%codec-put codec s code)))
      (if (char= char #\Newline)
          (setf column 0)
          (when column (incf column))))))

(defun %ts-begin (s)
  (setf (fill-pointer (slot-value s 'scratch)) 0))

(defun %ts-emit (s)
  "Hand SCRATCH to BINARY, after the BOM of a BOM form's first character."
  (let ((scratch (slot-value s 'scratch))
        (binary (text-stream-underlying s)))
    (unwind-protect
         (progn
           (when (plusp (fill-pointer scratch))
             (dolist (octet (%codec-take-preamble (slot-value s 'codec)))
               (write-byte octet binary)))
           (loop for octet across scratch do (write-byte octet binary)))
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
