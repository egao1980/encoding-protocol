(in-package #:encoding-protocol)

;;; DECODE :REPLACEMENT (#53): ill-formed input in any text charset, split into
;;; errors as Python's errors="replace" splits it. The pieces that read one
;;; character at a time are shared with the text streams (text-stream.lisp).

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

(defun %text-stream-family (name)
  "How a text stream codes the canonical, loaded encoding NAME: :SINGLE,
   :UTF-8, :CHARSET, :UTF-16 or :UTF-32; NIL when it cannot."
  (cond ((eq name :utf-8) :utf-8)
        ((member name '(:utf-16 :utf-16le :utf-16be)) :utf-16)
        ((member name '(:utf-32 :utf-32le :utf-32be)) :utf-32)
        ((member name *text-stream-charsets*) :charset)
        ((%single-octet-encoding-p name) :single)))

(defstruct (%charset-codec (:conc-name %cc-)
                           (:constructor %make-charset-codec (counter decoder encoder max)))
  "The Babel functions of one multi-octet charset, and buffers for one character."
  (counter nil :type function :read-only t) ; code-point counter: whole / cut / ill-formed
  (decoder nil :type function :read-only t)
  (encoder nil :type function :read-only t)
  (max 1 :type (integer 1) :read-only t)   ; octets of the longest character
  (chars (make-string 2) :read-only t)     ; one character, or a pair on +UTF-16-STRINGS+
  (out (make-array 16 :element-type '(unsigned-byte 8)) :read-only t))

(defun %text-stream-codec (name)
  "The %CHARSET-CODEC of the loaded charset NAME. The functions are looked up
   once: later LOAD-CHARSETS calls copy Babel's tables, not the functions."
  (multiple-value-call #'%make-charset-codec (%babel-coders (%babel-name name))))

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

(defun %charset-unit-buffer (codec)
  "A buffer for %CHARSET-STEP's UNIT."
  (make-array (max 8 (%cc-max codec)) ; 8: %PYTHON-CJK-NEED
              :element-type '(unsigned-byte 8)))

(defun %charset-step (codec name unit next)
  "One unit of the multi-octet charset NAME, octet by octet from NEXT (a
   function: the next octet, or :EOF), into UNIT. (values KIND OWNED READ CODE):
   KIND is :CHAR (then CODE), :BAD, :CUT (input ends inside a character) or
   :EOF; the unit owns UNIT [0, OWNED), the caller reads [OWNED, READ) again.
   Ill-formed input splits as Python's CJK codecs split it (#93): a bad unit
   owns its first octet only, unless input ends before the octets Python waits
   for (%PYTHON-CJK-NEED): then one unit owns them all."
  (declare (type function next))
  (let ((max (%cc-max codec))
        (n 0)
        (bad nil)) ; known bad, reading on to Python's need
    (loop
      (let ((octet (funcall next)))
        (when (eq octet :eof)
          (return (cond ((zerop n) (values :eof 0 0))
                        (bad (values :bad (if (< n (%python-cjk-need name unit n)) n 1) n))
                        (t (values :cut n n)))))
        (setf (aref unit n) octet)
        (incf n)
        ;; Below #x80 an octet is itself in all of *TEXT-STREAM-CHARSETS*.
        (when (and (= n 1) (< octet #x80))
          (return (values :char 1 1 octet)))
        (let ((need (%python-cjk-need name unit n)))
          (if bad
              (when (>= n need)
                (return (values :bad 1 n)))
              (multiple-value-bind (kind stop code) (%ts-probe codec unit n)
                ;; A cut as long as the longest character is bad.
                (when (and (eq kind :cut) (>= n max))
                  (setf kind :bad))
                (ecase kind
                  (:whole (return (values :char stop n code)))
                  (:cut)
                  (:bad (if (>= n need)
                            (return (values :bad 1 n))
                            (setf bad t)))))))))))

(defun %map-charset (v name emit bad)
  "Call EMIT with each code point of the multi-octet charset NAME in V, BAD for
   each ill-formed unit."
  (declare (type %octets v) (type function emit bad))
  (let* ((codec (%text-stream-codec name))
         (unit (%charset-unit-buffer codec))
         (i 0) ; where the unit starts
         (at 0))
    (declare (type fixnum i at))
    (flet ((next ()
             (if (< at (length v))
                 (prog1 (aref v at) (incf at))
                 :eof)))
      (loop
        (setf at i)
        (multiple-value-bind (kind owned read code) (%charset-step codec name unit #'next)
          (declare (ignore read))
          (ecase kind
            (:char (funcall emit code))
            ((:bad :cut) (funcall bad))
            (:eof (return)))
          (incf i owned))))))

(defun %map-unicode-units (v name emit bad)
  "%MAP-CHARSET for the UTF-16 and UTF-32 names. The BOM forms take a byte order
   mark and are big-endian without one, as DECODE."
  (declare (type %octets v) (type function emit bad))
  (let* ((size (if (member name '(:utf-16 :utf-16le :utf-16be)) 2 4))
         (little (member name '(:utf-16le :utf-32le)))
         (end (length v))
         (i 0))
    (declare (type fixnum i end))
    (flet ((unit (at)
             (loop with code = 0
                   for k below size
                   do (setf code (logior (ash code 8)
                                         (aref v (+ at (if little (- size k 1) k)))))
                   finally (return code))))
      (when (and (member name '(:utf-16 :utf-32)) (<= size end))
        (cond ((= (unit 0) #xfeff) (setf i size))
              ((= (unit 0) (if (= size 2) #xfffe #xfffe0000)) (setf i size little t))))
      (loop while (< i end)
            do (let ((code (and (<= (+ i size) end) (unit i))))
                 (incf i size)
                 (cond ((or (null code) (%low-surrogate-p code) (> code #x10ffff))
                        (funcall bad))
                       ((not (%high-surrogate-p code)) (funcall emit code))
                       ((= size 4) (funcall bad))
                       ((> (+ i size) end) ; one error with an odd octet after it
                        (setf i end)
                        (funcall bad))
                       ((%low-surrogate-p (unit i))
                        (funcall emit (%combine-surrogates code (unit i)))
                        (incf i size))
                       (t (funcall bad))))))))

(defun %map-by-restart (v name emit bad)
  "%MAP-CHARSET for a charset with no reader of one character (ISO-2022-JP is
   stateful; Babel's UCS-2): its decoder puts U+FFFD where it finds an error."
  (declare (type function emit bad))
  (map nil (lambda (code) (if (= code #xfffd) (funcall bad) (funcall emit code)))
       (string-code-points
        (handler-bind ((babel-encodings:character-decoding-error
                         (lambda (e) (use-value #xfffd e))))
          (babel:octets-to-string v :encoding (%babel-name name) :errorp t)))))

(defun %decode-units (v name family replacement)
  "%DECODE-REPLACING character by character."
  (declare (type %octets v))
  (with-output-to-string (out)
    (flet ((emit (code)
             (%with-code-point-units (unit code)
               (write-char (code-char unit) out)))
           (bad ()
             (when replacement (write-char replacement out))))
      (ecase family
        (:single
         (loop with table = (car (%single-octet-tables name))
               for octet across v
               for char = (svref table octet)
               do (if char (write-char char out) (bad))))
        (:charset (%map-charset v name #'emit #'bad))
        ((:utf-16 :utf-32) (%map-unicode-units v name #'emit #'bad))
        ((nil) (%map-by-restart v name #'emit #'bad))))))

(defun %decode-replacing (source encoding replacement)
  "SOURCE decoded from the text charset ENCODING, REPLACEMENT (a character, or
   NIL for nothing) in place of each ill-formed unit."
  (check-type replacement (or null character))
  (let ((name (%text-encoding encoding)))
    (if (stringp source)
        source
        (let* ((v (%simple-octet-range (%source-octets source :decode) 0 nil))
               (family (%text-stream-family name)))
          (case family
            (:utf-8 (decode-utf-8-lenient v :replacement replacement))
            ;; Well-formed input, the usual case, takes the fast decoder.
            (:charset (handler-case (%babel-octets-to-string v name)
                        (encoding-transcode-error ()
                          (%decode-units v name family replacement))))
            (t (%decode-units v name family replacement)))))))
