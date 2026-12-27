(in-package #:encoding-protocol)

(defvar *encoding* :utf-8
  "Default encoding keyword. :utf-8 (Babel :text) unless a transfer encoding is given.")

(defvar *encoding-backend* nil
  "Optional current encoding-backend (default encoding / pad / strict).")

(defclass encoding-backend ()
  ((encoding :initarg :encoding :initform :utf-8 :accessor encoding-backend-encoding)
   (pad :initarg :pad :initform t :accessor encoding-backend-pad)
   (strict :initarg :strict :initform nil :accessor encoding-backend-strict))
  (:documentation "Encoder settings. :text family (default :utf-8) or RFC 4648 / QP / RLE.
   Not HTTP Content-Encoding."))

(defun make-encoding-backend (&key (encoding :utf-8) (pad t) strict)
  (make-instance 'encoding-backend
                 :encoding (normalize-encoding encoding)
                 :pad pad
                 :strict strict))

(defun %encoding-key (name)
  "Lookup key for an encoding NAME: upcased, letters and digits only
   (\"Shift_JIS\" and \"shift-jis\" → \"SHIFTJIS\")."
  (string-upcase (remove-if-not #'alphanumericp (string name))))

(defparameter *encoding-aliases*
  (let ((table (make-hash-table :test 'equal)))
    (loop for (target . names)
            in '(;; Transfer encodings
                 (:base64 "base64" "b64")
                 (:base64url "base64url" "urlsafe" "base64urlsafe")
                 (:base32 "base32" "b32")
                 (:base32hex "base32hex" "b32hex")
                 (:base16 "base16" "hex" "hexadecimal")
                 (:html "html" "html-text")
                 (:html-attribute "html-attribute" "html-attr")
                 (:quoted-printable "quoted-printable" "qp")
                 (:rle "rle" "run-length")
                 (:hpack-huffman "hpack-huffman")
                 ;; IANA charset names and common aliases (Python codecs) → Babel.
                 (:utf-8 "utf-8" "utf8" "u8" "cp65001")
                 (:ascii "us-ascii" "ascii" "ansi_x3.4-1968" "iso646-us" "us"
                         "cp367" "ibm367" "csascii")
                 (:iso-8859-1 "latin-1" "latin1" "l1" "cp819" "ibm819" "csisolatin1")
                 (:iso-8859-2 "latin2" "l2" "csisolatin2")
                 (:iso-8859-3 "latin3" "l3" "csisolatin3")
                 (:iso-8859-4 "latin4" "l4" "csisolatin4")
                 (:iso-8859-5 "cyrillic" "csisolatincyrillic")
                 (:iso-8859-6 "arabic" "csisolatinarabic")
                 (:iso-8859-7 "greek" "greek8" "csisolatingreek")
                 (:iso-8859-8 "hebrew" "csisolatinhebrew")
                 (:iso-8859-9 "latin5" "l5" "csisolatin5")
                 (:iso-8859-10 "latin6" "l6" "csisolatin6")
                 (:iso-8859-11 "thai")
                 (:iso-8859-13 "latin7" "l7")
                 (:iso-8859-14 "latin8" "l8")
                 (:iso-8859-15 "latin9" "l9")
                 (:iso-8859-16 "latin10" "l10")
                 (:cp1251 "windows-1251" "cp1251")
                 (:cp1252 "windows-1252" "cp1252")
                 (:koi8-r "koi8-r" "cskoi8r")
                 (:koi8-u "koi8-u")
                 (:koi8-ru "koi8-ru")
                 ;; Single-byte charsets defined here (single-byte-charsets.lisp).
                 (:cp1250 "windows-1250" "cp1250" "x-cp1250" "1250")
                 (:cp1253 "windows-1253" "cp1253" "x-cp1253" "1253")
                 (:cp1254 "windows-1254" "cp1254" "x-cp1254" "1254")
                 (:cp1255 "windows-1255" "cp1255" "x-cp1255" "1255")
                 (:cp1256 "windows-1256" "cp1256" "x-cp1256" "1256")
                 (:cp1257 "windows-1257" "cp1257" "x-cp1257" "1257")
                 (:cp1258 "windows-1258" "cp1258" "x-cp1258" "1258")
                 (:cp437 "cp437" "437" "ibm437" "cspc8codepage437")
                 (:cp866 "cp866" "866" "ibm866" "csibm866")
                 (:mac-roman "mac-roman" "macroman" "macintosh" "mac" "csmacintosh" "x-mac-roman")
                 (:tis-620 "tis-620" "tis620" "tis_620_0" "tis_620_2529_0" "tis_620_2529_1" "iso_ir_166")
                 (:cp874 "cp874" "windows-874" "ms874" "x-cp874")
                 ;; Multibyte charsets from encoding-protocol/cjk.
                 (:iso-2022-jp "iso-2022-jp" "iso2022jp" "csiso2022jp")
                 (:big5 "big5" "big5-tw" "csbig5" "cn-big5" "x-x-big5")
                 (:euc-kr "euc-kr" "euckr" "cseuckr" "ks_x_1001" "ksx1001")
                 ;; Mail labelled ks_c_5601-1987 is CP949 (WHATWG agrees).
                 (:cp949 "cp949" "949" "ms949" "uhc" "windows-949" "ks_c_5601-1987" "ks_c_5601-1989"
                         "ks_c_5601" "ksc5601" "korean" "csksc56011987" "iso-ir-149")
                 (:gb18030 "gb18030" "gb18030-2000")
                 ;; One encoding per Python codec (#8): shift_jis is not cp932,
                 ;; gb2312 is not gbk. WHATWG's label mapping (shift_jis →
                 ;; windows-31j, gb2312 → GBK) is the caller's to apply.
                 (:shift-jis "shift_jis" "shift-jis" "shiftjis" "sjis" "s_jis" "x-sjis" "csshiftjis")
                 (:cp932 "cp932" "932" "ms932" "mskanji" "ms_kanji" "windows-31j" "cswindows31j")
                 (:euc-jp "euc-jp" "eucjp" "x-euc-jp" "ujis" "u-jis" "cseucpkdfmtjapanese")
                 (:gb2312 "gb2312" "csgb2312" "gb2312-80" "gb2312-1980" "euc-cn" "euccn" "x-euc-cn"
                          "eucgb2312_cn" "chinese" "csiso58gb231280" "iso-ir-58")
                 (:gbk "gbk" "x-gbk" "cp936" "936" "ms936" "windows-936"))
          do (dolist (name names)
               (setf (gethash (%encoding-key name) table) target)))
    table)
  "Encoding-key → canonical keyword (transfer encodings and charset aliases).")

(defparameter *optional-charsets*
  '((:iso-2022-jp . "encoding-protocol/iso-2022-jp")
    (:big5 . "encoding-protocol/big5")
    (:euc-kr . "encoding-protocol/euc-kr")
    (:cp949 . "encoding-protocol/euc-kr")
    (:gb18030 . "encoding-protocol/gb18030")
    (:shift-jis . "encoding-protocol/iso-2022-jp")
    (:cp932 . "encoding-protocol/iso-2022-jp")
    (:euc-jp . "encoding-protocol/iso-2022-jp")
    (:gb2312 . "encoding-protocol/gb18030")
    (:gbk . "encoding-protocol/gb18030"))
  "Charset keyword → ASDF system that registers it with Babel when loaded.
   encoding-protocol/cjk depends on all of them.")

(defparameter *babel-charset-names*
  '((:cp932 . :cp932-python) (:gbk . :gbk-python))
  "Canonical keyword → the name our encoding has in Babel, where Babel has its
   own encoding of that name (a different table, #8). Babel's :CP932 and :GBK
   stay as they are for other libraries; ENCODE / DECODE use ours.")

(defun %babel-name (encoding)
  "The Babel encoding name for the canonical keyword ENCODING."
  (or (cdr (assoc encoding *babel-charset-names*)) encoding))

(defun %babel-alias-p (name)
  "True when NAME is our Babel name for a charset whose own name Babel holds
   (:CP932-PYTHON): no charset name for callers (#81)."
  (and (rassoc name *babel-charset-names*) t))

(defun %canonical-message (condition babel-name encoding)
  "CONDITION's text, naming ENCODING where Babel names BABEL-NAME (#81)."
  (let ((text (princ-to-string condition)))
    (if (eq babel-name encoding)
        text
        (let ((old (prin1-to-string babel-name))
              (new (prin1-to-string encoding)))
          (with-output-to-string (out)
            (loop with start = 0
                  for hit = (search old text :start2 start)
                  do (write-string text out :start start :end hit)
                  while hit
                  do (write-string new out)
                     (setf start (+ hit (length old)))))))))

(defvar *auto-load-charsets* t
  "True (the default): ENCODE, DECODE and NORMALIZE-ENCODING load the ASDF
   system of a charset in *OPTIONAL-CHARSETS* the first time it is used. NIL:
   they do not; ENCODE / DECODE signal ENCODING-UNKNOWN-ENCODING naming the
   system (its LOAD-CHARSET-SYSTEM restart still loads it), and
   NORMALIZE-ENCODING returns the system as its second value.")

(defvar *private-babel-encodings* '()
  "Encodings this library defines in Babel: resolvable by name
   (BABEL-ENCODINGS:GET-CHARACTER-ENCODING), but kept out of
   BABEL-ENCODINGS:LIST-CHARACTER-ENCODINGS. Other libraries expand Babel's
   INSTANTIATE-CONCRETE-MAPPINGS over that list at compile time (cffi's
   strings.lisp does); a fasl compiled after this library loaded would name
   our charsets and fail to load where it is not loaded (cl-repository#217).")

(defun %hide-from-babel-list (name)
  "Register NAME as private (see *PRIVATE-BABEL-ENCODINGS*). Called right
   after each %BABEL-DEFINE-CHARACTER-ENCODING of ours."
  (pushnew name *private-babel-encodings*)
  (%babel-unlist-encoding name))

(defun %hide-abstract-mappings (names)
  "Remove NAMES' abstract mappings from Babel (see REGISTER-BABEL-CHARSETS)."
  (dolist (name names names)
    (%babel-remove-abstract-mapping name)))

(defun %babel-and-private-encodings ()
  (append (babel-encodings:list-character-encodings) *private-babel-encodings*))

(defvar *babel-encoding-names* nil
  "(count . table): Babel names and aliases by encoding key, rebuilt when the
   number of Babel encodings changes.")

(defun %babel-encoding-names ()
  (let ((names (%babel-and-private-encodings)))
    (if (eql (car *babel-encoding-names*) (length names))
        (cdr *babel-encoding-names*)
        (let ((table (make-hash-table :test 'equal)))
          (dolist (name names)
            (unless (%babel-alias-p name)
              (dolist (alias (cons name (babel-encodings:enc-aliases
                                         (babel-encodings:get-character-encoding name))))
                (setf (gethash (%encoding-key alias) table) name))))
          (setf *babel-encoding-names* (cons (length names) table))
          table))))

(defun %babel-encoding-p (encoding)
  "True when ENCODING is a Babel encoding name or alias keyword, ours (see
   *BABEL-CHARSET-NAMES*) for the names we define."
  (and (keywordp encoding)
       (not (%babel-alias-p encoding))
       (let ((encoding (%babel-name encoding)))
         (or (and (member encoding *private-babel-encodings*) t)
             (let ((name (gethash (%encoding-key encoding) (%babel-encoding-names))))
               (and name
                    (or (eq name encoding)
                        (member encoding (babel-encodings:enc-aliases
                                          (babel-encodings:get-character-encoding name))))
                    t))))))

(defun %missing-charset-system (encoding)
  "ASDF system that would define charset ENCODING, when Babel lacks it."
  (let ((system (cdr (assoc encoding *optional-charsets*))))
    (and system (not (%babel-encoding-p encoding)) system)))

(defun %normalize-name (encoding &optional (keep-unknown t))
  "Canonical keyword for ENCODING, loading nothing (see NORMALIZE-ENCODING).
   A name that is neither an alias nor a Babel name gives, with KEEP-UNKNOWN,
   its keyword when that symbol already exists, else the name upcased and
   trimmed as a string; never a new symbol, since names come from untrusted
   input (#50). With KEEP-UNKNOWN NIL it gives NIL."
  (flet ((resolve (name)
           (let ((key (%encoding-key name)))
             (or (gethash key *encoding-aliases*)
                 (and (string/= key "") (gethash key (%babel-encoding-names)))
                 (and keep-unknown
                      (let ((name (string-upcase (string-trim '(#\Space #\Tab) name))))
                        (or (find-symbol name :keyword) name)))))))
    (etypecase encoding
      (null (and keep-unknown :utf-8))
      (string (resolve encoding))
      (symbol (resolve (symbol-name encoding))))))

(defun %call-with-charset-restarts (encoding done-p &key force continue)
  "Load the charset system ENCODING needs (%CHARSET-LOAD-FAILURE, FORCE) until
   (DONE-P ENCODING FAILURE) is true; → (values encoding system). Otherwise
   signal ENCODING-UNKNOWN-ENCODING with the restarts LOAD-CHARSET-SYSTEM
   (when a system defines ENCODING: load it and retry), USE-VALUE (another
   name, normalized) and, when CONTINUE is true, CONTINUE (return as is)."
  (let ((initial-force force))
    (loop
      (multiple-value-bind (system failure) (%charset-load-failure encoding force)
        (when (funcall done-p encoding failure)
          (return (values encoding system)))
        (restart-case (error (%unknown-encoding encoding system failure))
          (load-charset-system ()
            :report (lambda (stream) (format stream "Load ~A and retry" system))
            :test (lambda (condition) (declare (ignore condition)) system)
            (setf force t))
          (use-value (value)
            :report "Use another encoding"
            :interactive %read-encoding
            (setf encoding (%normalize-name value) force initial-force))
          (continue ()
            :report (lambda (stream)
                      (format stream "Return ~S with ~A unloaded" encoding system))
            :test (lambda (condition) (declare (ignore condition)) continue)
            (return (values encoding system))))))))

(defun normalize-encoding (encoding)
  "Canonical keyword for ENCODING (string, symbol or NIL).
   Names match case-insensitively and ignore punctuation, so \"Shift_JIS\",
   \"shift-jis\" and :SJIS are one name. Charset aliases resolve to one
   encoding per Python codec (\"shift_jis\" → :SHIFT-JIS, \"windows-31j\" →
   :CP932, \"gb2312\" → :GB2312). :CP932 and :GBK are this library's
   encodings: pass them to ENCODE / DECODE, not to Babel, whose own :CP932 and
   :GBK differ from Python's. An unknown name comes
   back as its keyword when that symbol already exists, else as the name
   upcased and trimmed, a string: no symbol is interned, so ENCODING may come
   from untrusted input (0.13.0; before, a new keyword). ENCODE / DECODE
   signal ENCODING-UNKNOWN-ENCODING for it, carrying that value.
   A charset defined by an ASDF system that is not loaded (\"big5\" →
   encoding-protocol/big5) is loaded now when *AUTO-LOAD-CHARSETS* is true.
   Second value: that system when it is still not loaded (*AUTO-LOAD-CHARSETS*
   NIL), else NIL.
   A failed load signals ENCODING-UNKNOWN-ENCODING (system and load error) with
   restarts LOAD-CHARSET-SYSTEM (try again), USE-VALUE (another name) and
   CONTINUE (return the keyword and the system, unloaded)."
  (%call-with-charset-restarts (%normalize-name encoding)
                               (lambda (encoding failure)
                                 (declare (ignore encoding))
                                 (null failure))
                               :continue t))

(defun find-encoding (name)
  "Canonical keyword for the encoding NAME (string or symbol) names, as
   NORMALIZE-ENCODING gives it, or NIL when no encoding has that name (NIL and
   \"\" name none). Never interns a symbol, so NAME may come from untrusted
   input (a MIME charset parameter). A charset defined by an ASDF system that
   is not loaded loads as NORMALIZE-ENCODING loads it, with the same
   ENCODING-UNKNOWN-ENCODING and restarts when that fails; second value: that
   system when it is still not loaded (*AUTO-LOAD-CHARSETS* NIL)."
  (let ((keyword (%normalize-name name nil)))
    (and keyword (normalize-encoding keyword))))

(defun %resolved-encoding (encoding)
  ;; Loading a charset system waits for %TEXT-ENCODING: transfer encodings
  ;; never need one.
  (let ((name (or encoding
                  (and *encoding-backend* (encoding-backend-encoding *encoding-backend*))
                  *encoding*)))
    ;; Canonical keywords skip the name lookup (it conses a key string).
    (case name
      ((:base64 :base64url :base32 :base32hex :base16 :quoted-printable :rle
        :hpack-huffman :html :html-attribute :utf-8)
       name)
      (:hex :base16)
      (t (%normalize-name name)))))

(defun %encoding-family (encoding)
  "Transfer encodings are RFC 4648 / QP / RLE / HPACK Huffman, and :HTML /
   :HTML-ATTRIBUTE (character references, string to string). Everything else
   is a Babel charset."
  (case encoding
    ((:base64 :base64url :base32 :base32hex :base16) :rfc4648)
    (:quoted-printable :quoted-printable)
    (:rle :rle)
    (:hpack-huffman :hpack-huffman)
    ((:html :html-attribute) :html)
    (t :text)))

(defun %effective-pad (pad pad-p)
  (cond
    (pad-p pad)
    (*encoding-backend* (encoding-backend-pad *encoding-backend*))
    (t t)))

(defun %effective-strict (strict strict-p)
  (cond
    (strict-p strict)
    (*encoding-backend* (encoding-backend-strict *encoding-backend*))
    (t nil)))

(defun %text-encoding (encoding &optional force)
  "ENCODING when Babel knows it, after loading the ASDF system that defines it
   if needed (*AUTO-LOAD-CHARSETS*, or FORCE). Else signal
   ENCODING-UNKNOWN-ENCODING (naming that system, and the load error when
   loading failed) with restarts USE-VALUE (another encoding name, normalized
   and checked again) and, when a system defines ENCODING, LOAD-CHARSET-SYSTEM
   (load it and retry)."
  (if (eq encoding :utf-8)
      ;; always there; the lookup below costs six times a short string's coding
      encoding
      (values (%call-with-charset-restarts encoding
                                           (lambda (encoding failure)
                                             (declare (ignore failure))
                                             (%babel-encoding-p encoding))
                                           :force force))))

(defun %unencodable-index (string encoding)
  "Index of the first character of STRING that ENCODING cannot encode, or NIL."
  (loop for i from 0
        for ch across string
        unless (handler-case
                   (progn (babel:string-to-octets (string ch) :encoding (%babel-name encoding)) t)
                 ;; Not only CHARACTER-CODING-ERROR: Babel 0.5.0 signals
                 ;; (ERROR T …) for KOI8 and TYPE-ERROR for CP932 / EUC-JP (#9).
                 (error () nil))
          return i))

(defparameter *unicode-charsets*
  '(:utf-8 :utf-16 :utf-16le :utf-16be :utf-32 :utf-32le :utf-32be)
  "Charsets that hold every code point but no surrogate: Babel writes a lone
   surrogate as a code unit, so ENCODE refuses it first (#95).")

(defun %lone-surrogate-index (string)
  "Index of the first surrogate in STRING that is not one half of a pair the
   host's strings hold (+UTF-16-STRINGS+), or NIL."
  (let ((i 0) (n (length string)))
    (loop while (< i n)
          do (let ((code (char-code (char string i))))
               (cond ((and +utf-16-strings+ (%high-surrogate-p code) (< (1+ i) n)
                           (%low-surrogate-p (char-code (char string (1+ i)))))
                      (incf i 2))
                     ((<= #xD800 code #xDFFF) (return i))
                     (t (incf i)))))))

(defun %unencodable-character (string encoding index cause)
  "Signal ENCODING-TRANSCODE-ERROR for the character of STRING at INDEX.
   Restarts: USE-VALUE (a string or character to encode in its place) and
   CONTINUE (drop it); either encodes the rest of STRING."
  (let ((ch (char string index)))
    (flet ((encode-with (replacement)
             (%babel-string-to-octets
              (concatenate 'string (subseq string 0 index) replacement
                           (subseq string (1+ index)))
              encoding)))
      (restart-case
          (error 'encoding-transcode-error
                 :encoding encoding
                 :cause cause
                 :message (format nil "cannot encode '~C' (U+~4,'0X) at index ~D"
                                  ch (char-code ch) index))
        (use-value (value)
          :report "Encode another string in its place."
          :interactive (lambda ()
                         (format *query-io* "String: ")
                         (force-output *query-io*)
                         (list (read-line *query-io*)))
          (encode-with (string value)))
        (continue ()
          :report "Drop this character."
          (encode-with ""))))))

(defun %babel-string-to-octets (string encoding)
  ;; Babel's own error for an unmappable character is unreliable: KOI8
  ;; encoders signal (ERROR T …), CP932 / EUC-JP a TYPE-ERROR on NIL.
  ;; Locate the character ourselves and report it.
  (or (%host-string-to-octets string encoding)
      (let ((surrogate (and (member encoding *unicode-charsets*)
                            (%lone-surrogate-index string))))
        (if surrogate
            (%unencodable-character string encoding surrogate nil)
            (handler-case
                (babel:string-to-octets string :encoding (%babel-name encoding))
              (error (e)
                (let ((index (%unencodable-index string encoding)))
                  (if index
                      (%unencodable-character string encoding index e)
                      (error 'encoding-transcode-error
                             :encoding encoding
                             :cause e
                             :message (%canonical-message e (%babel-name encoding)
                                                          encoding))))))))))

(defun %babel-octets-to-string (octets encoding)
  (or (%host-octets-to-string octets encoding)
      (handler-case
          (babel:octets-to-string octets :encoding (%babel-name encoding))
        (babel-encodings:character-coding-error (e)
          (error 'encoding-transcode-error
                 :encoding encoding
                 :cause e
                 :message (%canonical-message e (%babel-name encoding) encoding)))
        (error (e)
          ;; Babel's multibyte decoders fail on truncated or unmapped input with
          ;; TYPE-ERROR / index errors rather than a coding error.
          (error 'encoding-transcode-error
                 :encoding encoding
                 :cause e
                 :message (format nil "malformed ~A input (~D octets)"
                                  encoding (length octets)))))))

(defun %emit (out stream)
  (cond
    ((null stream) out)
    ((stringp out) (write-string out stream) out)
    (t (write-sequence out stream) out)))

(defun %string-input (value encoding)
  (unless (stringp value)
    (error 'encoding-encode-error
           :message (format nil "encode ~S wants a string, got ~S"
                            encoding (type-of value))))
  value)

(defun %encode-rfc4648 (octets encoding pad)
  (if (eq encoding :base16)
      (%encode-base16 octets)
      (%encode-octets octets (or (find-rfc4648-spec encoding)
                                 (error 'encoding-unknown-encoding :encoding encoding))
                      :pad pad)))

(defgeneric encode (value &key encoding pad columns line-break stream)
  (:documentation
   "Encode VALUE.
    :text family (:utf-8 default, plus any Babel charset): string → octets.
    RFC 4648 / QP: octets (or string via UTF-8) → text. RLE and :HPACK-HUFFMAN
    (RFC 7541 Appendix B): octets (or string via UTF-8) → octets.
    :COLUMNS wraps RFC 4648 text with :LINE-BREAK :CRLF (default) or :LF.
    :HTML / :HTML-ATTRIBUTE: string → string, escaped as text content or a
    double-quoted attribute value (ENCODE-HTML)."))

(defmethod encode (value &key encoding (pad t pad-p) (columns nil columns-p)
                           (line-break :crlf) stream)
  (let* ((enc (%resolved-encoding encoding))
         (out (ecase (%encoding-family enc)
                (:text
                 (let ((charset (%text-encoding enc)))
                   (%babel-string-to-octets (%string-input value charset) charset)))
                (:html
                 (encode-html (%string-input value enc) :attribute (eq enc :html-attribute)))
                (:rfc4648
                 (%wrap-columns (%encode-rfc4648 (%source-octets value :encode) enc (%effective-pad pad pad-p))
                                columns line-break))
                (:quoted-printable
                 (%encode-quoted-printable (%source-octets value :encode) :columns (if columns-p columns 76)))
                (:rle (%encode-rle (%source-octets value :encode)))
                (:hpack-huffman
                 (coerce (hpack-huffman-encode (%source-octets value :encode))
                         '%octets)))))
    (%emit out stream)))

(defun %decode-text (source encoding)
  (let ((encoding (%text-encoding encoding)))
    (if (stringp source)
        source
        (%babel-octets-to-string (%source-octets source :decode) encoding))))

(defun %decode-transfer (source encoding pad pad-p strict strict-p)
  (ecase (%encoding-family encoding)
    (:rfc4648
     (funcall (if (eq encoding :base16) #'%decode-base16 #'%decode-string)
              (%source-string source)
              (or (find-rfc4648-spec encoding)
                  (error 'encoding-unknown-encoding :encoding encoding))
              :pad (%effective-pad pad pad-p)
              :strict (%effective-strict strict strict-p)))
    (:quoted-printable
     (%decode-quoted-printable (%source-string source)))
    (:rle
     (%decode-rle (%source-octets source :decode)))
    (:hpack-huffman
     (coerce (hpack-huffman-decode (%source-octets source :decode))
             '%octets))))

(defgeneric decode (source &key encoding pad strict replacement)
  (:documentation
   "Decode SOURCE.
    :text family (:utf-8 default): octets → string (string source is identity).
    :UTF-8 with :STRICT T uses DECODE-UTF-8-STRICT (no overlong forms or surrogates).
    REPLACEMENT, a character, stands for each ill-formed unit of a :text source,
    split as Python's errors=\"replace\" splits it; NIL drops the unit. Left out,
    ill-formed input signals ENCODING-TRANSCODE-ERROR. With another family it
    signals ENCODING-ERROR.
    RFC 4648 / QP / RLE / :HPACK-HUFFMAN: → octets.
    :HTML / :HTML-ATTRIBUTE: a string (or UTF-8 octets, or a character stream)
    → string with its character references decoded (DECODE-HTML)."))

(defmethod decode (source &key (encoding nil) (pad t pad-p) (strict nil strict-p)
                            (replacement nil replacement-p))
  (let* ((enc (%resolved-encoding encoding))
         (family (%encoding-family enc)))
    (when (and replacement-p (not (eq family :text)))
      (error 'encoding-error
             :message (format nil "~S is not a text encoding: no :REPLACEMENT character" enc)))
    (case family
      (:text
       (cond (replacement-p (%decode-replacing source enc replacement))
             ((and (eq enc :utf-8) (%effective-strict strict strict-p)
                   (vectorp source) (not (stringp source)))
              (decode-utf-8-strict source))
             (t (%decode-text source enc))))
      (:html
       (decode-html (%source-string source :octets-as :utf-8) :attribute (eq enc :html-attribute)))
      (t (%decode-transfer source enc pad pad-p strict strict-p)))))

(defun encode-to-octets (value &rest options &key encoding pad columns line-break)
  "Return ENCODE's octets unchanged or convert its string result to UTF-8."
  (declare (ignore encoding pad columns line-break))
  (let ((encoded (apply #'encode value options)))
    (if (stringp encoded)
        (encode encoded :encoding :utf-8)
        encoded)))

(defun decode-octets (octets &key encoding (pad t pad-p) (strict nil strict-p)
                               (replacement nil replacement-p) (incomplete :error))
  "DECODE with ENCODING, PAD, STRICT, REPLACEMENT. INCOMPLETE :ERROR (default)
   treats a character END cuts short as ill-formed input; :DROP decodes without
   that tail and returns (values string dropped-octets), see
   INCOMPLETE-TAIL-LENGTH."
  (check-type incomplete (member :error :drop))
  (let ((options (append (when pad-p (list :pad pad))
                         (when strict-p (list :strict strict))
                         (when replacement-p (list :replacement replacement)))))
    (if (eq incomplete :drop)
        (%decode-octets-dropping octets encoding options)
        (apply #'decode octets :encoding encoding options))))

(defun use-encoding-backend (&key (encoding :utf-8) (pad t) strict)
  (let ((backend (make-encoding-backend :encoding encoding :pad pad :strict strict)))
    (setf *encoding-backend* backend
          *encoding* (encoding-backend-encoding backend))
    backend))
