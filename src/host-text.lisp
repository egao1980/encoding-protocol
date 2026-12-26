(in-package #:encoding-protocol)

;;; Code points past U+FFFF (#37). ABCL's CHAR-CODE-LIMIT is #x10000: such a
;;; code point cannot be one character there, and CODE-CHAR drops its high
;;; bits. ABCL strings hold it as Java does, a UTF-16 surrogate pair of
;;; characters; every codec here decodes to that pair and encodes the pair
;;; as the one code point. Elsewhere it is one character.

(defconstant +utf-16-strings+ (<= char-code-limit #x10000)
  "True where a string holds a code point past U+FFFF as a surrogate pair.")

(declaim (inline %high-surrogate-p %low-surrogate-p %combine-surrogates))
(defun %high-surrogate-p (code) (<= #xD800 code #xDBFF))
(defun %low-surrogate-p (code) (<= #xDC00 code #xDFFF))
(defun %combine-surrogates (high low)
  (+ #x10000 (ash (- high #xD800) 10) (- low #xDC00)))

(defmacro %with-code-point-units ((unit code) &body body)
  "Run BODY with UNIT bound to each code of CODE as the host's strings hold
   it: CODE itself, or on +UTF-16-STRINGS+ its high then low surrogate."
  (let ((c (gensym "CODE")) (v (gensym "V")))
    `(let ((,c ,code))
       (if (and +utf-16-strings+ (>= ,c #x10000))
           (let ((,v (- ,c #x10000)))
             (let ((,unit (logior #xD800 (ash ,v -10)))) ,@body)
             (let ((,unit (logior #xDC00 (logand ,v #x3FF)))) ,@body))
           (let ((,unit ,c)) ,@body)))))

(defun code-point-string (code)
  "A string holding the Unicode code point CODE: one character, or where
   CHAR-CODE-LIMIT is #x10000 (ABCL) and CODE is past U+FFFF, its UTF-16
   surrogate pair. ENCODE writes that string as CODE."
  (check-type code (integer 0 #x10FFFF))
  (if (and +utf-16-strings+ (>= code #x10000))
      (let ((string (make-string 2)) (i 0))
        (%with-code-point-units (unit code)
                                (setf (char string i) (code-char unit))
                                (incf i))
        string)
      (string (code-char code))))

(defun string-code-points (string &key (start 0) end)
  "The Unicode code points of STRING from START to END, a list. Where
   CHAR-CODE-LIMIT is #x10000 (ABCL) a surrogate pair counts as the one code
   point it stands for; a lone surrogate is its own code."
  (check-type string string)
  (let ((end (or end (length string))))
    (%check-octet-range start end (length string))
    (loop with i = start
          while (< i end)
          collect (let ((code (char-code (char string i))))
                    (incf i)
                    (if (and +utf-16-strings+ (%high-surrogate-p code) (< i end)
                             (%low-surrogate-p (char-code (char string i))))
                        (prog1 (%combine-surrogates code (char-code (char string i)))
                          (incf i))
                        code)))))

;;; Host fast path for :utf-8, :latin-1 and :ascii text (#28), and for
;;; UTF-16 / UTF-32 in either byte order (#37). On ABCL Babel's generic
;;; coders cost ~5 us per character to encode and ~10 us per octet to
;;; decode; java.nio.charset does the same work inside the JVM. Both
;;; functions give NIL when there is no fast path for ENCODING or the input
;;; is not well formed (a lone surrogate, an unmappable character, an
;;; ill-formed octet sequence): the caller then goes through Babel, which
;;; encodes, decodes or reports the error as before.
;;;
;;; Java encodes a surrogate pair as the one code point and decodes such a
;;; code point back to the pair, where Babel wrote CESU-8 or two UTF-32
;;; units and dropped the high bits on decode (CODE-CHAR past #xFFFF).

(declaim (inline %host-charset-name))
(defun %host-charset-name (encoding &optional (direction :decode))
  "The JVM charset name for the Babel ENCODING when it has a fast path.
   :UTF-16 / :UTF-32 decode as Babel does (a BOM picks the order, else big
   endian) and encode in native order after a BOM (%HOST-BOM)."
  (case encoding
    (:utf-8 "UTF-8")
    ((:latin-1 :latin1 :iso-8859-1) "ISO-8859-1")
    ((:ascii :us-ascii) "US-ASCII")
    (:utf-16le "UTF-16LE")
    (:utf-16be "UTF-16BE")
    (:utf-32le "UTF-32LE")
    (:utf-32be "UTF-32BE")
    (:utf-16 (if (eq direction :decode)
                 "UTF-16"
                 #+little-endian "UTF-16LE" #-little-endian "UTF-16BE"))
    ((:utf-32 :ucs-4) (if (eq direction :decode)
                          "UTF-32"
                          #+little-endian "UTF-32LE" #-little-endian "UTF-32BE"))))

(defun %host-bom (encoding)
  "The byte order mark Babel writes before ENCODING's output, or NIL."
  (case encoding
    (:utf-16 #+little-endian '(#xFF #xFE) #-little-endian '(#xFE #xFF))
    ((:utf-32 :ucs-4) #+little-endian '(#xFF #xFE 0 0) #-little-endian '(0 0 #xFE #xFF))))

#+abcl
(progn
  (defun %host-charset (name)
    (java:jstatic "forName" "java.nio.charset.Charset" name))

  (defun %host-string-to-octets (string encoding)
    "STRING encoded by the JVM as ENCODING, or NIL (see above)."
    (let ((name (%host-charset-name encoding :encode))
          (bom (%host-bom encoding)))
      (when name
        (handler-case
            (let* ((encoder (java:jcall "newEncoder" (%host-charset name)))
                   (chars (java:jstatic "wrap" "java.nio.CharBuffer"
                                        (if (simple-string-p string)
                                            string
                                            (coerce string 'simple-string))))
                   (buffer (java:jcall "encode" encoder chars))
                   (length (java:jcall "limit" buffer))
                   (bytes (java:jstatic "copyOf" "java.util.Arrays"
                                        (java:jcall "array" buffer) length))
                   (octets (make-array length :element-type '(unsigned-byte 8)
                                              :nio-buffer (java:jstatic "wrap" "java.nio.ByteBuffer" bytes))))
              (if bom
                  (let ((out (make-array (+ (length bom) length)
                                         :element-type '(unsigned-byte 8))))
                    (replace out bom)
                    (replace out octets :start1 (length bom))
                    out)
                  octets))
          (java:java-exception () nil)))))

  (defun %host-octets-to-string (octets encoding)
    "OCTETS decoded by the JVM as ENCODING, or NIL (see above). Under
     BABEL-ENCODINGS:*SUPPRESS-CHARACTER-CODING-ERRORS* ill-formed input
     becomes U+FFFD here: Babel's fallback would cut code points past U+FFFF."
    (let ((name (%host-charset-name encoding :decode)))
      (when (and name (typep octets '(vector (unsigned-byte 8))))
        (handler-case
            (let ((decoder (java:jcall "newDecoder" (%host-charset name)))
                  (bytes (java:jnew-array-from-array "byte" octets)))
              (when babel-encodings:*suppress-character-coding-errors*
                (let ((replace (java:jfield "java.nio.charset.CodingErrorAction" "REPLACE")))
                  (java:jcall "onMalformedInput" decoder replace)
                  (java:jcall "onUnmappableCharacter" decoder replace)))
              (java:jcall "toString"
                          (java:jcall "decode" decoder
                                      (java:jstatic "wrap" "java.nio.ByteBuffer" bytes))))
          (java:java-exception () nil))))))

#-abcl
(progn
  (declaim (inline %host-string-to-octets %host-octets-to-string))
  (defun %host-string-to-octets (string encoding)
    (declare (ignore string encoding))
    nil)
  (defun %host-octets-to-string (octets encoding)
    (declare (ignore octets encoding))
    nil))
