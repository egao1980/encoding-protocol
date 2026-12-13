(in-package #:encoding-protocol)

;;; Host fast path for :utf-8, :latin-1 and :ascii text (#28). On ABCL
;;; Babel's generic coders cost ~5 us per character to encode and ~10 us per
;;; octet to decode; java.nio.charset does the same work inside the JVM.
;;; Both functions give NIL when there is no fast path for ENCODING or the
;;; input is not well formed (a lone surrogate, an unmappable character, an
;;; ill-formed octet sequence): the caller then goes through Babel, which
;;; encodes, decodes or reports the error as before.
;;;
;;; ABCL strings are UTF-16: a character past U+FFFF is a surrogate pair.
;;; Java encodes the pair as one 4-octet UTF-8 sequence and decodes such a
;;; sequence back to the pair, where Babel wrote CESU-8 and dropped bits.

(declaim (inline %host-charset-name))
(defun %host-charset-name (encoding)
  "The JVM charset name for the Babel ENCODING when it has a fast path."
  (case encoding
    (:utf-8 "UTF-8")
    ((:latin-1 :latin1 :iso-8859-1) "ISO-8859-1")
    ((:ascii :us-ascii) "US-ASCII")))

#+abcl
(progn
  (defun %host-charset (name)
    (java:jstatic "forName" "java.nio.charset.Charset" name))

  (defun %host-string-to-octets (string encoding)
    "STRING encoded by the JVM as ENCODING, or NIL (see above)."
    (let ((name (%host-charset-name encoding)))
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
                                        (java:jcall "array" buffer) length)))
              (make-array length :element-type '(unsigned-byte 8)
                                 :nio-buffer (java:jstatic "wrap" "java.nio.ByteBuffer" bytes)))
          (java:java-exception () nil)))))

  (defun %host-octets-to-string (octets encoding)
    "OCTETS decoded by the JVM as ENCODING, or NIL (see above)."
    (let ((name (%host-charset-name encoding)))
      (when (and name (typep octets '(vector (unsigned-byte 8))))
        (handler-case
            (let ((decoder (java:jcall "newDecoder" (%host-charset name)))
                  (bytes (java:jnew-array-from-array "byte" octets)))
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
