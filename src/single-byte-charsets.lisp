(in-package #:encoding-protocol)

;;; Single-byte charsets Babel lacks (issue #7). Tables: single-byte-tables.lisp.

(defmacro define-single-byte-charsets (&body charsets)
  "Define each (name table aliases documentation) entry, then register them together."
  `(progn
     ,@(loop for (name table aliases doc) in charsets
             collect `(define-single-byte-charset ,name ,table
                        (:aliases ,aliases :documentation ,doc)))
     (register-babel-charsets ,@(mapcar #'first charsets))))

(define-single-byte-charsets
    (:cp1250 *cp1250-table* (:windows-1250)
             "Windows-1250: Central European (Python cp1250).")
    (:cp1253 *cp1253-table* (:windows-1253)
             "Windows-1253: Greek (Python cp1253).")
  (:cp1254 *cp1254-table* (:windows-1254)
           "Windows-1254: Turkish (Python cp1254).")
  (:cp1255 *cp1255-table* (:windows-1255)
           "Windows-1255: Hebrew (Python cp1255).")
  (:cp1256 *cp1256-table* (:windows-1256)
           "Windows-1256: Arabic (Python cp1256).")
  (:cp1257 *cp1257-table* (:windows-1257)
           "Windows-1257: Baltic (Python cp1257).")
  (:cp1258 *cp1258-table* (:windows-1258)
           "Windows-1258: Vietnamese, without composition (Python cp1258).")
  (:cp437 *cp437-table* (:ibm437)
          "IBM PC code page 437 for legacy ZIP names (Python cp437).")
  (:cp866 *cp866-table* (:ibm866)
          "IBM / DOS code page 866: Cyrillic (Python cp866).")
  (:mac-roman *mac-roman-table* (:macintosh)
              "Mac OS Roman (Python mac_roman).")
  (:tis-620 *tis-620-table* ()
            "TIS-620: Thai (Python tis_620).")
  (:cp874 *cp874-table* (:windows-874)
          "Windows-874: Thai (Python cp874)."))
