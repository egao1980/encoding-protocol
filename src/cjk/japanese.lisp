(in-package #:encoding-protocol)

;;; Shift_JIS, CP932 and EUC-JP (issue #8): system encoding-protocol/iso-2022-jp,
;;; loaded on first use. Each is Python's codec of that name, exactly:
;;; shift_jis is not cp932 (Windows-31J). Tables: shift-jis-table.lisp,
;;; cp932-table.lisp, euc-jp-table.lisp, from tools/gen-charsets.py.
;;;
;;; Single octets (half-width katakana; CP932 also 80, A0, FD-FF) decode
;;; through a 128-entry table and encode through one-octet overrides of the
;;; two-byte table. EUC-JP's 8E + katakana are rows of its two-byte table;
;;; JIS X 0212 after 8F has its own table.
;;;
;;; CP932 is registered with Babel as :CP932-PYTHON: Babel has its own :CP932
;;; (a different table) and keeps it. *BABEL-CHARSET-NAMES* maps the name.

(defun %single-octet-decoder (single)
  "DECODE-EXTRA for a charset whose octets #x80-#xFF in SINGLE (a one-byte
   CODE-TABLE) stand alone; other octets go to the two-byte table."
  (declare (type code-table single))
  (lambda (charset get i end buffer)
    (declare (ignore charset end buffer) (function get) (fixnum i))
    (let ((code (aref (code-table-data single) (- (funcall get i) #x80))))
      (and (plusp code) (values code (1+ i))))))

(defparameter *shift-jis*
  (make-multibyte-charset :shift-jis *shift-jis-table*
                          :decode-extra (%single-octet-decoder *shift-jis-single-table*)))

(define-multibyte-charset :shift-jis
    (:max-units-per-char 2
     :documentation "Shift_JIS: JIS X 0208 and half-width katakana (Python shift_jis).")
  :charset *shift-jis*)

(defparameter *cp932*
  (make-multibyte-charset :cp932-python *cp932-table*
                          :decode-extra (%single-octet-decoder *cp932-single-table*)))

(define-multibyte-charset :cp932-python
    (:max-units-per-char 2
     :documentation "CP932 / Windows-31J: Shift_JIS with the NEC and IBM
   extensions (Python cp932). ENCODE / DECODE name it :CP932.")
  :charset *cp932*)

(defun %euc-jp-decode-0212 (charset get i end buffer)
  "DECODE-EXTRA for EUC-JP: 8F + two octets of JIS X 0212."
  (declare (function get) (fixnum i end))
  (when (= (funcall get i) #x8f)
    (let ((name (multibyte-charset-name charset)))
      (if (>= (+ i 2) end)
          (let ((lead (and (< (1+ i) end) (funcall get (1+ i)))))
            (if (and lead (not (%lead-row-p *jisx0212-table* lead)))
                (values (%decode-failure (vector #x8f lead) name buffer i)
                        (if (< lead #x80) (1+ i) end))
                (values (%decode-failure (vector #x8f) name buffer i
                                         'babel-encodings:end-of-input-in-character)
                        end)))
          (let* ((lead (funcall get (1+ i)))
                 (trail (funcall get (+ i 2)))
                 (code (code-table-ref *jisx0212-table* lead trail)))
            (if code
                (values code (+ i 3))
                (values (%decode-failure (vector #x8f lead trail) name buffer i)
                        ;; An ASCII octet starts the next character.
                        (cond ((< lead #x80) (1+ i))
                              ((< trail #x80) (+ i 2))
                              (t (+ i 3))))))))))

(defun %euc-jp-encode-0212 (charset code emit)
  "ENCODE-EXTRA for EUC-JP: 8F + JIS X 0212 for CODE, when it has one."
  (declare (ignore charset) (function emit))
  (let ((packed (code-table-encoding *jisx0212-table* code)))
    (when packed
      (funcall emit #x8f)
      (%emit-packed packed emit)
      t)))

(defparameter *euc-jp*
  (make-multibyte-charset :euc-jp *euc-jp-table*
                          :decode-extra #'%euc-jp-decode-0212
                          :encode-extra #'%euc-jp-encode-0212))

(define-multibyte-charset :euc-jp
    (:max-units-per-char 3
     :documentation "EUC-JP: JIS X 0208, half-width katakana (8E) and JIS X 0212
   (8F) (Python euc_jp).")
  :charset *euc-jp*)

(register-babel-charsets :shift-jis :cp932-python :euc-jp)
