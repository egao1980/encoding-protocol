(in-package #:encoding-protocol)

;;; GB2312 and GBK (issue #8): system encoding-protocol/gb18030, loaded on
;;; first use. Each is Python's codec of that name, exactly: gb2312 (EUC-CN)
;;; is not gbk, and gbk is not the two-byte part of gb18030. Tables:
;;; gb2312-table.lisp, gbk-table.lisp, from tools/gen-charsets.py.
;;;
;;; GBK is registered with Babel as :GBK-PYTHON: Babel has its own :GBK (a
;;; different table) and keeps it. *BABEL-CHARSET-NAMES* maps the name.

(defparameter *gb2312* (make-multibyte-charset :gb2312 *gb2312-table*))

(define-multibyte-charset :gb2312
    (:max-units-per-char 2
     :documentation "GB2312 (EUC-CN): Simplified Chinese (Python gb2312).")
  :charset *gb2312*)

(defparameter *gbk* (make-multibyte-charset :gbk-python *gbk-table*))

(define-multibyte-charset :gbk-python
    (:max-units-per-char 2
     :documentation "GBK / CP936: Simplified Chinese, a superset of GB2312 (Python
   gbk). ENCODE / DECODE name it :GBK.")
  :charset *gbk*)

(register-babel-charsets :gb2312 :gbk-python)
