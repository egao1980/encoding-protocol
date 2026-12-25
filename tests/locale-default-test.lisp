(in-package #:encoding-protocol/tests)

;;; Issue #84: defaults from the current locale (locale-protocol 0.2.0
;;; parameters :ENCODING and :LINE-END). MAKE-TEXT-STREAM takes both when the
;;; caller leaves them out or passes NIL, read when the stream is made. String
;;; codecs (ENCODE, DECODE, ...) stay UTF-8: a caller who wants the locale
;;; passes (stack-locale:locale-parameter :encoding) itself.

(defmacro with-test-locale ((&rest parameters) &body body)
  `(stack-locale:with-locale-parameters (,@parameters) ,@body))

(deftest locale-text-stream-encoding-default
  ;; Left out, the encoding is the locale's, resolved to the canonical keyword.
  (with-test-locale (:encoding :windows-1251 :line-end :lf)
    (let ((s (make-text-stream (octet-stream #xc0 #xe0))))
      (ok (eq :cp1251 (text-stream-encoding s)))
      (ok (string= (coerce (list (code-char #x410) (code-char #x430)) 'string)
                   (read-line s nil)))))
  (with-test-locale (:encoding :iso-8859-15 :line-end :lf)
    (ok (eq :iso-8859-15 (text-stream-encoding (make-text-stream (octet-stream))))))
  (with-test-locale (:encoding :utf-8 :line-end :lf)
    (ok (eq :utf-8 (text-stream-encoding (make-text-stream (octet-stream)))))))

(deftest locale-text-stream-explicit-wins
  ;; An explicit :ENCODING / :LINE-END is used as given.
  (with-test-locale (:encoding :windows-1251 :line-end :crlf)
    (let* ((binary (octet-stream))
           (s (make-text-stream binary :encoding :iso-8859-1 :line-end :lf)))
      (ok (eq :iso-8859-1 (text-stream-encoding s)))
      (write-line "a" s)
      (finish-output s)
      (ok (equal '(97 10) (written binary))))))

(deftest locale-text-stream-line-end-default
  ;; Left out, the line end is the locale's.
  (with-test-locale (:encoding :iso-8859-1 :line-end :crlf)
    (let* ((binary (octet-stream))
           (s (make-text-stream binary)))
      (write-line "a" s)
      (finish-output s)
      (ok (equal '(97 13 10) (written binary)))))
  (with-test-locale (:encoding :iso-8859-1 :line-end :lf)
    (let* ((binary (octet-stream))
           (s (make-text-stream binary)))
      (write-line "a" s)
      (finish-output s)
      (ok (equal '(97 10) (written binary)))))
  (with-test-locale (:encoding :iso-8859-1 :line-end :crlf)
    (ok (string= "a" (read-line (make-text-stream (octet-stream 97 13 10 98)))))))

(deftest locale-text-stream-nil-is-default
  ;; NIL for either argument means the same as leaving it out.
  (with-test-locale (:encoding :windows-1251 :line-end :crlf)
    (let* ((binary (octet-stream))
           (s (make-text-stream binary :encoding nil :line-end nil)))
      (ok (eq :cp1251 (text-stream-encoding s)))
      (write-line (string (code-char #x410)) s)
      (finish-output s)
      (ok (equal '(#xc0 13 10) (written binary))))))

(deftest locale-text-stream-read-at-creation
  ;; The locale is read when the stream is made; it keeps that encoding and
  ;; line end after the binding ends.
  (let* ((binary (octet-stream))
         (s (with-test-locale (:encoding :windows-1251 :line-end :crlf)
              (make-text-stream binary))))
    (with-test-locale (:encoding :utf-8 :line-end :lf)
      (ok (eq :cp1251 (text-stream-encoding s)))
      (write-line (string (code-char #x410)) s)
      (finish-output s)
      (ok (equal '(#xc0 13 10) (written binary))))))

(deftest locale-text-stream-unknown-encoding
  ;; A locale encoding the library does not know signals as the same name
  ;; given explicitly. *ENCODING* plays no part in text streams.
  (with-test-locale (:encoding :x-no-such-charset :line-end :lf)
    (ok (signals (make-text-stream (octet-stream)) 'encoding-unknown-encoding)))
  (with-test-locale (:encoding :big5-hkscs :line-end :lf)
    (ok (signals (make-text-stream (octet-stream)) 'encoding-unknown-encoding)))
  (with-test-locale (:encoding :iso-8859-1 :line-end :lf)
    (let ((*encoding* :cp1251))
      (ok (eq :iso-8859-1 (text-stream-encoding (make-text-stream (octet-stream))))))))

(deftest locale-codecs-stay-utf-8
  ;; ENCODE / DECODE / DECODE-OCTETS / INCOMPLETE-TAIL-LENGTH without
  ;; :ENCODING stay UTF-8 whatever the locale says (passes before and after).
  (with-test-locale (:encoding :windows-1251 :line-end :crlf)
    (ok (equalp (octets-of #xd0 #x90) (encode (string (code-char #x410)))))
    (ok (string= (string (code-char #x410)) (decode (octets-of #xd0 #x90))))
    (ok (string= (string (code-char #x410)) (decode-octets (octets-of #xd0 #x90))))
    (ok (eql 1 (incomplete-tail-length (octets-of #x61 #xd0))))))
