(in-package #:encoding-protocol/tests)

;;; Transfer decoders on octet input (#48). tools/gen-qp-fixtures.py writes
;;; tests/fixtures/quoted-printable.sexp: RFC 2045 answers (by hand) beside
;;; Python quopri, binascii.a2b_qp and commons-codec, which disagree.

(defun qp-fixture ()
  (with-open-file (in (asdf:system-relative-pathname
                       "encoding-protocol" "tests/fixtures/quoted-printable.sexp")
                      :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*read-eval* nil)
            (*package* (find-package '#:encoding-protocol/tests)))
        (read in)))))

(defun qp-octets (list)
  (coerce list '(simple-array (unsigned-byte 8) (*))))

(defun qp-answer (input)
  "DECODE's octets for the octets INPUT, or :ERROR for ENCODING-DECODE-ERROR."
  (handler-case (coerce (decode (qp-octets input) :encoding :quoted-printable) 'list)
    (encoding-decode-error () :error)))

(deftest quoted-printable-matches-rfc-2045
  (dolist (entry (qp-fixture))
    (destructuring-bind (input rfc &rest references) entry
      (declare (ignore references))
      (ok (equal rfc (qp-answer input)) (format nil "~S" input))
      ;; The same text as a string decodes the same.
      (ok (equal rfc (handler-case
                         (coerce (decode (map 'string #'code-char input)
                                         :encoding :quoted-printable)
                                 'list)
                       (encoding-decode-error () :error)))
          (format nil "~S as a string" input)))))

(deftest quoted-printable-bad-escape-continue
  (ok (equal (list 61 90 90 97)
             (coerce (handler-bind ((encoding-decode-error #'continue))
                       (decode "=ZZ=61" :encoding :quoted-printable))
                     'list))
      "CONTINUE keeps the = as an octet"))

(deftest quoted-printable-non-octet-character
  (ok (signals (decode (coerce (list #\a (code-char 955)) 'string)
                       :encoding :quoted-printable)
               'encoding-decode-error)))

(deftest quoted-printable-linear-whitespace
  (let ((blanks (concatenate 'string "a" (make-string 200000 :initial-element #\Space) "b"))
        (start (get-internal-real-time)))
    (ok (= 200002 (length (decode blanks :encoding :quoted-printable))))
    (ok (< (- (get-internal-real-time) start) internal-time-units-per-second))))

(deftest-parametrize base-n-octet-input-over-7f
    ((encoding octets)
     :ids ("base64" "base64-vector-t" "base32" "base16")
     (:base64 (qp-octets '(81 #xC3 81 61)))
     (:base64 (vector 81 200 81 61))
     (:base32 (qp-octets '(77 #xFF 61 61 61 61 61 61)))
     (:base16 (qp-octets '(#x41 #xC3))))
  (ok (signals (decode octets :encoding encoding) 'encoding-decode-error)))

(deftest base64-octet-input-continue-skips-high-byte
  (ok (equalp (decode "QQ==" :encoding :base64)
              (handler-bind ((encoding-decode-error #'continue))
                (decode (qp-octets '(81 #xC3 81 61 61)) :encoding :base64)))))

(deftest transfer-decode-failures-are-encoding-errors
  (dolist (case (list (list :quoted-printable (qp-octets '(61 90 90)))
                      (list :quoted-printable (coerce (list #\a (code-char 955)) 'string))
                      (list :base64 (qp-octets '(81 #xC3 81 61)))
                      (list :base64 (coerce (list #\Q (code-char 955) #\Q #\=) 'string))
                      (list :base16 (qp-octets '(#x41 #xC3)))
                      (list :base32 (vector 300 1))))
    (destructuring-bind (encoding source) case
      (ok (eq :encoding-error
              (handler-case (progn (decode source :encoding encoding) :no-error)
                (encoding-error () :encoding-error)
                (error (e) (type-of e))))
          (format nil "~S ~S" encoding source)))))
