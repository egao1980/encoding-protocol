(in-package #:encoding-protocol/tests)

;;; :utf-8, :latin-1 and :ascii text at bulk sizes (#28). On ABCL these go
;;; through java.nio.charset; Babel took ~4.6 µs/char to encode and ~9.5
;;; µs/byte to decode there. Bounds are loose: a regression is 10x, not 2x.

(defun seconds-for (thunk)
  (let ((start (get-internal-real-time)))
    (funcall thunk)
    (/ (- (get-internal-real-time) start) internal-time-units-per-second)))

(defparameter *bulk-chars* 3000000)

(deftest-parametrize bulk-text-round-trip-is-fast
  ((encoding) (:utf-8) (:latin-1) (:ascii))
  (let* ((string (make-string *bulk-chars* :initial-element #\a))
         (octets nil)
         (back nil))
    (ok (< (seconds-for (lambda () (setf octets (encode string :encoding encoding)))) 5)
        "encode 3M chars in under 5 s")
    (ok (= *bulk-chars* (length octets)))
    (ok (typep octets '(simple-array (unsigned-byte 8) (*))))
    (ok (< (seconds-for (lambda () (setf back (decode octets :encoding encoding)))) 5)
        "decode 3M octets in under 5 s")
    (ok (string= string back))))

(deftest text-fast-path-octets
  (let ((mixed (coerce (list #\h (code-char #xE9) #\l (code-char #x20AC)) 'string)))
    (ok (equalp #(104 195 169 108 226 130 172) (encode mixed)))
    (ok (string= mixed (decode (octets 104 195 169 108 226 130 172))))
    (ok (equalp #(104 233 108) (encode (subseq mixed 0 3) :encoding :latin-1)))
    (ok (string= (subseq mixed 0 3) (decode (octets 104 233 108) :encoding :latin-1)))
    (ok (equalp #(104 105) (encode "hi" :encoding :ascii)))))

(deftest text-fast-path-non-simple-arguments
  (let ((string (make-array 3 :element-type 'character :fill-pointer 2
                              :initial-contents "abc"))
        (octets (make-array 3 :element-type '(unsigned-byte 8) :adjustable t
                              :fill-pointer 2 :initial-contents '(104 105 106))))
    (ok (equalp #(97 98) (encode string)))
    (ok (string= "hi" (decode octets)))
    (ok (string= "hi" (decode (vector 104 105))))))

(deftest text-fast-path-errors-match-babel
  (ok (signals (encode (string (code-char #x20AC)) :encoding :latin-1)
          'encoding-transcode-error))
  (ok (search "index 1" (handler-case (encode (coerce (list #\a (code-char #xE9)) 'string)
                                              :encoding :ascii)
                         (encoding-transcode-error (e) (princ-to-string e)))))
  (ok (signals (decode (octets #xFF #xFE)) 'encoding-transcode-error))
  (ok (signals (decode (octets #xC3)) 'encoding-transcode-error)))

(deftest utf-8-supplementary-round-trip
  ;; U+1F600: one character where CHAR-CODE-LIMIT allows, a UTF-16
  ;; surrogate pair on ABCL. Either way the octets come back unchanged.
  (let ((octets (octets #xF0 #x9F #x98 #x80)))
    (ok (equalp octets (encode (decode octets))))))
