(in-package #:encoding-protocol/tests)

;;; LEB128 (#57): unsigned and signed, minimal on write, the WebAssembly
;;; bit-width rules on read (at most ceil(N/7) octets, unused bits of the last
;;; octet are zero / sign bits). Vectors from the DWARF 5 spec (7.6), Wikipedia
;;; and the wasm spec suite's binary-leb128.wast.

(defun oct (&rest octets)
  (make-array (length octets) :element-type '(unsigned-byte 8)
                              :initial-contents octets))

(defun octs (list) (apply #'oct list))

(defun leb-condition (thunk)
  "The condition THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (error (c) c)))

(defun as-list (vector) (coerce vector 'list))

;;; Encode

(deftest-parametrize uleb128-encode
    ((value octets)
     (0 '(0))
     (1 '(1))
     (127 '(127))
     (128 '(#x80 1))
     (300 '(#xAC 2))
     (16383 '(#xFF #x7F))
     (16384 '(#x80 #x80 1))
     (624485 '(#xE5 #x8E #x26))
     (#.(1- (expt 2 32)) '(#xFF #xFF #xFF #xFF #x0F))
     (#.(1- (expt 2 64)) '(#xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF 1)))
  (let ((out (encode-uleb128 value)))
    (ok (typep out '(vector (unsigned-byte 8))))
    (ok (equal (as-list out) octets))))

(deftest-parametrize sleb128-encode
    ((value octets)
     (0 '(0))
     (1 '(1))
     (-1 '(#x7F))
     (2 '(2))
     (-2 '(#x7E))
     (63 '(#x3F))
     (-64 '(#x40))
     (64 '(#xC0 0))
     (-65 '(#xBF #x7F))
     (127 '(#xFF 0))
     (-128 '(#x80 #x7F))
     (-123456 '(#xC0 #xBB #x78))
     (#.(- (expt 2 31)) '(#x80 #x80 #x80 #x80 #x78))
     (#.(1- (expt 2 31)) '(#xFF #xFF #xFF #xFF #x07))
     (#.(- (expt 2 63)) '(#x80 #x80 #x80 #x80 #x80 #x80 #x80 #x80 #x80 #x7F))
     (#.(1- (expt 2 63)) '(#xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF 0)))
  (let ((out (encode-sleb128 value)))
    (ok (typep out '(vector (unsigned-byte 8))))
    (ok (equal (as-list out) octets))))

(deftest leb128-encode-into
  (testing "INTO is appended to and returned"
    (let ((v (make-array 1 :element-type '(unsigned-byte 8) :adjustable t
                           :fill-pointer 1 :initial-element 9)))
      (ok (eq (encode-uleb128 300 :into v) v))
      (ok (eq (encode-sleb128 -65 :into v) v))
      (ok (equal (as-list v) '(9 #xAC 2 #xBF #x7F)))))
  (testing "a fresh vector has a fill pointer"
    (let ((v (encode-uleb128 5)))
      (ok (array-has-fill-pointer-p v))
      (ok (eq (encode-uleb128 1 :into v) v))
      (ok (equal (as-list v) '(5 1))))))

(deftest leb128-encode-range
  (testing "in range for BITS"
    (ok (equal (as-list (encode-uleb128 (1- (expt 2 32)) :bits 32))
               '(#xFF #xFF #xFF #xFF #x0F)))
    (ok (equal (as-list (encode-sleb128 (- (expt 2 32)) :bits 33))
               '(#x80 #x80 #x80 #x80 #x70)))
    (ok (equal (as-list (encode-sleb128 (1- (expt 2 32)) :bits 33))
               '(#xFF #xFF #xFF #xFF #x0F))))
  (testing "out of range is ENCODING-ENCODE-ERROR"
    (ok (signals (encode-uleb128 -1) 'encoding-encode-error))
    (ok (signals (encode-uleb128 (expt 2 32) :bits 32) 'encoding-encode-error))
    (ok (signals (encode-uleb128 256 :bits 8) 'encoding-encode-error))
    (ok (signals (encode-sleb128 (expt 2 31) :bits 32) 'encoding-encode-error))
    (ok (signals (encode-sleb128 (- -1 (expt 2 31)) :bits 32) 'encoding-encode-error))
    (ok (signals (encode-sleb128 (expt 2 32) :bits 33) 'encoding-encode-error))
    (ok (signals (encode-sleb128 128 :bits 8) 'encoding-encode-error)))
  (testing "nothing is appended on error"
    (let ((v (make-array 0 :element-type '(unsigned-byte 8) :adjustable t
                           :fill-pointer 0)))
      (ignore-errors (encode-uleb128 (expt 2 40) :bits 32 :into v))
      (ok (zerop (length v))))))

;;; Decode

(deftest-parametrize uleb128-decode
    ((octets start bits value next)
     ('(#xE5 #x8E #x26) 0 nil 624485 3)
     ('(#xE5 #x8E #x26) 0 32 624485 3)
     ('(9 9 #x80 1 7) 2 nil 128 4)
     ('(9 9 #x80 1 7) 4 32 7 5)
     ('(#x80 #x80 0) 0 32 0 3)
     ('(#xFF #xFF #xFF #xFF #x0F) 0 32 #.(1- (expt 2 32)) 5)
     ('(#x80 #x80 #x80 #x80 0) 0 32 0 5)
     ('(#xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF 1) 0 64 #.(1- (expt 2 64)) 10)
     ('(#x80 #x7F) 0 14 16256 2))
  (multiple-value-bind (v n) (decode-uleb128 (octs octets) start :bits bits)
    (ok (eql v value))
    (ok (eql n next))))

(deftest-parametrize sleb128-decode
    ((octets start bits value next)
     ('(#xC0 #xBB #x78) 0 nil -123456 3)
     ('(#x7F) 0 32 -1 1)
     ('(#xFF #x7F) 0 32 -1 2)
     ('(#xBF #x7F) 0 nil -65 2)
     ('(#xC0 0) 0 nil 64 2)
     ('(1 2 #x40 3) 2 32 -64 3)
     ('(#xFF #xFF #xFF #xFF #x7F) 0 32 -1 5)
     ('(#x80 #x80 #x80 #x80 #x78) 0 32 #.(- (expt 2 31)) 5)
     ('(#xFF #xFF #xFF #xFF #x07) 0 32 #.(1- (expt 2 31)) 5)
     ('(#x80 #x80 #x80 #x80 #x70) 0 33 #.(- (expt 2 32)) 5)
     ('(#xFF #xFF #xFF #xFF #x0F) 0 33 #.(1- (expt 2 32)) 5)
     ('(#x80 #x80 #x80 #x80 #x80 #x80 #x80 #x80 #x80 #x7F) 0 64 #.(- (expt 2 63)) 10)
     ('(#xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF 0) 0 64 #.(1- (expt 2 63)) 10))
  (multiple-value-bind (v n) (decode-sleb128 (octs octets) start :bits bits)
    (ok (eql v value))
    (ok (eql n next))))

(deftest leb128-decode-unbounded
  (testing "no BITS: any length"
    (let ((big (+ (expt 2 70) 12345)))
      (multiple-value-bind (v n) (decode-uleb128 (encode-uleb128 big) 0)
        (ok (eql v big))
        (ok (eql n 11)))
      (multiple-value-bind (v n) (decode-sleb128 (encode-sleb128 (- big)) 0)
        (ok (eql v (- big)))
        (ok (eql n 11))))
    (let ((padded (octs (append (make-list 19 :initial-element #x80) '(0)))))
      (ok (eql (decode-uleb128 padded 0) 0))
      (ok (eql (nth-value 1 (decode-sleb128 padded 0)) 20))))
  (testing "END bounds the input"
    (multiple-value-bind (v n) (decode-uleb128 (oct 5 6 7) 1 :end 2)
      (ok (eql v 6))
      (ok (eql n 2))))
  (testing "a non-simple octet vector"
    (let ((v (encode-uleb128 624485)))
      (ok (eql (decode-uleb128 v 0) 624485)))))

(deftest-parametrize leb128-too-long
    ((signed octets start bits)
     (nil '(#x80 #x80 #x80 #x80 #x80 0) 0 32)
     (nil '(7 7 7 #x80 #x80 #x80 #x80 #x80 #x80 0) 3 32)
     (nil '(#xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF #x81 0) 0 64)
     (nil '(#x80 0) 0 7)
     (t '(#xFF #xFF #xFF #xFF #xFF #x7F) 0 32)
     (t '(#x80 #x80 #x80 #x80 #x80 #x80 #x80 #x80 #x80 #x80 #x7F) 0 64)
     (t '(#x80 #x80 #x80 #x80 #x80 0) 0 33))
  (let ((c (leb-condition (lambda ()
                            (if signed
                                (decode-sleb128 (octs octets) start :bits bits)
                                (decode-uleb128 (octs octets) start :bits bits))))))
    (ok (typep c 'leb128-too-long))
    (ok (typep c 'leb128-decode-error))
    (ok (typep c 'encoding-decode-error))
    (ok (not (typep c 'leb128-too-large)))
    (ok (eql (and c (leb128-decode-error-position c)) start))
    (ok (eql (and c (leb128-decode-error-bits c)) bits))))

(deftest-parametrize leb128-too-large
    ((signed octets start bits)
     (nil '(#xFF #xFF #xFF #xFF #x1F) 0 32)
     (nil '(#x80 #x80 #x80 #x80 #x70) 0 32)
     (nil '(#x80 #x80 #x80 #x80 #x10) 0 32)
     (nil '(1 #xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF 2) 1 64)
     (nil '(#x80 #x02) 0 8)
     (t '(#xFF #xFF #xFF #xFF #x4F) 0 32)
     (t '(#x80 #x80 #x80 #x80 #x70) 0 32)
     (t '(#x80 #x80 #x80 #x80 #x08) 0 32)
     (t '(#xFF #xFF #xFF #xFF #x3F) 0 32)
     (t '(#x80 #x80 #x80 #x80 #x50) 0 33)
     (t '(#x80 #x80 #x80 #x80 #x80 #x80 #x80 #x80 #x80 #x01) 0 64)
     (t '(#xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF #x7E) 0 64)
     (t '(9 #x80 #x01) 1 8))
  (let ((c (leb-condition (lambda ()
                            (if signed
                                (decode-sleb128 (octs octets) start :bits bits)
                                (decode-uleb128 (octs octets) start :bits bits))))))
    (ok (typep c 'leb128-too-large))
    (ok (typep c 'leb128-decode-error))
    (ok (typep c 'encoding-decode-error))
    (ok (not (typep c 'leb128-too-long)))
    (ok (eql (and c (leb128-decode-error-position c)) start))
    (ok (eql (and c (leb128-decode-error-bits c)) bits))))

(deftest-parametrize leb128-truncated
    ((signed octets start end bits)
     (nil '(#x80) 0 nil nil)
     (nil '(#x80) 0 nil 32)
     (nil '(5 5 #x80 #x80) 2 nil 32)
     (nil '(1 2) 2 nil nil)
     (nil '(#x80 1) 0 1 nil)
     (nil '(#x80 #x80 #x80) 0 nil 32)
     (t '(#xFF) 0 nil nil)
     (t '() 0 nil 32)
     (t '(#xC0 #xBB #x78) 0 2 nil))
  (let ((c (leb-condition
            (lambda ()
              (let ((v (octs octets)))
                (if signed
                    (decode-sleb128 v start :bits bits :end (or end (length v)))
                    (decode-uleb128 v start :bits bits :end (or end (length v)))))))))
    (ok (typep c 'leb128-truncated))
    (ok (typep c 'leb128-decode-error))
    (ok (typep c 'encoding-truncated-input))
    (ok (not (typep c 'leb128-too-long)))
    (ok (eql (and c (leb128-decode-error-position c)) start))
    (ok (eql (and c (encoding-truncated-input-position c)) start))
    (ok (eql (and c (leb128-decode-error-bits c)) bits))))

;;; Round trip and minimal length

(defun minimal-uleb-length (n) (max 1 (ceiling (integer-length n) 7)))
(defun minimal-sleb-length (n) (ceiling (1+ (integer-length n)) 7))

(deftest leb128-round-trip
  (let ((*random-state* (make-random-state t)))
    (dolist (bits '(7 8 32 33 64 nil))
      (let ((fails 0))
        (dotimes (i 300)
          (let* ((width (or bits (1+ (random 200))))
                 (u (random (expt 2 width)))
                 (s (- (random (expt 2 width)) (expt 2 (1- width))))
                 (ue (encode-uleb128 u :bits bits))
                 (se (encode-sleb128 s :bits bits)))
            (unless (and (= (length ue) (minimal-uleb-length u))
                         (= (length se) (minimal-sleb-length s))
                         (equal (multiple-value-list (decode-uleb128 ue 0 :bits bits))
                                (list u (length ue)))
                         (equal (multiple-value-list (decode-sleb128 se 0 :bits bits))
                                (list s (length se))))
              (incf fails))))
        (ok (zerop fails) (format nil "round trip, bits ~A" bits))))))
