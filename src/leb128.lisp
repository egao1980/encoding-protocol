(in-package #:encoding-protocol)

;;; LEB128 (DWARF 5 section 7.6, WebAssembly binary format section 5.2.2):
;;; unsigned and signed little-endian base-128 integers. Encoders write the
;;; minimal form. Decoders with BITS follow the WebAssembly rules: at most
;;; ceiling(BITS/7) octets, and the unused bits of the last octet are zero
;;; (unsigned) or copies of the sign bit (signed). Those unused-bit rules are
;;; checked as a range check on the decoded value (%LEB128-FITS-P): once at
;;; most ceiling(BITS/7) octets are read, "the unused bits are zero / sign
;;; copies" holds exactly when the value is an (unsigned-byte BITS) /
;;; (signed-byte BITS). Encoder and decoder share that one predicate.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +leb128-fast-octets+
    (floor (1- (integer-length most-positive-fixnum)) 7)
    "Most octets a bounded decode reads with fixnum arithmetic: the value, the
   sign-extension term and 2^BITS all stay below 2^(7n) <= most-positive-fixnum.
   8 (BITS <= 56) on 64-bit SBCL.")
  (deftype %leb128-fast-bits ()
    "BITS on the fixnum decode path."
    `(integer 1 ,(* 7 +leb128-fast-octets+)))
  (deftype %leb128-fast-shift ()
    "Bit offset on the fixnum decode path."
    `(integer 0 ,(* 7 +leb128-fast-octets+))))

(declaim (inline %leb128-fits-p))
(defun %leb128-fits-p (value bits signed)
  "True when VALUE is representable: (signed-byte BITS) / (unsigned-byte BITS),
   any integer (signed) or any non-negative one (unsigned) when BITS is NIL."
  (cond ((null bits) (or signed (>= value 0)))
        (signed (let ((half (ash 1 (1- bits))))
                  (and (>= value (- half)) (< value half))))
        (t (and (>= value 0) (< value (ash 1 bits))))))

(defun %leb128-range-error (value bits signed)
  (error 'encoding-encode-error
         :message (format nil "~:[unsigned~;signed~] LEB128: ~D out of range~@[ for ~D bits~]"
                          signed value bits)))

(defun %leb128-decode-fail (type start bits signed)
  (error type :position start :bits bits
              :message (format nil "~:[unsigned~;signed~] LEB128~@[ (~D bits)~]: ~A"
                               signed bits
                               (ecase type
                                 (leb128-truncated "input ends inside the integer")
                                 (leb128-too-long "more octets than the width allows")
                                 (leb128-too-large "value out of range")))))

(defmacro %leb128-emit (value out signed)
  "Append VALUE to OUT in minimal LEB128 form."
  `(loop (let ((group (ldb (byte 7 0) ,value)))
           (setf ,value (ash ,value -7))
           (if ,(if signed
                    `(if (logbitp 6 group) (= ,value -1) (zerop ,value))
                    `(zerop ,value))
               (return (vector-push-extend group ,out))
               (vector-push-extend (logior #x80 group) ,out)))))

(defun %encode-leb128 (value bits signed into)
  (check-type value integer)
  (check-type bits (or null (integer 1)))
  (unless (%leb128-fits-p value bits signed)
    (%leb128-range-error value bits signed))
  (let ((out (or into (%octet-buffer 16)))
        (v value))
    (typecase v
      (fixnum
       (locally (declare (type fixnum v) (optimize speed))
         (if signed (%leb128-emit v out t) (%leb128-emit v out nil))))
      (t
       (if signed (%leb128-emit v out t) (%leb128-emit v out nil))))
    out))

(defun encode-uleb128 (value &key bits into)
  "Append VALUE as a minimal unsigned LEB128 to INTO (an octet vector with a fill
   pointer; a fresh one when NIL) and return it. VALUE must be non-negative and,
   with BITS, below 2^BITS; otherwise ENCODING-ENCODE-ERROR, and nothing is
   appended."
  (%encode-leb128 value bits nil into))

(defun encode-sleb128 (value &key bits into)
  "Append VALUE as a minimal signed LEB128 to INTO (an octet vector with a fill
   pointer; a fresh one when NIL) and return it. With BITS, VALUE must be a
   (signed-byte BITS); otherwise ENCODING-ENCODE-ERROR, and nothing is appended."
  (%encode-leb128 value bits t into))

(defmacro %leb128-scan (acc-type shift-type octets start end bits limit signed)
  "Decode loop body. ACC-TYPE is FIXNUM and SHIFT-TYPE bounded on the fast path."
  `(let ((acc 0) (shift 0))
     (declare (type ,acc-type acc) (type ,shift-type shift))
     (loop for i of-type fixnum from ,start
           for k of-type fixnum from 0
           do (when (>= i ,end)
                (%leb128-decode-fail 'leb128-truncated ,start ,bits ,signed))
              (let ((octet (aref ,octets i)))
                (declare (type (unsigned-byte 8) octet))
                (setf acc (logior acc (the ,acc-type (ash (logand octet 127) shift))))
                (incf shift 7)
                (cond ((logbitp 7 octet)
                       (when (and ,limit (= k (1- (the fixnum ,limit))))
                         (%leb128-decode-fail 'leb128-too-long ,start ,bits ,signed)))
                      (t
                       (when (and ,signed (logbitp 6 octet))
                         (setf acc (- acc (the ,acc-type (ash 1 shift)))))
                       (unless (%leb128-fits-p acc ,bits ,signed)
                         (%leb128-decode-fail 'leb128-too-large ,start ,bits ,signed))
                       (return (values acc (1+ i)))))))))

(declaim (inline %decode-leb128))
(defun %decode-leb128 (octets start end bits signed)
  (check-type octets (vector (unsigned-byte 8)))
  (check-type bits (or null (integer 1)))
  (let ((end (or end (length octets)))
        (limit (and bits (ceiling bits 7))))
    (check-type start (integer 0))
    (%check-octet-range 0 end (length octets))
    (if (and limit (<= limit +leb128-fast-octets+))
        (locally (declare (optimize speed) (type fixnum start end)
                          (type %leb128-fast-bits bits))
          (typecase octets
            ((simple-array (unsigned-byte 8) (*))
             (%leb128-scan fixnum %leb128-fast-shift octets start end bits limit signed))
            (t (%leb128-scan fixnum %leb128-fast-shift octets start end bits limit signed))))
        (%leb128-scan integer fixnum octets start end bits limit signed))))

(defun decode-uleb128 (octets start &key end bits)
  "Read an unsigned LEB128 from OCTETS (any (vector (unsigned-byte 8))) at START,
   before END (default: its length). Returns the integer and the index after it.
   BITS NIL reads any length. With BITS: at most ceiling(BITS/7) octets
   (else LEB128-TOO-LONG) and the value below 2^BITS (else LEB128-TOO-LARGE).
   Input ending inside the integer signals LEB128-TRUNCATED."
  (%decode-leb128 octets start end bits nil))

(defun decode-sleb128 (octets start &key end bits)
  "Read a signed LEB128 from OCTETS (any (vector (unsigned-byte 8))) at START,
   before END (default: its length). Returns the integer and the index after it.
   BITS NIL reads any length. With BITS: at most ceiling(BITS/7) octets
   (else LEB128-TOO-LONG) and the value a (signed-byte BITS) (else
   LEB128-TOO-LARGE). Input ending inside the integer signals LEB128-TRUNCATED."
  (%decode-leb128 octets start end bits t))
