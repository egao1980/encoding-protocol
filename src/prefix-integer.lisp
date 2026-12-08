(in-package #:encoding-protocol)

;;; RFC 7541 §5.1 prefixed integers, used unchanged by QPACK (RFC 9204 §4.1.1).
;;; The value starts in the low PREFIX-BITS bits of an octet whose high bits
;;; belong to the caller (FLAGS); larger values continue in 7-bit groups.

(defconstant +prefix-integer-limit+ (1- (expt 2 62))
  "Largest value DECODE-PREFIX-INTEGER accepts by default: QPACK decoders must
   handle 62 bits (RFC 9204 §4.1.1).")

(defun %octet-buffer (&optional (size 64))
  "Empty adjustable octet vector with a fill pointer, as ENCODE-PREFIX-INTEGER
   and the HPACK / QPACK encoders fill it."
  (make-array size :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))

(defun encode-prefix-integer (value prefix-bits &key (flags 0) into)
  "Append VALUE as an RFC 7541 §5.1 integer with a PREFIX-BITS prefix (1-8).
   FLAGS fills the octet's high bits. INTO is an octet vector with a fill
   pointer (a fresh one when NIL); returns it."
  (check-type value (integer 0))
  (check-type prefix-bits (integer 1 8))
  (check-type flags (unsigned-byte 8))
  (let ((out (or into (%octet-buffer 8)))
        (max-prefix (1- (ash 1 prefix-bits))))
    (cond
      ((< value max-prefix)
       (vector-push-extend (logior flags value) out))
      (t
       (vector-push-extend (logior flags max-prefix) out)
       (loop with rest = (- value max-prefix)
             while (>= rest 128)
             do (vector-push-extend (logior 128 (ldb (byte 7 0) rest)) out)
                (setf rest (ash rest -7))
             finally (vector-push-extend rest out))))
    out))

(defun decode-prefix-integer (octets start prefix-bits
                              &key (end (length octets)) (limit +prefix-integer-limit+))
  "Read an RFC 7541 §5.1 integer with a PREFIX-BITS prefix from OCTETS at START.
   Returns the value and the index after it. Input ending inside the integer
   signals ENCODING-TRUNCATED-INPUT. A value above LIMIT, or more continuation
   octets than LIMIT needs, signals ENCODING-DECODE-ERROR."
  (declare (type (integer 1 8) prefix-bits)
           (type fixnum start end))
  (when (>= start end)
    (error 'encoding-truncated-input :position start
                                     :message "prefixed integer: no octets"))
  (let* ((max-prefix (1- (ash 1 prefix-bits)))
         (value (logand (aref octets start) max-prefix))
         (max-shift (* 7 (ceiling (integer-length limit) 7))))
    (when (< value max-prefix)
      (return-from decode-prefix-integer (values value (1+ start))))
    (loop for i from (1+ start)
          for shift from 0 by 7
          do (when (>= i end)
               (error 'encoding-truncated-input :position start
                                                :message "prefixed integer: truncated"))
             (when (> shift max-shift)
               (error 'encoding-decode-error
                      :message "prefixed integer: too many continuation octets"))
             (let ((octet (aref octets i)))
               (incf value (ash (logand octet 127) shift))
               (when (> value limit)
                 (error 'encoding-decode-error
                        :message (format nil "prefixed integer above ~D" limit)))
               (unless (logbitp 7 octet)
                 (return (values value (1+ i))))))))
