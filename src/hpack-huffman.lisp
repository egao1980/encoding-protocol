(in-package #:encoding-protocol)

;;; RFC 7541 Appendix B static Huffman code, shared by HPACK and QPACK
;;; (RFC 9204 §4.1.2). The code maps octets to octets; a string argument stands
;;; for its ISO-8859-1 octets, as HTTP field values are octets.
;;;
;;; Decoding walks the code tree a nibble at a time: +HUFFMAN-NEXT+ gives the
;;; node after a nibble, +HUFFMAN-EMIT+ the octet completed on the way (codes are
;;; at least 5 bits, so one at most), -1 for none or -2 for EOS.

(declaim (type (simple-array t (257)) +hpack-huffman-codes+))

(defun %huffman-tree ()
  "Children of the code tree's internal nodes: (values ZERO ONE COUNT). A child
   is a node index, or -(OCTET + 1) for a leaf (OCTET 256 is EOS)."
  (let ((zero (make-array 256 :initial-element nil))
        (one (make-array 256 :initial-element nil))
        (count 1))
    (loop for symbol from 0 to 256
          for (code . length) = (aref +hpack-huffman-codes+ symbol)
          do (let ((node 0))
               (loop for bit from (1- length) downto 1
                     for children = (if (logbitp bit code) one zero)
                     do (setf node (or (aref children node)
                                       (prog1 (setf (aref children node) count)
                                         (incf count)))))
               (setf (aref (if (logbitp 0 code) one zero) node) (- (1+ symbol)))))
    (values zero one count)))

(defun %huffman-decode-tables ()
  (multiple-value-bind (zero one count) (%huffman-tree)
    (let ((next (make-array (* count 16) :element-type 'fixnum))
          (emit (make-array (* count 16) :element-type 'fixnum))
          (accept (make-array count :element-type 'bit :initial-element 0)))
      ;; End of input is fine at the root or after up to 7 one bits from it:
      ;; that is padding with the EOS prefix.
      (loop for node = 0 then (aref one node)
            repeat 8
            do (setf (aref accept node) 1))
      (dotimes (node count)
        (dotimes (nibble 16)
          (let ((at node) (out -1))
            (loop for bit from 3 downto 0
                  for child = (aref (if (logbitp bit nibble) one zero) at)
                  do (cond ((>= child 0) (setf at child))
                           ((= child -257) (setf out -2) (return))
                           (t (setf out (- (1+ child)) at 0))))
            (setf (aref next (+ (* node 16) nibble)) at
                  (aref emit (+ (* node 16) nibble)) out))))
      (values next emit accept))))

(defparameter +huffman-decode-tables+ (multiple-value-list (%huffman-decode-tables)))
(defparameter +huffman-next+ (first +huffman-decode-tables+))
(defparameter +huffman-emit+ (second +huffman-decode-tables+))
(defparameter +huffman-accept+ (third +huffman-decode-tables+))
(declaim (type (simple-array fixnum (*)) +huffman-next+ +huffman-emit+)
         (type simple-bit-vector +huffman-accept+))

(declaim (inline %octet-at))
(defun %octet-at (source index)
  "Octet INDEX of SOURCE: an octet vector, or a string read as ISO-8859-1."
  (if (stringp source)
      (let ((code (char-code (char source index))))
        (if (< code 256)
            code
            (error 'encoding-encode-error
                   :message (format nil "character ~S is not an octet (ISO-8859-1)"
                                    (char source index)))))
      (aref source index)))

(defun hpack-huffman-encoded-length (source &key (start 0) end)
  "Octets the RFC 7541 Huffman code takes for SOURCE (octets, or a string read
   as ISO-8859-1) between START and END."
  (let ((end (or end (length source))))
    (%check-octet-range start end (length source))
    (ceiling (loop for i from start below end
                   sum (cdr (aref +hpack-huffman-codes+ (%octet-at source i))))
             8)))

(defun hpack-huffman-encode (source &key (start 0) end into)
  "RFC 7541 Huffman code of SOURCE (octets, or a string read as ISO-8859-1)
   between START and END, padded with the EOS prefix. Appends to INTO (an octet
   vector with a fill pointer, fresh when NIL) and returns it."
  (let* ((end (or end (length source)))
         (out (or into (%octet-buffer (hpack-huffman-encoded-length source :start start :end end))))
         (bits 0)
         (count 0))
    (declare (type (integer 0 37) count)
             (type (unsigned-byte 40) bits))
    (%check-octet-range start end (length source))
    (loop for i from start below end
          for (code . length) = (aref +hpack-huffman-codes+ (%octet-at source i))
          do (setf bits (logior (ash bits length) code))
             (incf count length)
             (loop while (>= count 8)
                   do (decf count 8)
                      (vector-push-extend (ldb (byte 8 count) bits) out))
             (setf bits (ldb (byte count 0) bits)))
    (when (plusp count)
      (vector-push-extend (logior (ash bits (- 8 count)) (ldb (byte (- 8 count) 0) #xff)) out))
    out))

(defun hpack-huffman-decode (octets &key (start 0) end into (error-type 'encoding-decode-error))
  "Decode the RFC 7541 Huffman code in OCTETS between START and END. Appends
   the octets to INTO (an octet vector with a fill pointer, fresh when NIL) and
   returns it. EOS in the data, padding longer than 7 bits or padding other
   than the EOS prefix signal ERROR-TYPE (RFC 7541 §5.2), with SOURCE OCTETS
   and POSITION the octet that holds EOS, or the last octet."
  (let ((end (or end (length octets)))
        (out (or into (%octet-buffer (* 2 (length octets)))))
        (node 0))
    (declare (type fixnum node))
    (%check-octet-range start end (length octets))
    (flet ((feed (nibble position)
             (let* ((index (+ (* node 16) nibble))
                    (octet (aref +huffman-emit+ index)))
               (cond ((= octet -2)
                      (error error-type :source octets :position position
                                        :message "Huffman: EOS in a string literal"))
                     ((>= octet 0)
                      (vector-push-extend octet out)))
               (setf node (aref +huffman-next+ index)))))
      (loop for i from start below end
            for octet of-type (unsigned-byte 8) = (aref octets i)
            do (feed (ash octet -4) i)
               (feed (logand octet 15) i)))
    (unless (= 1 (aref +huffman-accept+ node))
      (error error-type :source octets :position (max start (1- end))
                        :message "Huffman: padding is not the EOS prefix of 0-7 bits"))
    out))
