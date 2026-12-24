(in-package #:encoding-protocol)

;;; Classic byte RLE. Not Parquet hybrid RLE/bit-packing (that stays in arrow-protocol).

(defun %run-end (sequence start end)
  "Index after the run of elements EQL to SEQUENCE[START] that starts there."
  (or (position (elt sequence start) sequence :start start :end end :test-not #'eql)
      end))

(defun rle-runs (values)
  "Sequence → list of (count . value) runs, count ≥ 1."
  (let* ((values (if (listp values) (coerce values 'vector) values))
         (n (length values))
         (start 0))
    (loop while (< start n)
          collect (let ((end (%run-end values start n)))
                    (prog1 (cons (- end start) (aref values start))
                      (setf start end))))))

(defun expand-rle-runs (runs)
  "List of (count . value) → vector."
  (let ((out (make-array (loop for r in runs sum (car r))))
        (i 0))
    (dolist (r runs out)
      (fill out (cdr r) :start i :end (incf i (car r))))))

(defun %encode-rle (octets)
  (let ((n (length octets))
        (out (make-array (* 2 (length octets)) :element-type '(unsigned-byte 8)))
        (k 0)
        (start 0))
    (loop while (< start n)
          do (let ((end (%run-end octets start n))
                   (v (aref octets start)))
               (unless (typep v '(unsigned-byte 8))
                 (error 'encoding-encode-error
                        :message (format nil "RLE byte value out of range: ~S" v)))
               (loop for left downfrom (- end start) by 255
                     while (plusp left)
                     do (setf (aref out k) (min left 255) (aref out (1+ k)) v)
                        (incf k 2))
               (setf start end)))
    (if (= k (length out)) out (subseq out 0 k))))

(defun %decode-rle (octets)
  "Octets from (count, value) pairs. An odd length signals
   ENCODING-DECODE-ERROR (POSITION the last octet) with a CONTINUE restart
   that drops that octet."
  (let ((n (length octets)))
    (when (oddp n)
      (%decode-error "RLE payload length must be even"
                     :source octets :position (1- n)
                     :continue-report "Drop the unpaired last octet.")
      (decf n))
    (let ((out (make-array (loop for i from 0 below n by 2 sum (aref octets i))
                           :element-type '(unsigned-byte 8)))
          (k 0))
      (loop for i from 0 below n by 2
            do (fill out (aref octets (1+ i)) :start k :end (incf k (aref octets i))))
      out)))
