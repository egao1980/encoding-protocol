(in-package #:encoding-protocol)

;;; Shared octet primitives (#63): the one octet-vector type, range function,
;;; growable buffer, byte string view and hex table every codec uses.
;;; buffer-protocol has an octet builder, but it needs CFFI and static-vectors,
;;; too much for this base protocol.

(deftype %octets ()
  "A simple octet vector: what every codec returns."
  '(simple-array (unsigned-byte 8) (*)))

(defmacro %hex-digits (lower)
  "The 16 hex digits as a simple-base-string, lower or upper case."
  `(if ,lower
       (load-time-value (coerce "0123456789abcdef" 'simple-base-string) t)
       (load-time-value (coerce "0123456789ABCDEF" 'simple-base-string) t)))

(defun %octet-buffer (&optional (size 64))
  "Empty adjustable octet vector with a fill pointer, SIZE octets reserved."
  (make-array size :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))

(defun %take-octets (buffer)
  "Contents of BUFFER as a simple octet vector; BUFFER becomes empty."
  (prog1 (coerce buffer '%octets)
    (setf (fill-pointer buffer) 0)))

(defun %push-octets (value buffer)
  "Append VALUE, an octet or a sequence of octets, to BUFFER. NIL, with
   nothing appended, when VALUE is neither."
  (flet ((octet-p (x) (typep x '(unsigned-byte 8))))
    (cond ((octet-p value) (vector-push-extend value buffer) t)
          ((and (typep value 'sequence) (every #'octet-p value))
           (map nil (lambda (b) (vector-push-extend b buffer)) value)
           t))))

(defun %recover-octets (buffer default message &rest error-args
                        &key source position character continue-report)
  "The restart contract of the text-to-octets decoders (#103): signal
   ENCODING-DECODE-ERROR with MESSAGE and ERROR-ARGS, offering CONTINUE
   (CONTINUE-REPORT: append DEFAULT, an octet or octet sequence) and
   USE-VALUE (append the octet or octet sequence given). A USE-VALUE value
   that is neither signals ENCODING-DECODE-ERROR, with no restarts."
  (declare (ignore continue-report))
  (multiple-value-bind (action value)
      (apply #'%decode-error message
             :use-value-report "Use a supplied octet or octet sequence."
             error-args)
    (if (eq action :use-value)
        (unless (%push-octets value buffer)
          (%decode-error (format nil "USE-VALUE ~S is not an octet or a sequence of octets"
                                 value)
                         :source source :position position :character character))
        (%push-octets default buffer))))

(defun %write-hex-octet (marker octet stream)
  "Write MARKER, then OCTET as two upper-case hex digits (%XX, =XX)."
  (write-char marker stream)
  (write-char (schar (%hex-digits nil) (ash octet -4)) stream)
  (write-char (schar (%hex-digits nil) (logand octet #xF)) stream))

(declaim (inline %check-octet-range)) ; per integer on the HPACK and LEB128 paths

(defun %check-octet-range (start end length)
  "Signal TYPE-ERROR unless 0 <= START <= END <= LENGTH (#87, #104)."
  (unless (and (integerp end) (<= 0 end length))
    (error 'type-error :datum end :expected-type `(integer 0 ,length)))
  (unless (and (integerp start) (<= 0 start end))
    (error 'type-error :datum start :expected-type `(integer 0 ,end))))

(defun %simple-octet-range (value start end)
  "VALUE [START, END) as (values simple-octet-vector start end); END NIL is
   the length. VALUE may be any sequence of octets; it is copied only when it
   is not a simple octet vector. A range outside VALUE signals TYPE-ERROR, an
   element that is not an octet ENCODING-ENCODE-ERROR."
  (let* ((length (length value))
         (end (or end length)))
    (%check-octet-range start end length)
    (if (typep value '%octets)
        (values value start end)
        (let ((v (make-array (- end start) :element-type '(unsigned-byte 8)))
              (value (if (listp value) (coerce value 'vector) value)))
          (if (typep value '(vector (unsigned-byte 8)))
              (replace v value :start2 start :end2 end)
              (loop for i from start below end
                    for j from 0
                    for b = (aref value i)
                    do (if (typep b '(unsigned-byte 8))
                           (setf (aref v j) b)
                           (error 'encoding-encode-error
                                  :message "cannot treat value as octets"))))
          (values v 0 (- end start))))))

(defun %octets-as-string (octets &key (start 0) end)
  "OCTETS [START, END) as a string of one character per octet (code = octet),
   no transcoding."
  (let* ((end (or end (length octets)))
         (string (make-string (- end start))))
    (loop for i from start below end
          for j from 0
          do (setf (schar string j) (code-char (aref octets i))))
    string))
