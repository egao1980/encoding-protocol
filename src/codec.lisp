(in-package #:encoding-protocol)

;;; RFC 4648 Base16 / Base32 / Base32hex / Base64 / Base64url.

(defparameter +base64-alphabet+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defparameter +base64url-alphabet+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_")

(defparameter +base32-alphabet+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZ234567")

(defparameter +base32hex-alphabet+
  "0123456789ABCDEFGHIJKLMNOPQRSTUV")

(defparameter +base16-alphabet+
  "0123456789ABCDEF")

(defstruct rfc4648-spec
  name
  alphabet
  table
  bits
  group
  fold-case)

(defun %make-decode-table (alphabet &key fold-case)
  (let ((tbl (make-array 256 :initial-element nil)))
    (loop for i from 0 below (length alphabet)
          for c = (char alphabet i)
          do (setf (aref tbl (char-code c)) i)
             (when fold-case
               (let ((down (char-downcase c))
                     (up (char-upcase c)))
                 (when (char/= down c)
                   (setf (aref tbl (char-code down)) i))
                 (when (char/= up c)
                   (setf (aref tbl (char-code up)) i)))))
    tbl))

(defun %spec (name alphabet bits group &key fold-case)
  (make-rfc4648-spec :name name
                     :alphabet alphabet
                     :table (%make-decode-table alphabet :fold-case fold-case)
                     :bits bits
                     :group group
                     :fold-case fold-case))

(defparameter *rfc4648-specs*
  (list (%spec :base64 +base64-alphabet+ 6 4)
        (%spec :base64url +base64url-alphabet+ 6 4)
        (%spec :base32 +base32-alphabet+ 5 8 :fold-case t)
        (%spec :base32hex +base32hex-alphabet+ 5 8 :fold-case t)
        (%spec :base16 +base16-alphabet+ 4 2 :fold-case t)))

(defun find-rfc4648-spec (encoding)
  (find encoding *rfc4648-specs* :key #'rfc4648-spec-name :test #'eq))

(defun %wrap-columns (string columns line-break)
  "Separate lines of COLUMNS characters without a final line break."
  (check-type line-break (member :crlf :lf))
  (let ((n (length string)))
    (if (or (null columns) (not (plusp columns)) (<= n columns))
        string
        (with-output-to-string (out)
          (loop for start from 0 below n by columns
                unless (zerop start)
                  do (when (eq line-break :crlf) (write-char #\Return out))
                     (write-char #\Newline out)
                do (write-string string out :start start :end (min n (+ start columns))))))))

(defun %whitespace-p (c)
  (or (char= c #\Space) (char= c #\Tab)
      (char= c #\Return) (char= c #\Newline)))

(defun %character-stream-p (stream)
  (subtypep (stream-element-type stream) 'character))

(defun %not-octets (source direction)
  (error (if (eq direction :encode) 'encoding-encode-error 'encoding-decode-error)
         :source source
         :message (format nil "cannot treat ~S as octets" (type-of source))))

(defun %source-octets (source direction)
  "SOURCE as an octet vector, for every family: octets as they are, a general
   vector of octets copied, a string as UTF-8, a stream read to its end (a
   character stream as UTF-8). Anything else signals ENCODING-ENCODE-ERROR
   (DIRECTION :ENCODE) or ENCODING-DECODE-ERROR (:DECODE)."
  (typecase source
    ((vector (unsigned-byte 8)) source)
    (string (or (%host-string-to-octets source :utf-8)
                (babel:string-to-octets source :encoding :utf-8)))
    (vector (if (every (lambda (b) (typep b '(unsigned-byte 8))) source)
                (coerce source '(simple-array (unsigned-byte 8) (*)))
                (%not-octets source direction)))
    (stream (if (%character-stream-p source)
                (%source-octets (alexandria:read-stream-content-into-string source) direction)
                (alexandria:read-stream-content-into-byte-vector source)))
    (t (%not-octets source direction))))

(defun %octets-as-string (octets)
  "OCTETS as a string of one character per octet (code = octet), no transcoding."
  (let ((string (make-string (length octets))))
    (dotimes (i (length octets) string)
      (setf (schar string i) (code-char (aref octets i))))))

(defun %source-string (source &key (octets-as :latin-1))
  "SOURCE as text, for every family: a string as it is, a character stream
   read to its end, other sources through %SOURCE-OCTETS (:DECODE), read as
   OCTETS-AS: :LATIN-1 one character per octet (base-N and quoted-printable,
   whose decoders judge a byte over #x7F) or :UTF-8 (strict)."
  (cond ((stringp source) source)
        ((and (streamp source) (%character-stream-p source))
         (alexandria:read-stream-content-into-string source))
        (t (let ((octets (%source-octets source :decode)))
             (ecase octets-as
               (:latin-1 (%octets-as-string octets))
               (:utf-8 (decode-utf-8-strict octets)))))))

(defun %encode-octets (octets spec &key (pad t))
  (let* ((n (length octets))
         (bits (rfc4648-spec-bits spec))
         (alphabet (rfc4648-spec-alphabet spec))
         (group (rfc4648-spec-group spec))
         (raw (if (zerop n) 0 (ceiling (* n 8) bits)))
         (out-len (if pad (* group (ceiling raw group)) raw))
         (out (make-string out-len))
         (acc 0)
         (have 0)
         (j 0))
    (loop for i from 0 below n
          do (setf acc (logior (ash acc 8) (aref octets i))
                   have (+ have 8))
             (loop while (>= have bits)
                   do (decf have bits)
                      (setf (char out j)
                            (char alphabet (ldb (byte bits have) acc)))
                      (incf j)
                      (setf acc (logand acc (1- (ash 1 have))))))
    (when (plusp have)
      (setf (char out j) (char alphabet (ash acc (- bits have))))
      (incf j))
    (when pad
      (loop while (< j out-len)
            do (setf (char out j) #\=)
               (incf j)))
    out))

(defun %digit (table c)
  (let ((code (char-code c)))
    (when (< code 256)
      (aref table code))))

(defun %invalid-char (c spec string i)
  (multiple-value-bind (action value)
      (%decode-error (format nil "invalid ~A character ~S" (rfc4648-spec-name spec) c)
                     :source string :position i :character c
                     :continue-report "Skip this character"
                     :use-value-report "Use a supplied alphabet index")
    (and (eq action :use-value) value)))

(defun %legal-final-digit-count-p (digits bits)
  "True when DIGITS trailing BITS-bit digits encode a whole number of octets
   (RFC 4648 §4-§8): zero, or exactly the digits that K >= 1 octets need."
  (declare (type (integer 0) digits) (type (integer 1 8) bits))
  (or (zerop digits)
      (let ((octets (floor (* digits bits) 8)))
        (and (plusp octets)
             (= digits (ceiling (* octets 8) bits))))))

(defun %decode-string (string spec &key (pad t) strict)
  (let* ((bits (rfc4648-spec-bits spec))
         (table (rfc4648-spec-table spec))
         (group (rfc4648-spec-group spec))
         (n (length string))
         (out (make-array (ceiling (* n bits) 8)
                          :element-type '(unsigned-byte 8)
                          :fill-pointer 0))
         (acc 0)
         (have 0)
         (saw-pad nil)
         (digit-count 0)
         (pad-count 0))
    (loop for i from 0 below n
          for c = (char string i)
          do (cond
               ((%whitespace-p c)
                (when strict
                  (error 'encoding-decode-error
                         :character c :source string :position i
                         :message "whitespace is forbidden in strict mode")))
               ((char= c #\=)
                (incf pad-count)
                (setf saw-pad t))
               (t
                (when saw-pad
                  (error 'encoding-decode-error
                         :character c :source string :position i
                         :message "data after pad character"))
                (let ((v (or (%digit table c) (%invalid-char c spec string i))))
                  (when v
                    (unless (and (integerp v) (<= 0 v (1- (ash 1 bits))))
                      (error 'encoding-decode-error
                             :message (format nil "alphabet index ~S out of range" v)))
                    (setf acc (logior (ash acc bits) v)
                          have (+ have bits))
                    (incf digit-count)
                    (when (>= have 8)
                      (decf have 8)
                      (vector-push (ldb (byte 8 have) acc) out)
                      (setf acc (logand acc (1- (ash 1 have))))))))))
    (when strict
      (when (and (plusp have) (plusp (logand acc (1- (ash 1 have)))))
        (error 'encoding-decode-error :message "non-zero leftover bits"))
      (let ((final (mod digit-count group)))
        (unless (%legal-final-digit-count-p final bits)
          (error 'encoding-decode-error
                 :message (format nil "~A: ~D trailing digit~:P cannot encode whole octets"
                                  (rfc4648-spec-name spec) final)))
        (cond
          (pad
           (let ((total (+ digit-count pad-count))
                 (want (mod (- group final) group)))
             (unless (zerop (mod total group))
               (error 'encoding-decode-error
                      :message (format nil "length ~D is not a multiple of ~D"
                                       total group)))
             (unless (= pad-count want)
               (error 'encoding-decode-error
                      :message (format nil "~D pad character~:P after ~D final digit~:P, expected ~D"
                                       pad-count final want)))))
          ((plusp pad-count)
           (error 'encoding-decode-error :message "unexpected pad character")))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

;;; Base16 fast path (#25): typed loops over simple vectors with lookup
;;; tables. Other vectors are copied to a simple one first.

(deftype %octet-vector () '(simple-array (unsigned-byte 8) (*)))

(defmacro %hex-digits (lower)
  `(if ,lower
       (load-time-value (coerce "0123456789abcdef" 'simple-base-string) t)
       (load-time-value (coerce "0123456789ABCDEF" 'simple-base-string) t)))

(defun %base16-decode-table ()
  (load-time-value
   (let ((table (make-array 256 :element-type '(signed-byte 8) :initial-element -1)))
     (loop for i from 0 below 16
           do (setf (aref table (char-code (char "0123456789ABCDEF" i))) i
                    (aref table (char-code (char "0123456789abcdef" i))) i))
     table)
   t))

(defun %check-bounds (sequence start end)
  "END defaulted; a TYPE-ERROR unless 0 <= START <= END <= length."
  (let* ((length (length sequence))
         (end (or end length)))
    (unless (and (typep start 'fixnum) (typep end 'fixnum) (<= 0 start end length))
      (error 'type-error :datum (list start end)
                         :expected-type (list 'integer 0 length)))
    (values start end)))

(defun %encode-base16-simple (octets start end lower)
  (declare (type %octet-vector octets) (type fixnum start end)
           (optimize speed (safety 0)))
  (let ((digits (%hex-digits lower))
        (out (make-string (* 2 (- end start))))
        (j 0))
    (declare (type simple-base-string digits) (type fixnum j))
    (loop for i of-type fixnum from start below end
          do (let ((b (aref octets i)))
               (setf (schar out j) (schar digits (ash b -4))
                     (schar out (1+ j)) (schar digits (logand b 15)))
               (incf j 2)))
    out))

(defun %simple-octet-range (value start end)
  "VALUE[START, END) as (values simple-octet-vector start end). Copies only
   when VALUE is not a simple octet vector; an element that is not an octet
   signals ENCODING-ENCODE-ERROR."
  (if (typep value '%octet-vector)
      (values value start end)
      (let ((v (make-array (- end start) :element-type '(unsigned-byte 8))))
        (if (typep value '(vector (unsigned-byte 8)))
            (replace v value :start2 start :end2 end)
            (loop for i from start below end
                  for j from 0
                  for b = (aref value i)
                  do (if (typep b '(unsigned-byte 8))
                         (setf (aref v j) b)
                         (error 'encoding-encode-error
                                :message "cannot treat value as octets"))))
        (values v 0 (- end start)))))

(defun %encode-base16 (octets &key (start 0) end lower)
  (multiple-value-bind (start end) (%check-bounds octets start end)
    (multiple-value-bind (v start end) (%simple-octet-range octets start end)
      (%encode-base16-simple v start end lower))))

(defun %decode-base16-simple (string start end)
  "Octets of STRING[START, END) when it is hex digit pairs only, else NIL."
  (declare (type simple-string string) (type fixnum start end)
           (optimize speed (safety 0)))
  (let ((n (- end start)))
    (when (evenp n)
      (let ((out (make-array (ash n -1) :element-type '(unsigned-byte 8)))
            (table (%base16-decode-table)))
        (declare (type (simple-array (signed-byte 8) (256)) table))
        (macrolet ((body (type)
                     `(let ((string string))
                        (declare (type ,type string))
                        (loop for i of-type fixnum from start below end by 2
                              for j of-type fixnum from 0
                              do (let ((hi (char-code (schar string i)))
                                       (lo (char-code (schar string (1+ i)))))
                                   (when (or (>= hi 256) (>= lo 256))
                                     (return-from %decode-base16-simple nil))
                                   (let ((a (aref table hi))
                                         (b (aref table lo)))
                                     (when (or (minusp a) (minusp b))
                                       (return-from %decode-base16-simple nil))
                                     (setf (aref out j) (logior (ash a 4) b))))))))
          (typecase string
            ((simple-array character (*)) (body (simple-array character (*))))
            (simple-base-string (body simple-base-string))
            (t (return-from %decode-base16-simple nil))))
        out))))

(defun %decode-base16 (string spec &key (start 0) end (pad t) strict)
  "Base16 STRING[START, END): the fast path for digit pairs, else
   %DECODE-STRING (whitespace, padding, odd length, bad characters)."
  (multiple-value-bind (start end) (%check-bounds string start end)
    (or (and (simple-string-p string)
             (%decode-base16-simple string start end))
        ;; SUBSEQ of a string is a simple string.
        (let ((s (if (and (simple-string-p string) (zerop start) (= end (length string)))
                     string
                     (subseq string start end))))
          (or (and (not (simple-string-p string))
                   (%decode-base16-simple s 0 (length s)))
              (%decode-string s spec :pad pad :strict strict))))))

(defun encode-base16 (octets &key (start 0) end (case :upper))
  "OCTETS[START, END) as Base16 (RFC 4648 §8), two hex digits per octet.
   CASE :UPPER (the default, as ENCODE gives) or :LOWER (as Python's
   bytes.hex()). OCTETS may be any vector of octets, or a string (its UTF-8
   octets). → (SIMPLE-ARRAY CHARACTER (*))."
  (check-type case (member :upper :lower))
  (%encode-base16 (if (stringp octets) (%source-octets octets :encode) octets)
                  :start start :end end :lower (eq case :lower)))

(defun decode-base16 (string &key (start 0) end strict)
  "Octets from the Base16 STRING[START, END), either case. As DECODE with
   :ENCODING :BASE16: whitespace is skipped and a dangling digit dropped
   unless STRICT; a bad character signals ENCODING-DECODE-ERROR (restarts
   CONTINUE and USE-VALUE). → (SIMPLE-ARRAY (UNSIGNED-BYTE 8) (*))."
  (%decode-base16 (%as-ascii-string string) (find-rfc4648-spec :base16)
                  :start start :end end :strict strict))
