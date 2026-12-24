(in-package #:encoding-protocol)

;;; RFC 2045 quoted-printable. COLUMNS nil = no soft wraps.

(defun %qp-hex (n)
  (char "0123456789ABCDEF" n))

(defun %hex-digit-p (char)
  (or (char<= #\0 char #\9)
      (char<= #\A char #\F)
      (char<= #\a char #\f)))

(defun %hex-byte (a b)
  (let ((hi (digit-char-p a 16))
        (lo (digit-char-p b 16)))
    (logior (ash hi 4) lo)))

(defun %encode-quoted-printable (octets &key (columns 76))
  (let ((out (make-string-output-stream))
        (col 0)
        (limit (if (and columns (plusp columns)) columns nil)))
    (labels ((soft-break ()
               (write-char #\= out)
               (write-char #\Return out)
               (write-char #\Newline out)
               (setf col 0))
             (need (n)
               (when (and limit (>= (+ col n) (1- limit)))
                 (soft-break)))
             (emit-raw (char)
               (need 1)
               (write-char char out)
               (incf col))
             (emit-encoded (byte)
               (need 3)
               (write-char #\= out)
               (write-char (%qp-hex (ash byte -4)) out)
               (write-char (%qp-hex (logand byte 15)) out)
               (incf col 3)))
      (loop for i from 0 below (length octets)
            for b = (aref octets i)
            do (cond
                 ((or (<= 33 b 60) (<= 62 b 126))
                  (emit-raw (code-char b)))
                 ((or (= b 9) (= b 32))
                  (let ((last-on-line
                          (or (= (1+ i) (length octets))
                              (and (< (1+ i) (length octets))
                                   (or (= (aref octets (1+ i)) 13)
                                       (= (aref octets (1+ i)) 10))))))
                    (if last-on-line
                        (emit-encoded b)
                        (emit-raw (code-char b)))))
                 ((or (= b 13) (= b 10))
                  (write-char (code-char b) out)
                  (setf col 0))
                 (t (emit-encoded b))))
      (get-output-stream-string out))))

(defun %decode-quoted-printable (text)
  "Octets of the quoted-printable TEXT (RFC 2045 section 6.7), in linear time.
   Space and tab at the end of a line are deleted (rule 3); \"=\" followed by
   blanks and a line break, or by blanks and the end of TEXT, is a soft line
   break (rules 3, 5); other characters up to #xFF are their own octet, so
   8-bit bytes pass through. \"=\" not followed by two hex digits, or a
   character over #xFF, signals ENCODING-DECODE-ERROR (SOURCE TEXT, POSITION
   its index) with the restarts CONTINUE (keep the \"=\"; the character's
   UTF-8 octets) and USE-VALUE (an octet or octet sequence in its place)."
  (let* ((n (length text))
         (octets (make-array n :element-type '(unsigned-byte 8) :fill-pointer 0
                               :adjustable t))
         (i 0))
    (labels ((blank-p (c) (or (char= c #\Space) (char= c #\Tab)))
             (blanks-end (from)
               (or (position-if-not #'blank-p text :start from) n))
             (line-break-p (j)
               (and (< j n) (member (char text j) '(#\Return #\Newline))))
             (after-line-break (j)
               (if (and (char= (char text j) #\Return) (< (1+ j) n)
                        (char= (char text (1+ j)) #\Newline))
                   (+ j 2)
                   (1+ j)))
             (put (value)
               (if (integerp value)
                   (vector-push-extend value octets)
                   (map nil (lambda (b) (vector-push-extend b octets)) value)))
             (bad (c message default)
               (multiple-value-bind (action value)
                   (%decode-error message :source text :position i :character c
                                          :continue-report (if (char= c #\=)
                                                               "Keep the = as an octet."
                                                               "Use the character's UTF-8 octets.")
                                          :use-value-report "Use a supplied octet or octet sequence.")
                 (put (if (eq action :use-value) value default))))
             (octet (c)
               (let ((code (char-code c)))
                 (if (< code 256)
                     (put code)
                     (bad c "quoted-printable text holds a character over #xFF"
                          (encode-utf-8 (string c)))))))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond
                   ((char= c #\=)
                    (let ((j (blanks-end (1+ i))))
                      (cond
                        ((= j n) (setf i n))
                        ((line-break-p j) (setf i (after-line-break j)))
                        ((and (< (+ i 2) n)
                              (%hex-digit-p (char text (1+ i)))
                              (%hex-digit-p (char text (+ i 2))))
                         (put (%hex-byte (char text (1+ i)) (char text (+ i 2))))
                         (incf i 3))
                        (t
                         (bad c "invalid quoted-printable escape" 61)
                         (incf i)))))
                   ((blank-p c)
                    (let ((j (blanks-end i)))
                      (if (line-break-p j)
                          (setf i j)
                          (loop while (< i j)
                                do (put (char-code (char text i)))
                                   (incf i)))))
                   (t
                    (octet c)
                    (incf i))))))
    (coerce octets '(simple-array (unsigned-byte 8) (*)))))
