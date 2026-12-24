(in-package #:encoding-protocol)

;;; RFC 3986 §2.1 percent-encoding over octets, plus strict UTF-8 text decode.
;;; Unreserved = ALPHA / DIGIT / "-" / "." / "_" / "~" (ASCII only).

(defun %unreserved-p (octet)
  (or (<= #x41 octet #x5A)              ; A-Z
      (<= #x61 octet #x7A)              ; a-z
      (<= #x30 octet #x39)              ; 0-9
      (member octet '(#x2D #x2E #x5F #x7E))))

(defun percent-encode (value &key (safe "") (space-as-plus nil))
  "RFC 3986 percent-encode VALUE (a string, encoded as UTF-8, or octets).
   Unreserved ASCII octets pass through; every other octet becomes %XX with
   upper-case hex. SAFE is a string of extra ASCII characters left as is
   (e.g. \"/\" for a path). SPACE-AS-PLUS writes a space as + (form style)."
  (let ((octets (%source-octets value :encode))
        (safe-octets (map 'list (lambda (c)
                                  (let ((code (char-code c)))
                                    (unless (< code #x80)
                                      (error 'encoding-encode-error
                                             :message (format nil "percent-encode :safe ~S is not ASCII" c)))
                                    code))
                          safe)))
    (with-output-to-string (out)
      (loop for octet across octets
            do (cond ((or (%unreserved-p octet) (member octet safe-octets))
                      (write-char (code-char octet) out))
                     ((and space-as-plus (= octet #x20))
                      (write-char #\+ out))
                     (t
                      (write-char #\% out)
                      (write-char (char "0123456789ABCDEF" (ash octet -4)) out)
                      (write-char (char "0123456789ABCDEF" (logand octet #xF)) out)))))))

(defun percent-decode-octets (string &key (plus-as-space nil) (lenient nil))
  "RFC 3986 percent-decode STRING to octets. PLUS-AS-SPACE decodes + as a
   space (form style). A % not followed by two hex digits, or a non-ASCII
   character, signals ENCODING-DECODE-ERROR (SOURCE STRING, POSITION its
   index) with the restarts CONTINUE (keep the % as an octet; the
   character's UTF-8 octets) and USE-VALUE (an octet or octet sequence in
   its place). LENIENT takes the CONTINUE path without signalling."
  (let* ((n (length string))
         (out (make-array n :element-type '(unsigned-byte 8) :fill-pointer 0 :adjustable t))
         (i 0))
    (flet ((put-all (octets)
             (if (integerp octets)
                 (vector-push-extend octets out)
                 (map nil (lambda (b) (vector-push-extend b out)) octets)))
           (as-is (c)
             (if (char= c #\%) 37 (encode-utf-8 (string c)))))
      (flet ((bad (c message)
               (if lenient
                   (put-all (as-is c))
                   (multiple-value-bind (action value)
                       (%decode-error message :source string :position i :character c
                                              :continue-report (if (char= c #\%)
                                                                   "Keep the % as an octet."
                                                                   "Use the character's UTF-8 octets.")
                                              :use-value-report "Use a supplied octet or octet sequence.")
                     (put-all (if (eq action :use-value) value (as-is c)))))
               (incf i)))
        (loop while (< i n)
              do (let ((c (char string i)))
                   (cond
                     ((char= c #\%)
                      (if (and (<= (+ i 3) n)
                               (%hex-digit-p (char string (+ i 1)))
                               (%hex-digit-p (char string (+ i 2))))
                          (progn
                            (vector-push-extend (%hex-byte (char string (+ i 1))
                                                           (char string (+ i 2)))
                                                out)
                            (incf i 3))
                          (bad c "malformed percent-escape")))
                     ((>= (char-code c) #x80)
                      (bad c "non-ASCII character in percent-encoded text"))
                     ((and plus-as-space (char= c #\+))
                      (vector-push-extend #x20 out) (incf i))
                     (t (vector-push-extend (char-code c) out) (incf i)))))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun percent-decode (string &key (plus-as-space nil) (lenient nil))
  "Percent-decode STRING and decode the octets as UTF-8. Strict by default:
   malformed escapes and invalid UTF-8 (overlong, surrogates, …) signal
   ENCODING-DECODE-ERROR (see PERCENT-DECODE-OCTETS, DECODE-UTF-8-STRICT).
   LENIENT keeps malformed escapes literally and decodes with U+FFFD."
  (let ((octets (percent-decode-octets string :plus-as-space plus-as-space
                                              :lenient lenient)))
    (if lenient
        (decode-utf-8-lenient octets)
        (decode-utf-8-strict octets))))
