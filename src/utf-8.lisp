(in-package #:encoding-protocol)

;;; Lenient and incremental UTF-8 (issue #21).
;;;
;;; The decoder is the WHATWG Encoding Standard UTF-8 decoder: each maximal
;;; subpart of an ill-formed sequence becomes one replacement character
;;; (Unicode 3.9 U+FFFD substitution, Python's errors="replace"). Its state
;;; is the code point so far, how many continuation bytes it needs and has
;;; seen, and the range the next one must fall in, so a sequence cut by a
;;; chunk boundary resumes in the next chunk without copying bytes.

(defconstant +replacement-character+ (code-char #xFFFD)
  "U+FFFD REPLACEMENT CHARACTER. Built with CODE-CHAR: not every Lisp reads
   the name #\\REPLACEMENT_CHARACTER (ABCL does not, #23).")

(deftype %simple-octets () '(simple-array (unsigned-byte 8) (*)))

(defstruct (utf-8-decoder (:constructor %make-utf-8-decoder (replacement))
                          (:copier nil))
  "Incremental lenient UTF-8 decoder state. Make with MAKE-UTF-8-DECODER."
  (code 0 :type (unsigned-byte 21))
  (needed 0 :type (integer 0 3))
  (seen 0 :type (integer 0 3))
  (lower #x80 :type (unsigned-byte 8))
  (upper #xBF :type (unsigned-byte 8))
  (replacement +replacement-character+ :type (or null character)))

(defun make-utf-8-decoder (&key (replacement +replacement-character+))
  "A fresh incremental UTF-8 decoder. REPLACEMENT (a character, U+FFFD by
   default) stands for each maximal subpart of an ill-formed sequence; NIL
   drops them (Python's errors=\"ignore\").
   Feed it with UTF-8-DECODER-FEED, or a byte at a time with
   UTF-8-DECODER-BYTE; end the stream with UTF-8-DECODER-FINISH."
  (check-type replacement (or null character))
  (%make-utf-8-decoder replacement))

(defmacro %utf-8-step (byte code needed seen lower upper)
  "One WHATWG UTF-8 decoder step on BYTE over the places CODE NEEDED SEEN
   LOWER UPPER. → (values result reprocess): RESULT is a code point, -1 for
   an ill-formed subpart, or NIL while a sequence is open; REPROCESS true
   means BYTE was not consumed (RESULT is -1) and must be stepped again."
  (let ((b (gensym "B")))
    `(let ((,b ,byte))
       (declare (type (unsigned-byte 8) ,b))
       (if (zerop ,needed)
           (cond ((< ,b #x80) (values ,b nil))
                 ((<= #xC2 ,b #xDF)
                  (setf ,needed 1 ,code (logand ,b #x1F))
                  (values nil nil))
                 ((<= #xE0 ,b #xEF)
                  (case ,b (#xE0 (setf ,lower #xA0)) (#xED (setf ,upper #x9F)))
                  (setf ,needed 2 ,code (logand ,b #x0F))
                  (values nil nil))
                 ((<= #xF0 ,b #xF4)
                  (case ,b (#xF0 (setf ,lower #x90)) (#xF4 (setf ,upper #x8F)))
                  (setf ,needed 3 ,code (logand ,b #x07))
                  (values nil nil))
                 (t (values -1 nil)))
           (if (not (<= ,lower ,b ,upper))
               (progn
                 (setf ,code 0 ,needed 0 ,seen 0 ,lower #x80 ,upper #xBF)
                 (values -1 t))
               (progn
                 (setf ,lower #x80 ,upper #xBF
                       ,code (logior (ash ,code 6) (logand ,b #x3F)))
                 (if (= (incf ,seen) ,needed)
                     (multiple-value-prog1 (values ,code nil)
                       (setf ,code 0 ,needed 0 ,seen 0))
                     (values nil nil))))))))

(declaim (inline utf-8-decoder-byte))
(defun utf-8-decoder-byte (decoder byte)
  "Step DECODER over one BYTE (the byte-at-a-time entry, e.g. for a terminal
   parser's hot path). → (values code reprocess):
   - a code point (integer) when BYTE completes a character;
   - NIL while a sequence is still open;
   - #xFFFD for an ill-formed subpart. With REPROCESS true, BYTE ended that
     subpart without being part of it: step BYTE again (it may start a new
     character). The decoder's REPLACEMENT is not used here."
  (declare (type utf-8-decoder decoder) (type (unsigned-byte 8) byte))
  (multiple-value-bind (result reprocess)
      (%utf-8-step byte
                   (utf-8-decoder-code decoder) (utf-8-decoder-needed decoder)
                   (utf-8-decoder-seen decoder) (utf-8-decoder-lower decoder)
                   (utf-8-decoder-upper decoder))
    (values (if (eql result -1) #xFFFD result) reprocess)))

(defun utf-8-decoder-pending (decoder)
  "How many bytes of an open sequence DECODER holds (0 to 3)."
  (let ((needed (utf-8-decoder-needed decoder)))
    (if (zerop needed) 0 (1+ (utf-8-decoder-seen decoder)))))

(defun utf-8-decoder-reset (decoder)
  "Drop any open sequence. → DECODER."
  (setf (utf-8-decoder-code decoder) 0
        (utf-8-decoder-needed decoder) 0
        (utf-8-decoder-seen decoder) 0
        (utf-8-decoder-lower decoder) #x80
        (utf-8-decoder-upper decoder) #xBF)
  decoder)

(defun utf-8-decoder-flush (decoder)
  "End of input for the byte-at-a-time entry: #xFFFD when DECODER held an
   open sequence (now dropped), else NIL."
  (unless (zerop (utf-8-decoder-needed decoder))
    (utf-8-decoder-reset decoder)
    #xFFFD))

(defun %simple-octets (octets start end)
  "→ (values simple-octet-vector start end) for any octet sequence."
  (let ((end (or end (length octets))))
    (if (typep octets '%simple-octets)
        (values octets start end)
        (let ((v (make-array (- end start) :element-type '(unsigned-byte 8))))
          (replace v octets :start2 start :end2 end)
          (values v 0 (- end start))))))

(defun %utf-8-decode-into (decoder v start end final)
  "V [START, END) through DECODER; FINAL flushes an open sequence. → string."
  (declare (type utf-8-decoder decoder) (type %simple-octets v)
           (type fixnum start end) (optimize speed (safety 0)))
  (let ((out (make-string (+ 2 (- end start))))
        (n 0) (i start)
        (code (utf-8-decoder-code decoder))
        (needed (utf-8-decoder-needed decoder))
        (seen (utf-8-decoder-seen decoder))
        (lower (utf-8-decoder-lower decoder))
        (upper (utf-8-decoder-upper decoder))
        (replacement (utf-8-decoder-replacement decoder)))
    (declare (type fixnum n i) (type (unsigned-byte 21) code)
             (type (integer 0 3) needed seen) (type (unsigned-byte 8) lower upper)
             (type (simple-array character (*)) out))
    (macrolet ((put (char) `(progn (setf (schar out n) ,char) (incf n)))
               (bad () `(when replacement (put replacement))))
      (loop while (< i end)
            do (let ((b (aref v i)))
                 (if (and (< b #x80) (zerop needed))
                     (progn (put (code-char b)) (incf i))
                     (multiple-value-bind (result reprocess)
                         (%utf-8-step b code needed seen lower upper)
                       (cond ((null result))
                             ((eql result -1) (bad))
                             (t (%with-code-point-units (unit result) (put (code-char unit)))))
                       (unless reprocess (incf i))))))
      (when (and final (plusp needed))
        (setf code 0 needed 0 seen 0 lower #x80 upper #xBF)
        (bad)))
    (setf (utf-8-decoder-code decoder) code
          (utf-8-decoder-needed decoder) needed
          (utf-8-decoder-seen decoder) seen
          (utf-8-decoder-lower decoder) lower
          (utf-8-decoder-upper decoder) upper)
    (if (= n (length out)) out (subseq out 0 n))))

(defun utf-8-decoder-feed (decoder octets &key (start 0) end final)
  "Decode OCTETS [START, END) with DECODER. Bytes of a sequence the chunk
   cuts short stay in DECODER and complete with the next feed. FINAL true:
   this is the last chunk; an open sequence becomes one replacement.
   → string."
  (check-type decoder utf-8-decoder)
  (multiple-value-bind (v s e) (%simple-octets octets start end)
    (unless (<= 0 s e (length v))
      (error (quote type-error) :datum (list start end) :expected-type (list (quote integer) 0 (length octets))))
    (%utf-8-decode-into decoder v s e final)))

(defun utf-8-decoder-finish (decoder)
  "End of stream: \"\", or the replacement (as a string) for an open
   sequence. DECODER is then empty and can start a new stream."
  (check-type decoder utf-8-decoder)
  (let ((replacement (utf-8-decoder-replacement decoder)))
    (if (and (utf-8-decoder-flush decoder) replacement)
        (string replacement)
        "")))

(defun decode-utf-8-lenient (octets &key (start 0) end (replacement +replacement-character+))
  "OCTETS [START, END) decoded as UTF-8. Each maximal subpart of an
   ill-formed sequence (invalid byte, overlong form, surrogate, beyond
   U+10FFFF, cut short by END) becomes REPLACEMENT, as WHATWG and Python's
   errors=\"replace\" do; REPLACEMENT NIL drops them. Never signals on bad
   input. For strict decoding see DECODE-UTF-8-STRICT."
  (let ((decoder (make-utf-8-decoder :replacement replacement)))
    (utf-8-decoder-feed decoder octets :start start :end end :final t)))

(defun decode-utf-8-chunk (octets &key (start 0) end final (replacement +replacement-character+))
  "One chunk of a UTF-8 stream, decoded as DECODE-UTF-8-LENIENT does.
   → (values string consumed-end). Unless FINAL, bytes from CONSUMED-END to
   END begin a character the chunk cuts short (see
   UTF-8-INCOMPLETE-TAIL-LENGTH): prepend them to the next chunk. FINAL true
   decodes them now as one REPLACEMENT."
  (let* ((end (or end (length octets)))
         (stop (if final end (- end (utf-8-incomplete-tail-length octets :start start :end end)))))
    (values (decode-utf-8-lenient octets :start start :end stop :replacement replacement)
            stop)))

(defmacro %with-octets-access ((ref octets) &body body)
  "BODY with (REF I) reading OCTETS, specialized for simple octet vectors."
  `(flet ((body (,octets) (macrolet ((,ref (i) `(aref ,',octets ,i))) ,@body)))
     (declare (inline body))
     (if (typep ,octets '%simple-octets)
         (body ,octets)
         (body ,octets))))

(defun utf-8-sequence-length (octets index &optional end)
  "Length (1 to 4) of the well-formed UTF-8 sequence starting at INDEX in
   OCTETS (below END), or 0 when the bytes there are not one: a stray
   continuation, an invalid lead, an overlong form, a surrogate, beyond
   U+10FFFF, or cut short by END."
  (let ((end (or end (length octets))))
    (declare (type fixnum index end))
    (%with-octets-access (ref octets)
      (let ((b0 (ref index)))
        (flet ((cont (k lo hi)
                 (and (< (+ index k) end)
                      (<= lo (ref (+ index k)) hi))))
          (declare (inline cont))
          (cond ((< b0 #x80) 1)
                ((< b0 #xC2) 0)
                ((< b0 #xE0) (if (cont 1 #x80 #xBF) 2 0))
                ((< b0 #xF0)
                 (if (and (case b0
                            (#xE0 (cont 1 #xA0 #xBF))
                            (#xED (cont 1 #x80 #x9F))
                            (t (cont 1 #x80 #xBF)))
                          (cont 2 #x80 #xBF))
                     3 0))
                ((< b0 #xF5)
                 (if (and (case b0
                            (#xF0 (cont 1 #x90 #xBF))
                            (#xF4 (cont 1 #x80 #x8F))
                            (t (cont 1 #x80 #xBF)))
                          (cont 2 #x80 #xBF)
                          (cont 3 #x80 #xBF))
                     4 0))
                (t 0)))))))

(defun utf-8-incomplete-tail-length (octets &key (start 0) end)
  "How many bytes (0 to 3) at the end of OCTETS [START, END) begin a
   well-formed UTF-8 sequence that END cuts short: the bytes an incremental
   decoder holds for the next chunk. An ill-formed prefix counts 0."
  (let ((end (or end (length octets))))
    (declare (type fixnum start end))
    (%with-octets-access (ref octets)
      (loop for i of-type fixnum from (1- end) downto (max start (- end 3))
            for b = (ref i)
            unless (<= #x80 b #xBF)
              do (let ((len (cond ((<= #xC2 b #xDF) 2) ((<= #xE0 b #xEF) 3)
                                  ((<= #xF0 b #xF4) 4) (t 0)))
                       (have (- end i)))
                   (return
                     (if (and (> len have)
                              (or (= have 1)
                                  (let ((b1 (ref (1+ i))))
                                    (case b
                                      (#xE0 (<= #xA0 b1 #xBF))
                                      (#xED (<= #x80 b1 #x9F))
                                      (#xF0 (<= #x90 b1 #xBF))
                                      (#xF4 (<= #x80 b1 #x8F))
                                      (t t)))))
                         have
                         0)))
            finally (return 0)))))
