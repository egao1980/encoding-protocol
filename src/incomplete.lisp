(in-package #:encoding-protocol)

;;; Issue #79: the octets at the end of a buffer that begin a character the
;;; end cuts short (output kept up to a byte limit).

(defun %cut-encoding (encoding)
  "ENCODING resolved as DECODE-OCTETS resolves it, for a text charset Babel
   knows (same unknown-encoding condition and restarts as DECODE). A transfer
   encoding signals ENCODING-ERROR."
  (let ((enc (%resolved-encoding encoding)))
    (unless (eq (%encoding-family enc) :text)
      (error 'encoding-error
             :message (format nil "~S is not a text encoding: no character to cut" enc)))
    (%text-encoding enc)))

(defun %utf-16-tail (octets start end big-endian)
  "An odd octet, plus a last whole unit that is a high surrogate."
  (declare (fixnum start end))
  (let* ((odd (logand (- end start) 1))
         (unit (- end odd 2)))
    (if (and (>= unit start)
             (<= #xd8 (aref octets (if big-endian unit (1+ unit))) #xdb))
        (+ odd 2)
        odd)))

(defun %decoder-tail (octets encoding start end)
  "Ask the charset's own decoder, through its Babel code-point counter: it
   reports a cut as END-OF-INPUT-IN-CHARACTER and goes on at END. Ill-formed
   octets before it are stepped over (USE-VALUE), so the last report decides."
  (let ((octets (if (typep octets '%octets) octets (coerce octets '%octets)))
        (counter (babel-encodings:code-point-counter
                  (babel-encodings:lookup-mapping (%babel-string-vector-mappings)
                                                  (%babel-name encoding))))
        (cut nil))
    (handler-bind ((babel-encodings:character-decoding-error
                     (lambda (e)
                       (setf cut (and (typep e 'babel-encodings:end-of-input-in-character)
                                      (babel-encodings:character-coding-error-position e)))
                       (let ((restart (find-restart 'use-value e)))
                         (when restart (invoke-restart restart #xfffd))))))
      (let ((babel-encodings:*suppress-character-coding-errors* nil))
        ;; Replacement mode would hide the report (#89).
        (funcall counter octets start end 0)))
    (if cut (- end cut) 0)))

(defun %text-tail (octets encoding start end)
  "Tail length of OCTETS [START, END) in the text charset ENCODING, from
   Babel's own description of it (code unit size, units per character)."
  (declare (fixnum start end))
  (let* ((name (%babel-name encoding))
         (enc (babel-encodings:get-character-encoding name))
         (unit (babel-encodings:enc-code-unit-size enc))
         (units (babel-encodings:enc-max-units-per-char enc)))
    (cond ((member name '(:utf-8 :utf-8b))
           (utf-8-incomplete-tail-length octets :start start :end end))
          ((= unit 32) (mod (- end start) 4))
          ((and (= unit 16) (= units 1)) (mod (- end start) 2))
          ((= unit 16)
           (%utf-16-tail octets start end
                         (case name
                           (:utf-16le nil)
                           (:utf-16be t)
                           ;; :UTF-16: a BOM says LE, else BE (as Babel decodes).
                           (t (not (and (< (1+ start) end)
                                        (= (aref octets start) #xff)
                                        (= (aref octets (1+ start)) #xfe)))))))
          ((= units 1) 0)
          ((member name *private-babel-encodings*)
           (%decoder-tail octets encoding start end))
          ;; Babel's own multibyte charsets: our names resolve to the
          ;; library's charsets, so these are not reached.
          (t 0))))

(defun incomplete-tail-length (octets &key encoding (start 0) end)
  "How many octets at the end of OCTETS [START, END) begin a well-formed
   character (or escape sequence) that END cuts short; 0 on a character
   boundary. ENCODING: any text encoding NORMALIZE-ENCODING takes, left out
   the current default (as DECODE-OCTETS). Ill-formed octets are no cut: they
   count 0. A transfer encoding signals ENCODING-ERROR; a bad START / END a
   TYPE-ERROR."
  (let* ((octets (%source-octets octets :decode))
         (end (or end (length octets))))
    (%check-octet-range start end (length octets))
    (%text-tail octets (%cut-encoding encoding) start end)))

(defun %decode-octets-dropping (octets encoding options)
  "DECODE-OCTETS :INCOMPLETE :DROP: decode OCTETS without the cut tail.
   (values string tail-length)."
  (let ((enc (%cut-encoding encoding)))
    (if (stringp octets)
        (values (apply #'decode octets :encoding enc options) 0)
        (let* ((v (%source-octets octets :decode))
               (n (length v))
               (tail (%text-tail v enc 0 n)))
          (values (apply #'decode (if (zerop tail) v (subseq v 0 (- n tail)))
                         :encoding enc options)
                  tail)))))
