(in-package #:encoding-protocol)

;;; Parts HPACK (RFC 7541) and QPACK (RFC 9204) share: field lines, string
;;; literals with an N-bit prefix, the static-table index and the FIFO dynamic
;;; table.
;;;
;;; A field line is (NAME VALUE &key INDEX HUFFMAN). NAME and VALUE are strings
;;; whose characters are octets (ISO-8859-1), as HTTP field lines are octets.
;;; INDEX is T (may enter the dynamic table, the default), NIL (stays out of
;;; it) or :NEVER (a sensitive value: never indexed, here or by an
;;; intermediary). HUFFMAN is T, NIL or :SHORTER (Huffman only when shorter),
;;; defaulting to the coder's setting.

(defun %field-octet-length (string)
  (loop for char across string
        unless (< (char-code char) 256)
          do (error 'encoding-encode-error
                    :message (format nil "field character ~S is not an octet (ISO-8859-1)" char)))
  (length string))

(defun field-entry-size (name value)
  "Dynamic table size of a field line: the octets of NAME and VALUE plus 32
   (RFC 7541 §4.1, RFC 9204 §3.2.1)."
  (+ 32 (length name) (length value)))

(defun %parse-field (field default-huffman)
  "NAME, VALUE, INDEX and HUFFMAN of FIELD."
  (destructuring-bind (name value &key (index t) (huffman default-huffman)) field
    (check-type name string)
    (check-type value string)
    (check-type index (member t nil :never))
    (check-type huffman (member t nil :shorter))
    (values name value index huffman)))

;;; String literals (RFC 7541 §5.2; N-bit prefix form: RFC 9204 §4.1.2).
;;; The first octet holds FLAGS in its high 8 - N bits, the Huffman bit, then
;;; the length as an (N - 1)-bit prefixed integer.

(defun %write-field-string (string into prefix-bits flags huffman)
  (let* ((plain (%field-octet-length string))
         (coded (and huffman (hpack-huffman-encoded-length string)))
         (use-huffman (and huffman (if (eq huffman :shorter) (< coded plain) t)))
         (h-bit (ash 1 (1- prefix-bits))))
    (cond (use-huffman
           (encode-prefix-integer coded (1- prefix-bits) :flags (logior flags h-bit) :into into)
           (hpack-huffman-encode string :into into))
          (t
           (encode-prefix-integer plain (1- prefix-bits) :flags flags :into into)
           (loop for char across string
                 do (vector-push-extend (char-code char) into))))
    into))

(defmacro %with-field-errors ((class) &body body)
  "Run BODY; a decode error other than ENCODING-TRUNCATED-INPUT is signalled
   again as CLASS, the condition of the stream or block being read. Helpers
   signal plain ENCODING-DECODE-ERROR; each public entry names its class here."
  `(handler-bind ((encoding-decode-error
                    (lambda (e)
                      (unless (or (typep e 'encoding-truncated-input) (typep e ',class))
                        (error ',class :message (encoding-error-message e)
                                       :source (encoding-decode-error-source e)
                                       :position (encoding-decode-error-position e)
                                       :cause e)))))
     ,@body))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %prefix-pattern (pattern)
    "Parse an RFC 7541 / RFC 9204 bit pattern such as \"01NTxxxx\":
     (values FIXED-BITS FIXED-VALUE FLAG-BITS WIDTH). Leading 0 / 1 must match;
     upper-case letters are flag bits (their bit numbers in FLAG-BITS); the
     trailing h / x run is the prefix integer of WIDTH bits. h is a string
     literal's Huffman flag, read by the string reader as part of its prefix."
    (unless (and (stringp pattern) (= 8 (length pattern)))
      (error "prefix pattern ~S is not 8 characters" pattern))
    (let* ((fixed (or (position-if-not (lambda (c) (find c "01")) pattern) 8))
           (prefix (or (position-if (lambda (c) (find c "hx")) pattern) 8))
           (flags (loop for i from fixed below prefix
                        unless (upper-case-p (char pattern i))
                          do (error "prefix pattern ~S: ~C is not a flag letter"
                                    pattern (char pattern i))
                        collect (- 7 i))))
      (unless (every (lambda (c) (find c "hx")) (subseq pattern prefix))
        (error "prefix pattern ~S: the prefix must be the trailing bits" pattern))
      (values fixed
              (if (zerop fixed) 0 (parse-integer pattern :end fixed :radix 2))
              flags
              (- 8 prefix)))))

(defmacro %prefix-case ((source index &key (width (gensym "WIDTH"))) &body clauses)
  "Dispatch on the octet of SOURCE at INDEX by RFC bit patterns, first match
   wins. A clause is (PATTERN (FLAG-VAR ...) . BODY): see %PREFIX-PATTERN.
   Each FLAG-VAR is bound to its flag bit as a boolean, in pattern order,
   and WIDTH to the prefix width, so the pattern and the width cannot drift
   apart. No match signals ENCODING-DECODE-ERROR with SOURCE and INDEX."
  (let ((o (gensym "OCTET")) (s (gensym "SOURCE")) (i (gensym "INDEX")))
    `(let* ((,s ,source) (,i ,index) (,o (aref ,s ,i)))
       (cond
         ,@(loop for (pattern vars . body) in clauses
                 collect (multiple-value-bind (fixed value flags bits) (%prefix-pattern pattern)
                           (unless (= (length vars) (length flags))
                             (error "prefix pattern ~S has ~D flags, ~S names ~D"
                                    pattern (length flags) vars (length vars)))
                           `((= (ldb (byte ,fixed ,(- 8 fixed)) ,o) ,value)
                             (let ((,width ,bits)
                                   ,@(mapcar (lambda (v b) `(,v (logbitp ,b ,o))) vars flags))
                               (declare (ignorable ,width))
                               ,@body))))
         (t (error 'encoding-decode-error
                   :source ,s :position ,i
                   :message (format nil "octet #x~2,'0X matches no representation" ,o)))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %prefix-flags-form (pattern flag-args)
    "(values FLAGS-FORM WIDTH HUFFMAN-P) for writing PATTERN (see
     %PREFIX-PATTERN): the fixed bits, plus each flag letter's bit when its
     argument in the plist FLAG-ARGS (:n never) is true. A letter with no
     argument, or an argument with no letter, is an error at expansion."
    (multiple-value-bind (fixed value flags width) (%prefix-pattern pattern)
      (let* ((letters (loop for b in flags
                            collect (intern (string (char pattern (- 7 b))) :keyword)))
             (given (loop for (k) on flag-args by #'cddr collect k))
             (constant (if (zerop fixed) 0 (ash value (- 8 fixed))))
             (terms '()))
        (unless (and (subsetp letters given) (subsetp given letters)
                     (= (length given) (length letters)))
          (error "prefix pattern ~S has flags ~S, given ~S" pattern letters given))
        (loop for b in flags
              for letter in letters
              for arg = (getf flag-args letter)
              do (cond ((eq arg t) (setf constant (logior constant (ash 1 b))))
                       ((null arg))
                       (t (push `(if ,arg ,(ash 1 b) 0) terms))))
        (values (if terms `(logior ,constant ,@(nreverse terms)) constant)
                width
                (char= #\h (char pattern (- 8 width))))))))

(defmacro %write-prefixed (out pattern value &rest flag-args)
  "Append VALUE as the prefixed integer of the RFC bit PATTERN (\"01NTxxxx\",
   as %PREFIX-CASE reads it) to OUT. FLAG-ARGS give each flag letter's bit:
   (%write-prefixed out \"01NTxxxx\" index :n never :t t)."
  (multiple-value-bind (flags width huffman-p) (%prefix-flags-form pattern flag-args)
    (when huffman-p
      (error "prefix pattern ~S is a string literal: use %WRITE-PREFIXED-STRING" pattern))
    `(encode-prefix-integer ,value ,width :flags ,flags :into ,out)))

(defmacro %write-prefixed-string (out pattern string huffman &rest flag-args)
  "Append STRING as the string literal of the RFC bit PATTERN, whose prefix
   starts with its Huffman bit h (\"001Nhxxx\"), to OUT. HUFFMAN and
   FLAG-ARGS as for %WRITE-FIELD-STRING and %WRITE-PREFIXED."
  (multiple-value-bind (flags width huffman-p) (%prefix-flags-form pattern flag-args)
    (unless huffman-p
      (error "prefix pattern ~S has no Huffman bit h: use %WRITE-PREFIXED" pattern))
    `(%write-field-string ,string ,out ,width ,flags ,huffman)))

(defun %read-field-string (octets start end prefix-bits max-length)
  "String literal at START: (values STRING NEXT). PREFIX-BITS counts the H
   flag. Running out of input signals ENCODING-TRUNCATED-INPUT; a length above
   MAX-LENGTH or bad Huffman data signals ENCODING-DECODE-ERROR."
  (when (>= start end)
    (error 'encoding-truncated-input :position start :message "string literal: no octets"))
  (let ((huffman (logbitp (1- prefix-bits) (aref octets start))))
    (multiple-value-bind (length body)
        (decode-prefix-integer octets start (1- prefix-bits) :end end)
      (when (> length max-length)
        (error 'encoding-decode-error
               :position start
               :message (format nil "string literal of ~D octets, limit ~D" length max-length)))
      (let ((stop (+ body length)))
        (when (> stop end)
          (error 'encoding-truncated-input :position start :message "string literal: truncated"))
        (values (if huffman
                    (%octets-as-string (hpack-huffman-decode octets :start body :end stop))
                    (%octets-as-string octets :start body :end stop))
                stop)))))

;;; Static tables: exact (NAME . VALUE) and name-only lookups.

(defun %static-index (table base)
  "Hash tables for TABLE (a vector of (NAME . VALUE)) with BASE added to the
   position: (values BY-FIELD BY-NAME), first match wins."
  (let ((by-field (make-hash-table :test 'equal))
        (by-name (make-hash-table :test 'equal)))
    (loop for (name . value) across table
          for index from base
          do (let ((key (cons name value)))
               (unless (gethash key by-field)
                 (setf (gethash key by-field) index)))
             (unless (gethash name by-name)
               (setf (gethash name by-name) index)))
    (values by-field by-name)))

;;; Dynamic table: FIFO of (NAME . VALUE). Each entry has an absolute index
;;; (RFC 9204 §3.2.4): 0 for the first insertion, counting up. HPACK numbers
;;; entries newest first instead; both views come from the same storage.

(defstruct (field-table (:constructor make-field-table (&optional (capacity 0))))
  (entries (make-array 16 :adjustable t :fill-pointer 0) :type vector)
  (head 0 :type fixnum)                 ; position of the oldest live entry
  (size 0 :type fixnum)                 ; sum of FIELD-ENTRY-SIZE of live entries
  (capacity 0 :type fixnum)
  (inserted 0 :type fixnum))            ; insertions so far = next absolute index

(defun field-table-count (table)
  (- (fill-pointer (field-table-entries table)) (field-table-head table)))

(defun field-table-dropped (table)
  "Absolute index of the oldest live entry."
  (- (field-table-inserted table) (field-table-count table)))

(defun field-table-get (table absolute)
  "Entry (NAME . VALUE) with ABSOLUTE index, or NIL when evicted or not yet inserted."
  (let ((dropped (field-table-dropped table)))
    (when (and (<= dropped absolute) (< absolute (field-table-inserted table)))
      (aref (field-table-entries table)
            (+ (field-table-head table) (- absolute dropped))))))

(defun field-table-evict-oldest (table)
  (let* ((entries (field-table-entries table))
         (entry (aref entries (field-table-head table))))
    (setf (aref entries (field-table-head table)) nil)
    (incf (field-table-head table))
    (decf (field-table-size table) (field-entry-size (car entry) (cdr entry)))
    (let ((head (field-table-head table)))
      (cond ((= head (fill-pointer entries))
             (setf (fill-pointer entries) 0 (field-table-head table) 0))
            ((and (> head 32) (> (* 2 head) (fill-pointer entries)))
             (let ((live (- (fill-pointer entries) head)))
               (replace entries entries :start2 head)
               (fill entries nil :start live)
               (setf (fill-pointer entries) live
                     (field-table-head table) 0)))))
    entry))

(defun field-table-evict-to (table limit)
  "Drop oldest entries until the table's size is at most LIMIT."
  (loop while (> (field-table-size table) limit)
        do (field-table-evict-oldest table)))

(defun field-table-insert (table name value)
  "Add NAME / VALUE, evicting the oldest entries to make room. An entry larger
   than the capacity empties the table and is not added (RFC 7541 §4.4):
   returns its absolute index, or NIL then."
  (let ((size (field-entry-size name value)))
    (field-table-evict-to table (max 0 (- (field-table-capacity table) size)))
    (when (<= size (field-table-capacity table))
      (vector-push-extend (cons name value) (field-table-entries table))
      (incf (field-table-size table) size)
      (prog1 (field-table-inserted table)
        (incf (field-table-inserted table))))))

(defun field-table-resize (table capacity)
  (setf (field-table-capacity table) capacity)
  (field-table-evict-to table capacity))

(defun field-table-find (table name value &key below)
  "Newest entries matching NAME / VALUE and NAME alone, with an absolute index
   under BELOW (any when NIL): (values EXACT NAME-ONLY), absolute indices or NIL."
  (let* ((entries (field-table-entries table))
         (head (field-table-head table))
         (dropped (field-table-dropped table))
         (exact nil)
         (by-name nil))
    (loop for position from (1- (fill-pointer entries)) downto head
          for absolute = (+ dropped (- position head))
          when (or (null below) (< absolute below))
            do (let ((entry (aref entries position)))
                 (when (string= name (car entry))
                   (unless by-name (setf by-name absolute))
                   (when (string= value (cdr entry))
                     (setf exact absolute)
                     (return)))))
    (values exact by-name)))

(defun field-table-list (table)
  "Live entries newest first, as (NAME VALUE) lists."
  (loop with entries = (field-table-entries table)
        for position from (1- (fill-pointer entries)) downto (field-table-head table)
        for (name . value) = (aref entries position)
        collect (list name value)))
