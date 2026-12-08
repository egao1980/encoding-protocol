(in-package #:encoding-protocol)

;;; RFC 9204 QPACK. An HTTP/3 connection has one QPACK-ENCODER (field sections
;;; it sends, plus its encoder stream) and one QPACK-DECODER (field sections it
;;; receives, plus its decoder stream). Neither is thread-safe or shared.
;;;
;;; The caller moves octets: QPACK-ENCODE-FIELD-SECTION returns the section and
;;; the encoder stream octets to send; QPACK-DECODER-RECEIVE takes encoder
;;; stream octets; QPACK-DECODER-TAKE-INSTRUCTIONS gives the decoder stream
;;; octets to send; QPACK-ENCODER-RECEIVE takes them on the other side.
;;; Stream octets may arrive in any split: an unfinished instruction waits for
;;; the rest.

(defparameter +qpack-static-by-field+ (nth-value 0 (%static-index +qpack-static-table+ 0)))
(defparameter +qpack-static-by-name+ (nth-value 1 (%static-index +qpack-static-table+ 0)))

(defun %qpack-static-entry (index error-type)
  (unless (< index (length +qpack-static-table+))
    (error error-type :message (format nil "static table index ~D" index)))
  (aref +qpack-static-table+ index))

(defun %take-octets (buffer)
  "Contents of BUFFER as a simple octet vector; BUFFER becomes empty."
  (prog1 (coerce buffer '(simple-array (unsigned-byte 8) (*)))
    (setf (fill-pointer buffer) 0)))

(defun %append-octets (buffer octets start end)
  (loop for i from start below (or end (length octets))
        do (vector-push-extend (aref octets i) buffer))
  buffer)

(defun %consume-instructions (buffer reader)
  "Call READER on BUFFER and a start index until the buffer is used up or the
   last instruction is unfinished; READER returns the next index. Unread octets
   stay in BUFFER."
  (let ((position 0))
    (loop while (< position (fill-pointer buffer))
          do (handler-case (setf position (funcall reader buffer position))
               (encoding-truncated-input () (return))))
    (let ((rest (- (fill-pointer buffer) position)))
      (replace buffer buffer :start2 position)
      (setf (fill-pointer buffer) rest))))

;;; Encoder

(defclass qpack-encoder (encoding-backend)
  ((table :initform (make-field-table 0) :reader %qpack-table)
   (max-table-capacity :initarg :max-table-capacity :reader qpack-encoder-max-table-capacity
                       :documentation "The peer's SETTINGS_QPACK_MAX_TABLE_CAPACITY.")
   (blocked-streams :initarg :blocked-streams :reader qpack-encoder-blocked-streams
                    :documentation "The peer's SETTINGS_QPACK_BLOCKED_STREAMS.")
   (known-received-count :initform 0 :reader qpack-encoder-known-received-count)
   (sections :initform (make-hash-table)
             :documentation "Stream id → unacknowledged sections with dynamic
             references, oldest first: (REQUIRED-INSERT-COUNT . ABSOLUTE-INDICES).")
   (references :initform (make-hash-table)
               :documentation "Absolute index → references in unacknowledged sections.")
   (instructions :initform (%octet-buffer 64))
   (input :initform (%octet-buffer 16))
   (huffman :initarg :huffman :accessor qpack-encoder-huffman))
  (:default-initargs :encoding :qpack :max-table-capacity 0 :blocked-streams 0 :huffman :shorter)
  (:documentation "RFC 9204 encoder: field sections out, encoder stream out,
   decoder stream in."))

(defun make-qpack-encoder (&key (max-table-capacity 0) (blocked-streams 0)
                                (table-capacity max-table-capacity) (huffman :shorter))
  "QPACK encoder for a peer that sent MAX-TABLE-CAPACITY and BLOCKED-STREAMS
   (both 0 until its SETTINGS arrive: see QPACK-ENCODER-APPLY-SETTINGS). The
   dynamic table gets TABLE-CAPACITY octets."
  (let ((encoder (make-instance 'qpack-encoder :max-table-capacity max-table-capacity
                                               :blocked-streams blocked-streams
                                               :huffman huffman)))
    (when (plusp table-capacity)
      (qpack-encoder-set-capacity encoder table-capacity))
    encoder))

(defmethod print-object ((encoder qpack-encoder) stream)
  (print-unreadable-object (encoder stream :type t :identity t)
    (let ((table (%qpack-table encoder)))
      (format stream "~D inserted, ~D acknowledged, ~D/~D octets"
              (field-table-inserted table) (qpack-encoder-known-received-count encoder)
              (field-table-size table) (field-table-capacity table)))))

(defun qpack-encoder-apply-settings (encoder &key (max-table-capacity 0) (blocked-streams 0)
                                                  (table-capacity max-table-capacity))
  "Use the peer's SETTINGS_QPACK_MAX_TABLE_CAPACITY and SETTINGS_QPACK_BLOCKED_STREAMS,
   and give the dynamic table TABLE-CAPACITY octets. The maximum capacity is set
   once: it fixes how Required Insert Counts are encoded."
  (with-slots ((max max-table-capacity) (blocked blocked-streams)) encoder
    (unless (or (zerop max) (= max max-table-capacity))
      (error 'encoding-encode-error
             :message (format nil "maximum table capacity is already ~D" max)))
    (setf max max-table-capacity
          blocked blocked-streams))
  (when (/= table-capacity (field-table-capacity (%qpack-table encoder)))
    (qpack-encoder-set-capacity encoder table-capacity))
  encoder)

(defun qpack-encoder-table-capacity (encoder)
  "Current dynamic table capacity in octets."
  (field-table-capacity (%qpack-table encoder)))

(defun qpack-encoder-entries (encoder)
  "Dynamic table entries, newest first, as (NAME VALUE) lists."
  (field-table-list (%qpack-table encoder)))

(defun %qpack-evictable-p (encoder absolute in-flight)
  "RFC 9204 §2.1.1: acknowledged and referenced by no outstanding section."
  (and (< absolute (qpack-encoder-known-received-count encoder))
       (zerop (gethash absolute (slot-value encoder 'references) 0))
       (not (member absolute in-flight))))

(defun %qpack-room-p (encoder size capacity in-flight)
  "Can the table, at CAPACITY, take SIZE more octets by evicting only
   evictable entries? IN-FLIGHT are the references of the section being encoded."
  (let ((table (%qpack-table encoder)))
    (and (<= size capacity)
         (loop with free = (- capacity (field-table-size table))
               for absolute from (field-table-dropped table)
               while (< free size)
               do (if (and (< absolute (field-table-inserted table))
                           (%qpack-evictable-p encoder absolute in-flight))
                      (let ((entry (field-table-get table absolute)))
                        (incf free (field-entry-size (car entry) (cdr entry))))
                      (return nil))
               finally (return t)))))

(defun qpack-encoder-set-capacity (encoder capacity)
  "Set the dynamic table capacity and queue a Set Dynamic Table Capacity
   instruction. CAPACITY above the peer's maximum, or a reduction that would
   evict an entry still in use, signals ENCODING-ENCODE-ERROR."
  (check-type capacity (integer 0))
  (let ((table (%qpack-table encoder)))
    (when (> capacity (qpack-encoder-max-table-capacity encoder))
      (error 'encoding-encode-error
             :message (format nil "table capacity ~D above the peer's maximum ~D"
                              capacity (qpack-encoder-max-table-capacity encoder))))
    (unless (%qpack-room-p encoder (max 0 (- (field-table-size table) capacity))
                           (field-table-size table) '())
      (error 'encoding-encode-error
             :message (format nil "capacity ~D would evict entries still in use" capacity)))
    (field-table-resize table capacity)
    (encode-prefix-integer capacity 5 :flags #x20 :into (slot-value encoder 'instructions))
    encoder))

(defun %qpack-insert (encoder name value static-name dynamic-name huffman)
  "Queue an insert instruction and add the entry: its absolute index."
  (let ((out (slot-value encoder 'instructions))
        (table (%qpack-table encoder)))
    (cond (static-name                  ; 11xxxxxx: name from the static table
           (encode-prefix-integer static-name 6 :flags #xc0 :into out))
          (dynamic-name                 ; 10xxxxxx: relative dynamic index
           (encode-prefix-integer (- (field-table-inserted table) 1 dynamic-name) 6
                                  :flags #x80 :into out))
          (t                            ; 01Hxxxxx: literal name
           (%write-field-string name out 6 #x40 huffman)))
    (%write-field-string value out 8 0 huffman)
    (field-table-insert table name value)))

(defun %qpack-write-indexed (out absolute base)
  (if (< absolute base)
      (encode-prefix-integer (- base 1 absolute) 6 :flags #x80 :into out) ; 10xxxxxx
      (encode-prefix-integer (- absolute base) 4 :flags #x10 :into out))) ; 0001xxxx

(defun %qpack-write-literal (out name value never huffman &key static-name dynamic-name base)
  (cond (static-name                    ; 01N1xxxx
         (encode-prefix-integer static-name 4 :flags (logior #x50 (if never #x20 0)) :into out))
        ((and dynamic-name (< dynamic-name base)) ; 01N0xxxx relative
         (encode-prefix-integer (- base 1 dynamic-name) 4 :flags (logior #x40 (if never #x20 0))
                                                          :into out))
        (dynamic-name                   ; 0000Nxxx post-base
         (encode-prefix-integer (- dynamic-name base) 3 :flags (if never #x08 0) :into out))
        (t                              ; 001NHxxx literal name
         (%write-field-string name out 4 (logior #x20 (if never #x10 0)) huffman)))
  (%write-field-string value out 8 0 huffman))

(defun %qpack-blocking-p (encoder stream-id)
  (let ((known (qpack-encoder-known-received-count encoder)))
    (some (lambda (section) (> (car section) known))
          (gethash stream-id (slot-value encoder 'sections)))))

(defun %qpack-blocking-count (encoder)
  (loop for stream-id being the hash-keys of (slot-value encoder 'sections)
        count (%qpack-blocking-p encoder stream-id)))

(defun qpack-encode-field-section (encoder stream-id fields &key into)
  "Encode FIELDS, a list of field lines (NAME VALUE &key INDEX HUFFMAN), as one
   RFC 9204 encoded field section for STREAM-ID. Appends to INTO (an octet
   vector with a fill pointer, fresh when NIL). Returns (values SECTION
   ENCODER-STREAM-OCTETS): the second value is every queued encoder stream
   instruction, to send before or with SECTION.
   Unacknowledged entries are referenced only while the peer's
   SETTINGS_QPACK_BLOCKED_STREAMS leaves room for this stream to block."
  (let* ((table (%qpack-table encoder))
         (base (field-table-inserted table))
         (known (qpack-encoder-known-received-count encoder))
         (may-block (or (%qpack-blocking-p encoder stream-id)
                        (< (%qpack-blocking-count encoder)
                           (qpack-encoder-blocked-streams encoder))))
         (limit (if may-block nil known))
         (required 0)
         (refs '())
         (body (%octet-buffer 64)))
    (flet ((note (absolute)
             (push absolute refs)
             (setf required (max required (1+ absolute)))))
      (dolist (field fields)
        (multiple-value-bind (name value index huffman)
            (%parse-field field (qpack-encoder-huffman encoder))
          (let ((never (eq index :never))
                (static-exact (gethash (cons name value) +qpack-static-by-field+))
                (static-name (gethash name +qpack-static-by-name+)))
            (block field
              (when (and static-exact (not never))
                (encode-prefix-integer static-exact 6 :flags #xc0 :into body) ; 11xxxxxx
                (return-from field))
              (multiple-value-bind (exact by-name) (field-table-find table name value :below limit)
                (when (and exact (not never))
                  (note exact)
                  (%qpack-write-indexed body exact base)
                  (return-from field))
                ;; No second copy of an entry still waiting for acknowledgment.
                (when (and (eq index t)
                           (null (field-table-find table name value))
                           (%qpack-room-p encoder (field-entry-size name value)
                                          (field-table-capacity table) refs))
                  (let ((new (%qpack-insert encoder name value static-name
                                            (and (not static-name)
                                                 (nth-value 1 (field-table-find table name value)))
                                            huffman)))
                    (when (and new may-block)
                      (note new)
                      (%qpack-write-indexed body new base)
                      (return-from field))
                    ;; The insert may have evicted the name entry found above.
                    (setf by-name (nth-value 1 (field-table-find table name value :below limit)))))
                (when (and by-name (not static-name))
                  (note by-name))
                (%qpack-write-literal body name value never huffman
                                      :static-name static-name
                                      :dynamic-name (and (not static-name) by-name)
                                      :base base)))))))
    (let ((out (or into (%octet-buffer (+ 4 (fill-pointer body))))))
      (cond ((zerop required)
             (vector-push-extend 0 out)
             (vector-push-extend 0 out))
            (t
             (let ((max-entries (floor (qpack-encoder-max-table-capacity encoder) 32)))
               (encode-prefix-integer (1+ (mod required (* 2 max-entries))) 8 :into out))
             (if (>= base required)
                 (encode-prefix-integer (- base required) 7 :into out)
                 (encode-prefix-integer (- required base 1) 7 :flags #x80 :into out))
             (let ((references (slot-value encoder 'references)))
               (dolist (absolute refs)
                 (incf (gethash absolute references 0))))
             (setf (gethash stream-id (slot-value encoder 'sections))
                   (append (gethash stream-id (slot-value encoder 'sections))
                           (list (cons required refs))))))
      (%append-octets out body 0 nil)
      (values out (qpack-encoder-take-instructions encoder)))))

(defun qpack-encoder-take-instructions (encoder)
  "Queued encoder stream octets (a simple octet vector, maybe empty); the
   queue empties."
  (%take-octets (slot-value encoder 'instructions)))

(defun %qpack-release (encoder section)
  (let ((references (slot-value encoder 'references)))
    (dolist (absolute (cdr section))
      (when (zerop (decf (gethash absolute references)))
        (remhash absolute references)))))

(defun %qpack-read-decoder-instruction (encoder buffer start)
  (let ((octet (aref buffer start))
        (end (fill-pointer buffer))
        (sections (slot-value encoder 'sections)))
    (cond
      ((logbitp 7 octet)                ; 1xxxxxxx Section Acknowledgment
       (multiple-value-bind (stream-id next)
           (%read-integer buffer start 7 end 'qpack-decoder-stream-error)
         (let ((section (pop (gethash stream-id sections))))
           (unless section
             (error 'qpack-decoder-stream-error
                    :message (format nil "section acknowledgment for stream ~D with none pending"
                                     stream-id)))
           (unless (gethash stream-id sections)
             (remhash stream-id sections))
           (with-slots (known-received-count) encoder
             (setf known-received-count (max known-received-count (car section))))
           (%qpack-release encoder section))
         next))
      ((logbitp 6 octet)                ; 01xxxxxx Stream Cancellation
       (multiple-value-bind (stream-id next)
           (%read-integer buffer start 6 end 'qpack-decoder-stream-error)
         (dolist (section (gethash stream-id sections))
           (%qpack-release encoder section))
         (remhash stream-id sections)
         next))
      (t                                ; 00xxxxxx Insert Count Increment
       (multiple-value-bind (increment next)
           (%read-integer buffer start 6 end 'qpack-decoder-stream-error)
         (with-slots (known-received-count) encoder
           (when (or (zerop increment)
                     (> (+ known-received-count increment)
                        (field-table-inserted (%qpack-table encoder))))
             (error 'qpack-decoder-stream-error
                    :message (format nil "insert count increment ~D (known ~D, inserted ~D)"
                                     increment known-received-count
                                     (field-table-inserted (%qpack-table encoder)))))
           (incf known-received-count increment))
         next)))))

(defun qpack-encoder-receive (encoder octets &key (start 0) end)
  "Process decoder stream OCTETS from the peer: Section Acknowledgment, Stream
   Cancellation, Insert Count Increment. A bad instruction signals
   QPACK-DECODER-STREAM-ERROR."
  (let ((buffer (slot-value encoder 'input)))
    (%append-octets buffer octets start end)
    (%consume-instructions buffer (lambda (buffer start)
                                    (%qpack-read-decoder-instruction encoder buffer start)))
    encoder))

;;; Decoder

(defclass qpack-decoder (encoding-backend)
  ((table :initform (make-field-table 0) :reader %qpack-table)
   (max-table-capacity :initarg :max-table-capacity :reader qpack-decoder-max-table-capacity
                       :documentation "SETTINGS_QPACK_MAX_TABLE_CAPACITY this side sent.")
   (blocked-streams :initarg :blocked-streams :reader qpack-decoder-blocked-streams
                    :documentation "SETTINGS_QPACK_BLOCKED_STREAMS this side sent.")
   (max-string-length :initarg :max-string-length :accessor qpack-decoder-max-string-length)
   (known-received-count :initform 0)
   (blocked :initform (make-hash-table)
            :documentation "Blocked stream id → its Required Insert Count.")
   (input :initform (%octet-buffer 64))
   (instructions :initform (%octet-buffer 16)))
  (:default-initargs :encoding :qpack :max-table-capacity 0 :blocked-streams 0
                     :max-string-length 65536)
  (:documentation "RFC 9204 decoder: field sections in, encoder stream in,
   decoder stream out."))

(defun make-qpack-decoder (&key (max-table-capacity 0) (blocked-streams 0) (max-string-length 65536))
  "QPACK decoder; MAX-TABLE-CAPACITY and BLOCKED-STREAMS are the values this side
   sends in SETTINGS_QPACK_MAX_TABLE_CAPACITY and SETTINGS_QPACK_BLOCKED_STREAMS."
  (make-instance 'qpack-decoder :max-table-capacity max-table-capacity
                                :blocked-streams blocked-streams
                                :max-string-length max-string-length))

(defmethod print-object ((decoder qpack-decoder) stream)
  (print-unreadable-object (decoder stream :type t :identity t)
    (let ((table (%qpack-table decoder)))
      (format stream "~D inserted, ~D blocked, ~D/~D octets"
              (field-table-inserted table) (hash-table-count (slot-value decoder 'blocked))
              (field-table-size table) (field-table-capacity table)))))

(defun qpack-decoder-insert-count (decoder)
  "Entries inserted into the dynamic table so far (the Insert Count)."
  (field-table-inserted (%qpack-table decoder)))

(defun qpack-decoder-entries (decoder)
  "Dynamic table entries, newest first, as (NAME VALUE) lists."
  (field-table-list (%qpack-table decoder)))

(defun %qpack-relative-entry (table relative error-type)
  "Entry RELATIVE places back from the newest (encoder stream indexing)."
  (or (field-table-get table (- (field-table-inserted table) 1 relative))
      (error error-type :message (format nil "relative index ~D is not in the table" relative))))

(defun %qpack-add (decoder name value)
  (let ((table (%qpack-table decoder)))
    (when (> (field-entry-size name value) (field-table-capacity table))
      (error 'qpack-encoder-stream-error
             :message (format nil "entry of ~D octets, table capacity ~D"
                              (field-entry-size name value) (field-table-capacity table))))
    (field-table-insert table name value)))

(defun %qpack-read-encoder-instruction (decoder buffer start)
  (let ((octet (aref buffer start))
        (end (fill-pointer buffer))
        (table (%qpack-table decoder))
        (max-length (qpack-decoder-max-string-length decoder)))
    (flet ((value-at (position)
             (%read-field-string buffer position end 8 max-length 'qpack-encoder-stream-error)))
      (cond
        ((logbitp 7 octet)              ; 1Txxxxxx Insert with Name Reference
         (multiple-value-bind (index next)
             (%read-integer buffer start 6 end 'qpack-encoder-stream-error)
           (let ((name (car (if (logbitp 6 octet)
                                (%qpack-static-entry index 'qpack-encoder-stream-error)
                                (%qpack-relative-entry table index 'qpack-encoder-stream-error)))))
             (multiple-value-bind (value next) (value-at next)
               (%qpack-add decoder name value)
               next))))
        ((logbitp 6 octet)              ; 01Hxxxxx Insert with Literal Name
         (multiple-value-bind (name next)
             (%read-field-string buffer start end 6 max-length 'qpack-encoder-stream-error)
           (multiple-value-bind (value next) (value-at next)
             (%qpack-add decoder name value)
             next)))
        ((logbitp 5 octet)              ; 001xxxxx Set Dynamic Table Capacity
         (multiple-value-bind (capacity next)
             (%read-integer buffer start 5 end 'qpack-encoder-stream-error)
           (when (> capacity (qpack-decoder-max-table-capacity decoder))
             (error 'qpack-encoder-stream-error
                    :message (format nil "table capacity ~D above our maximum ~D"
                                     capacity (qpack-decoder-max-table-capacity decoder))))
           (field-table-resize table capacity)
           next))
        (t                              ; 000xxxxx Duplicate
         (multiple-value-bind (index next)
             (%read-integer buffer start 5 end 'qpack-encoder-stream-error)
           (destructuring-bind (name . value)
               (%qpack-relative-entry table index 'qpack-encoder-stream-error)
             (%qpack-add decoder name value))
           next))))))

(defun qpack-decoder-receive (decoder octets &key (start 0) end)
  "Process encoder stream OCTETS from the peer. Returns the blocked stream ids
   whose field sections can now be decoded (call QPACK-DECODE-FIELD-SECTION
   for them again). A bad instruction signals QPACK-ENCODER-STREAM-ERROR."
  (let ((buffer (slot-value decoder 'input)))
    (%append-octets buffer octets start end)
    (%consume-instructions buffer (lambda (buffer start)
                                    (%qpack-read-encoder-instruction decoder buffer start)))
    (loop with inserted = (qpack-decoder-insert-count decoder)
          for stream-id being the hash-keys of (slot-value decoder 'blocked)
            using (hash-value required)
          when (<= required inserted)
            collect stream-id)))

(defun %qpack-required-insert-count (decoder encoded)
  "RFC 9204 §4.5.1.1: Required Insert Count from its encoded form."
  (let* ((max-entries (floor (qpack-decoder-max-table-capacity decoder) 32))
         (full-range (* 2 max-entries)))
    (when (zerop encoded)
      (return-from %qpack-required-insert-count 0))
    (when (> encoded full-range)
      (error 'qpack-decompression-failed
             :message (format nil "encoded Required Insert Count ~D, range ~D" encoded full-range)))
    (let* ((max-value (+ (qpack-decoder-insert-count decoder) max-entries))
           (max-wrapped (* full-range (floor max-value full-range)))
           (required (+ max-wrapped encoded -1)))
      (when (> required max-value)
        (when (<= required full-range)
          (error 'qpack-decompression-failed :message "bad Required Insert Count"))
        (decf required full-range))
      (when (zerop required)
        (error 'qpack-decompression-failed :message "Required Insert Count 0 encoded as non-zero"))
      required)))

(defun %qpack-dynamic-entry (table absolute required)
  (when (or (minusp absolute) (>= absolute required))
    (error 'qpack-decompression-failed
           :message (format nil "absolute index ~D outside the Required Insert Count ~D"
                            absolute required)))
  (or (field-table-get table absolute)
      (error 'qpack-decompression-failed
             :message (format nil "absolute index ~D was evicted" absolute))))

(defun %qpack-read-field-line (decoder octets start end base required)
  "One field line representation: (values FIELD NEXT)."
  (let ((octet (aref octets start))
        (table (%qpack-table decoder))
        (max-length (qpack-decoder-max-string-length decoder)))
    (flet ((field (entry never) (if never
                                    (list (car entry) (cdr entry) :index :never)
                                    (list (car entry) (cdr entry))))
           (integer (bits) (%read-integer octets start bits end 'qpack-decompression-failed))
           (value-at (position)
             (%read-field-string octets position end 8 max-length 'qpack-decompression-failed)))
      (cond
        ((logbitp 7 octet)              ; 1Txxxxxx Indexed Field Line
         (multiple-value-bind (index next) (integer 6)
           (values (field (if (logbitp 6 octet)
                              (%qpack-static-entry index 'qpack-decompression-failed)
                              (%qpack-dynamic-entry table (- base 1 index) required))
                          nil)
                   next)))
        ((logbitp 6 octet)              ; 01NTxxxx Literal with Name Reference
         (multiple-value-bind (index next) (integer 4)
           (let ((name (car (if (logbitp 4 octet)
                                (%qpack-static-entry index 'qpack-decompression-failed)
                                (%qpack-dynamic-entry table (- base 1 index) required)))))
             (multiple-value-bind (value next) (value-at next)
               (values (field (cons name value) (logbitp 5 octet)) next)))))
        ((logbitp 5 octet)              ; 001NHxxx Literal with Literal Name
         (multiple-value-bind (name next)
             (%read-field-string octets start end 4 max-length 'qpack-decompression-failed)
           (multiple-value-bind (value next) (value-at next)
             (values (field (cons name value) (logbitp 4 octet)) next))))
        ((logbitp 4 octet)              ; 0001xxxx Indexed with Post-Base Index
         (multiple-value-bind (index next) (integer 4)
           (values (field (%qpack-dynamic-entry table (+ base index) required) nil) next)))
        (t                              ; 0000Nxxx Literal with Post-Base Name Reference
         (multiple-value-bind (index next) (integer 3)
           (let ((name (car (%qpack-dynamic-entry table (+ base index) required))))
             (multiple-value-bind (value next) (value-at next)
               (values (field (cons name value) (logbitp 3 octet)) next)))))))))

(defun qpack-decode-field-section (decoder stream-id octets &key (start 0) end)
  "Decode the RFC 9204 encoded field section in OCTETS between START and END,
   received on STREAM-ID. Returns (values FIELDS STATUS): FIELDS lists (NAME
   VALUE) in order, with :INDEX :NEVER after a never-indexed literal, and
   STATUS is NIL. When the section needs entries the encoder stream has not
   brought yet, returns (values NIL :BLOCKED): call again with the same octets
   once QPACK-DECODER-RECEIVE lists STREAM-ID. A section that cannot be decoded,
   or one stream more blocked than SETTINGS_QPACK_BLOCKED_STREAMS allows,
   signals QPACK-DECOMPRESSION-FAILED."
  (let ((end (or end (length octets)))
        (blocked (slot-value decoder 'blocked)))
    (handler-case
        (multiple-value-bind (encoded position)
            (%read-integer octets start 8 end 'qpack-decompression-failed)
          (let ((required (%qpack-required-insert-count decoder encoded)))
            (when (>= position end)
              (error 'encoding-truncated-input :position position))
            (multiple-value-bind (delta sign position)
                (let ((sign (logbitp 7 (aref octets position))))
                  (multiple-value-bind (delta next)
                      (%read-integer octets position 7 end 'qpack-decompression-failed)
                    (values delta sign next)))
              (let ((base (if sign (- required delta 1) (+ required delta))))
                (when (and sign (<= required delta))
                  (error 'qpack-decompression-failed :message "negative Base"))
                (when (> required (qpack-decoder-insert-count decoder))
                  (unless (or (gethash stream-id blocked)
                              (< (hash-table-count blocked) (qpack-decoder-blocked-streams decoder)))
                    (error 'qpack-decompression-failed
                           :message (format nil "more than ~D blocked streams"
                                            (qpack-decoder-blocked-streams decoder))))
                  (setf (gethash stream-id blocked) required)
                  (return-from qpack-decode-field-section (values nil :blocked)))
                (remhash stream-id blocked)
                (let ((fields '()))
                  (loop while (< position end)
                        do (multiple-value-bind (field next)
                               (%qpack-read-field-line decoder octets position end base required)
                             (push field fields)
                             (setf position next)))
                  (when (plusp required)
                    (encode-prefix-integer stream-id 7 :flags #x80
                                                       :into (slot-value decoder 'instructions))
                    (with-slots (known-received-count) decoder
                      (setf known-received-count (max known-received-count required))))
                  (values (nreverse fields) nil))))))
      (encoding-truncated-input ()
        (error 'qpack-decompression-failed :message "field section cut off")))))

(defun qpack-decoder-cancel-stream (decoder stream-id)
  "STREAM-ID was reset or abandoned: forget its blocked section and queue a
   Stream Cancellation (RFC 9204 §4.4.2)."
  (remhash stream-id (slot-value decoder 'blocked))
  (when (plusp (qpack-decoder-max-table-capacity decoder))
    (encode-prefix-integer stream-id 6 :flags #x40 :into (slot-value decoder 'instructions)))
  decoder)

(defun qpack-decoder-take-instructions (decoder)
  "Decoder stream octets to send (a simple octet vector, maybe empty): queued
   Section Acknowledgments and Stream Cancellations, then an Insert Count
   Increment for inserts the encoder cannot know about yet."
  (with-slots (known-received-count instructions) decoder
    (let ((increment (- (qpack-decoder-insert-count decoder) known-received-count)))
      (when (plusp increment)
        (encode-prefix-integer increment 6 :into instructions)
        (setf known-received-count (qpack-decoder-insert-count decoder))))
    (%take-octets instructions)))
