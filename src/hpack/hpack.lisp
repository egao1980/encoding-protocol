(in-package #:encoding-protocol)

;;; RFC 7541 HPACK. One HPACK-BACKEND per connection and direction: the
;;; encoder's and the decoder's dynamic tables change with every header block,
;;; so a backend is never shared and blocks go through it in order.

(defparameter +hpack-static-by-field+ (nth-value 0 (%static-index +hpack-static-table+ 1)))
(defparameter +hpack-static-by-name+ (nth-value 1 (%static-index +hpack-static-table+ 1)))
(defconstant +hpack-static-count+ 61)

(defclass hpack-backend (encoding-backend)
  ((table :reader %hpack-table)
   (max-table-size :initarg :max-table-size :accessor hpack-backend-max-table-size
                   :documentation "Largest table size a decoder accepts in a Dynamic
                   Table Size Update: SETTINGS_HEADER_TABLE_SIZE this side sent.")
   (pending-min :initform nil)
   (pending-final :initform nil)
   (huffman :initarg :huffman :accessor hpack-backend-huffman
            :documentation "Default Huffman use for string literals: T, NIL or :SHORTER.")
   (max-string-length :initarg :max-string-length :accessor hpack-backend-max-string-length
                      :documentation "Longest string literal the decoder accepts, in
                      octets (RFC 7541 §7.4)."))
  (:default-initargs :encoding :hpack :max-table-size 4096 :huffman :shorter
                     :max-string-length 65536)
  (:documentation "RFC 7541 header block encoder or decoder with its dynamic table.
   One per connection and direction; not thread-safe, never shared."))

(defmethod initialize-instance :after ((backend hpack-backend) &key)
  (setf (slot-value backend 'table)
        (make-field-table (hpack-backend-max-table-size backend))))

(defun make-hpack-backend (&key (max-table-size 4096) (huffman :shorter) (max-string-length 65536))
  "HPACK encoder or decoder whose dynamic table starts at MAX-TABLE-SIZE octets
   (4096 is the HTTP/2 initial SETTINGS_HEADER_TABLE_SIZE)."
  (make-instance 'hpack-backend :max-table-size max-table-size :huffman huffman
                                :max-string-length max-string-length))

(defmethod print-object ((backend hpack-backend) stream)
  (print-unreadable-object (backend stream :type t :identity t)
    (let ((table (%hpack-table backend)))
      (format stream "~D entr~:@P, ~D/~D octets"
              (field-table-count table) (field-table-size table)
              (field-table-capacity table)))))

(defun hpack-backend-table-size (backend)
  "Current dynamic table size limit (capacity) in octets."
  (field-table-capacity (%hpack-table backend)))

(defun hpack-backend-entries (backend)
  "Dynamic table entries, newest (HPACK index 62) first, as (NAME VALUE) lists."
  (field-table-list (%hpack-table backend)))

(defun hpack-change-table-size (backend size)
  "Encoder side: the peer's SETTINGS_HEADER_TABLE_SIZE is now SIZE. The table
   shrinks now, and the next block starts with the Dynamic Table Size Update(s)
   RFC 7541 §4.2 asks for: the smallest size since the last block, then SIZE."
  (check-type size (integer 0))
  (with-slots (pending-min pending-final) backend
    (unless (and (null pending-min) (= size (hpack-backend-table-size backend)))
      (setf pending-min (min (or pending-min size) size)
            pending-final size)))
  (setf (hpack-backend-max-table-size backend) size)
  (field-table-resize (%hpack-table backend) size)
  backend)

;;; Encoding

(defun %hpack-index-of (table absolute)
  (+ +hpack-static-count+ (- (field-table-inserted table) absolute)))

(defun %hpack-find (table name value)
  "(values EXACT NAME-ONLY) as HPACK indices, static table first."
  (let ((exact (gethash (cons name value) +hpack-static-by-field+))
        (by-name (gethash name +hpack-static-by-name+)))
    (when (and table (not exact))
      (multiple-value-bind (dynamic-exact dynamic-name) (field-table-find table name value)
        (when dynamic-exact
          (setf exact (%hpack-index-of table dynamic-exact)))
        (when (and dynamic-name (not by-name))
          (setf by-name (%hpack-index-of table dynamic-name)))))
    (values exact by-name)))

(defun %hpack-encode-field (table field out default-huffman)
  (multiple-value-bind (name value index huffman) (%parse-field field default-huffman)
    (when (and (null table) (eq index t))
      (setf index nil))
    (multiple-value-bind (exact by-name) (%hpack-find table name value)
      (if (and exact (not (eq index :never)))
          (%write-prefixed out "1xxxxxxx" exact)              ; §6.1 Indexed
          ;; Index 0: the name follows as a string literal.
          (let ((name-index (or by-name 0)))
            (if (eq index t)
                (%write-prefixed out "01xxxxxx" name-index)   ; §6.2.1 incremental indexing
                (%write-prefixed out "000Nxxxx" name-index    ; §6.2.2 without / §6.2.3 never
                                 :n (eq index :never)))
            (unless by-name
              (%write-prefixed-string out "hxxxxxxx" name huffman))
            (%write-prefixed-string out "hxxxxxxx" value huffman)
            (when (eq index t)
              (field-table-insert table name value)))))))

(defun hpack-encode-fields (backend fields &key into)
  "Encode FIELDS, a list of field lines (NAME VALUE &key INDEX HUFFMAN), as one
   RFC 7541 header block. Appends to INTO (an octet vector with a fill pointer,
   fresh when NIL) and returns it. BACKEND NIL encodes without a dynamic table
   (static references and literals only)."
  (let ((out (or into (%octet-buffer 64)))
        (table (and backend (%hpack-table backend))))
    (when backend
      (with-slots (pending-min pending-final) backend
        (when pending-min                 ; §6.3 Dynamic Table Size Update
          (%write-prefixed out "001xxxxx" pending-min)
          (when (/= pending-min pending-final)
            (%write-prefixed out "001xxxxx" pending-final))
          (setf pending-min nil pending-final nil))))
    (dolist (field fields out)
      (%hpack-encode-field table field out
                           (if backend (hpack-backend-huffman backend) :shorter)))))

;;; Decoding

(defun %hpack-entry (table index)
  "Field (NAME VALUE) at HPACK INDEX."
  (cond ((zerop index)
         (error 'hpack-decode-error :message "index 0"))
        ((<= index +hpack-static-count+)
         (destructuring-bind (name . value) (aref +hpack-static-table+ (1- index))
           (list name value)))
        (t
         (let ((entry (field-table-get table (- (field-table-inserted table)
                                                (- index +hpack-static-count+)))))
           (unless entry
             (error 'hpack-decode-error
                    :message (format nil "index ~D is past the dynamic table (~D entries)"
                                     index (field-table-count table))))
           (list (car entry) (cdr entry))))))

(defun %hpack-read-literal (table octets start end bits max-length)
  "Literal representation with an index of BITS bits: (values NAME VALUE NEXT)."
  (multiple-value-bind (index next) (decode-prefix-integer octets start bits :end end)
    (multiple-value-bind (name next)
        (if (zerop index)
            (%read-field-string octets next end 8 max-length)
            (values (first (%hpack-entry table index)) next))
      (multiple-value-bind (value next)
          (%read-field-string octets next end 8 max-length)
        (values name value next)))))

(defun %hpack-read (backend octets start end max-length seen-field)
  "One representation at START (RFC 7541 §6): (values FIELD NEXT), FIELD NIL
   for a size update. The table changes only once the representation is
   complete."
  (let ((table (%hpack-table backend)))
    (%prefix-case (octets start :width bits)
      ("1xxxxxxx" ()                    ; §6.1 Indexed Header Field
       (multiple-value-bind (index next) (decode-prefix-integer octets start bits :end end)
         (values (%hpack-entry table index) next)))
      ("01xxxxxx" ()                    ; §6.2.1 Literal with Incremental Indexing
       (multiple-value-bind (name value next)
           (%hpack-read-literal table octets start end bits max-length)
         (field-table-insert table name value)
         (values (list name value) next)))
      ("001xxxxx" ()                    ; §6.3 Dynamic Table Size Update
       (multiple-value-bind (size next) (decode-prefix-integer octets start bits :end end)
         (when seen-field
           (error 'hpack-decode-error
                  :message "dynamic table size update after a field (RFC 7541 §4.2)"))
         (when (> size (hpack-backend-max-table-size backend))
           (error 'hpack-decode-error
                  :message (format nil "table size update to ~D, limit ~D"
                                   size (hpack-backend-max-table-size backend))))
         (field-table-resize table size)
         (values nil next)))
      ("000Nxxxx" (never)               ; §6.2.2 without / §6.2.3 Never Indexed
       (multiple-value-bind (name value next)
           (%hpack-read-literal table octets start end bits max-length)
         (values (if never
                     (list name value :index :never)
                     (list name value))
                 next))))))

(defun hpack-decode-fields (backend octets &key (start 0) end function partial
                                                (max-string-length
                                                 (hpack-backend-max-string-length backend)))
  "Decode the RFC 7541 header block in OCTETS between START and END.
   Returns (values FIELDS NEXT). FIELDS lists (NAME VALUE) in order, with
   :INDEX :NEVER after a never-indexed literal. With FUNCTION, each field goes
   to (FUNCALL FUNCTION NAME VALUE) instead and FIELDS is NIL.
   NEXT is NIL when the whole range decoded. With PARTIAL true, a
   representation cut off at END is left alone and NEXT is its start: decode
   from there once more octets came (an HTTP/2 CONTINUATION frame). Without
   PARTIAL that is an HPACK-DECODE-ERROR, as is every other failure; the
   dynamic table is then out of step and the connection has to close."
  (let ((end (or end (length octets)))
        (fields '())
        (seen-field nil))
    (%check-octet-range start end (length octets))
    (loop with position = start
          while (< position end)
          do (multiple-value-bind (field next)
                 (handler-case (%with-field-errors (hpack-decode-error)
                                 (%hpack-read backend octets position end max-string-length seen-field))
                   (encoding-truncated-input ()
                     (if partial
                         (return-from hpack-decode-fields (values (nreverse fields) position))
                         (error 'hpack-decode-error
                                :message (format nil "header block cut off at octet ~D"
                                                 position)))))
               (setf position next)
               (when field
                 (setf seen-field t)
                 (if function
                     (funcall function (first field) (second field))
                     (push field fields)))))
    (values (nreverse fields) nil)))
