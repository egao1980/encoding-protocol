(in-package #:encoding-protocol)

(define-condition encoding-error (error)
  ((message :initarg :message :reader encoding-error-message :initform nil)
   (cause :initarg :cause :reader encoding-error-cause :initform nil
          :documentation "The condition this error translates (a backend's own error), or NIL."))
  (:report (lambda (c s)
             (format s "Encoding error~@[: ~A~]" (encoding-error-message c)))))

(define-condition encoding-encode-error (encoding-error) ())

(define-condition encoding-decode-error (encoding-error)
  ((character :initarg :character :reader encoding-decode-error-character :initform nil)
   (source :initarg :source :reader encoding-decode-error-source :initform nil
           :documentation "The octets or text being decoded, when known.")
   (position :initarg :position :reader encoding-decode-error-position :initform nil
             :documentation "Index in SOURCE where the bad item starts, when known."))
  (:report (lambda (c s)
             (let ((source (encoding-decode-error-source c))
                   (position (encoding-decode-error-position c)))
               (format s "Encoding error~@[ at ~D~]~@[: ~A~]~@[ (~{~2,'0X~^ ~})~]"
                       position (encoding-error-message c)
                       (and (typep source '(vector (unsigned-byte 8)))
                            position (< -1 position (length source))
                            (coerce (subseq source position
                                            (min (length source) (+ position 4)))
                                    'list))))))
  (:documentation "Input cannot be decoded. SOURCE and POSITION locate the bad
   item when the decoder knows them; the message does not repeat them."))

(define-condition encoding-unknown-encoding (encoding-error)
  ((encoding :initarg :encoding :reader encoding-unknown-encoding-encoding)
   (system :initarg :system :initform nil :reader encoding-unknown-encoding-system
           :documentation "ASDF system that provides ENCODING, when one does.")
   (load-error :initarg :load-error :initform nil
               :reader encoding-unknown-encoding-load-error
               :documentation "The condition from loading SYSTEM, when that failed."))
  (:report (lambda (c s)
             (format s "Unknown encoding ~S~@[: ~A~]"
                     (encoding-unknown-encoding-encoding c)
                     (encoding-error-message c))
             (let ((system (encoding-unknown-encoding-system c))
                   (load-error (encoding-unknown-encoding-load-error c)))
               (cond (load-error (format s " (loading ~S failed: ~A)" system load-error))
                     (system (format s " (load the ASDF system ~S)" system)))))))

(define-condition encoding-transcode-error (encoding-error)
  ((encoding :initarg :encoding :reader encoding-transcode-error-encoding :initform nil))
  (:report (lambda (c s)
             (format s "Transcode error~@[ (~S)~]~@[: ~A~]"
                     (encoding-transcode-error-encoding c)
                     (encoding-error-message c)))))

(define-condition encoding-truncated-input (encoding-decode-error)
  ((position :initarg :position :initform nil :reader encoding-truncated-input-position
             :documentation "Index where the unfinished item starts."))
  (:documentation "Input ended inside an item (a prefixed integer, a string literal,
   an HPACK representation). More octets may complete it."))

(define-condition leb128-decode-error (encoding-decode-error)
  ((position :initarg :position :initform nil :reader leb128-decode-error-position
             :documentation "Index of the integer's first octet.")
   (bits :initarg :bits :initform nil :reader leb128-decode-error-bits
         :documentation "The width the caller asked for; NIL when unbounded."))
  (:report (lambda (c s)
             (format s "~(~A~)~@[ at ~D~]~@[ (bits ~D)~]~@[: ~A~]"
                     (type-of c) (leb128-decode-error-position c)
                     (leb128-decode-error-bits c) (encoding-error-message c))))
  (:documentation "A LEB128 integer cannot be decoded."))

(define-condition leb128-too-long (leb128-decode-error) ()
  (:documentation "More octets than ceiling(BITS/7): the last allowed octet has its
   continuation bit set."))

(define-condition leb128-too-large (leb128-decode-error) ()
  (:documentation "The value does not fit BITS: unused bits of the last octet are not
   zero (unsigned) or copies of the sign bit (signed)."))

(define-condition leb128-truncated (leb128-decode-error encoding-truncated-input) ()
  (:documentation "Input ended inside a LEB128 integer. Both position readers return
   the index of its first octet."))

(define-condition html-parse-issue (condition)
  ((code :initarg :code :reader html-parse-issue-code)
   (position :initarg :position :initform nil :reader html-parse-issue-position))
  (:report (lambda (c s)
             (format s "HTML parse error ~(~A~)~@[ at ~D~]"
                     (html-parse-issue-code c) (html-parse-issue-position c))))
  (:documentation "A WHATWG parse error a browser recovers from, met while
decoding HTML character references: SIGNALled, not an error, so decoding
goes on when nothing handles it. CODE is the spec's error code as a keyword
(:missing-semicolon-after-character-reference), POSITION the index in the
input where the reference starts."))

;;; Header compression (RFC 7541 HPACK, RFC 9204 QPACK). A failure leaves the
;;; peers' dynamic tables out of step, so the connection cannot go on: CODE is
;;; the wire error code the connection closes with.

(define-condition field-compression-error (encoding-decode-error)
  ((code :initarg :code :reader field-compression-error-code
         :documentation "Wire error code: HTTP/2 COMPRESSION_ERROR or a QPACK code."))
  (:report (lambda (c s)
             (format s "~A (code #x~X)~@[: ~A~]"
                     (type-of c) (field-compression-error-code c)
                     (encoding-error-message c)))))

(define-condition hpack-decode-error (field-compression-error) ()
  (:default-initargs :code #x9)
  (:documentation "RFC 7541 decoding failed. HTTP/2 closes the connection with
   COMPRESSION_ERROR (0x9)."))

(define-condition qpack-decompression-failed (field-compression-error) ()
  (:default-initargs :code #x200)
  (:documentation "RFC 9204 §6: an encoded field section cannot be decoded
   (QPACK_DECOMPRESSION_FAILED, 0x200)."))

(define-condition qpack-encoder-stream-error (field-compression-error) ()
  (:default-initargs :code #x201)
  (:documentation "RFC 9204 §6: a bad encoder stream instruction
   (QPACK_ENCODER_STREAM_ERROR, 0x201)."))

(define-condition qpack-decoder-stream-error (field-compression-error) ()
  (:default-initargs :code #x202)
  (:documentation "RFC 9204 §6: a bad decoder stream instruction
   (QPACK_DECODER_STREAM_ERROR, 0x202)."))

(defun %decode-error (message &key (type 'encoding-decode-error) source position character
                                cause continue-report use-value-report)
  "Signal TYPE (an ENCODING-DECODE-ERROR) with MESSAGE and the given data.
   CONTINUE-REPORT and USE-VALUE-REPORT, when given, offer the CONTINUE and
   USE-VALUE restarts with those reports. → (values :continue nil) or
   (values :use-value VALUE) when a handler invokes one; the caller acts on it."
  (restart-case (error type :message message :source source :position position
                            :character character :cause cause)
    (continue ()
      :test (lambda (c) (declare (ignore c)) continue-report)
      :report (lambda (s) (write-string continue-report s))
      (values :continue nil))
    (use-value (value)
      :test (lambda (c) (declare (ignore c)) use-value-report)
      :report (lambda (s) (write-string use-value-report s))
      :interactive (lambda ()
                     (format *query-io* "Value (evaluated): ")
                     (force-output *query-io*)
                     (list (eval (read *query-io*))))
      (values :use-value value))))
