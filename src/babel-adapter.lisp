(in-package #:encoding-protocol)

;;; Babel adapter (#51): the only file that names unexported Babel symbols.
;;; Charset definition (DEFINE-CHARACTER-ENCODING and the coder macros), the
;;; enumerated list and mapping tables are internal to Babel 0.5.0; a Babel
;;; update that renames them breaks here and nowhere else. Long term the
;;; charset tables become our own and this file goes (#14).
;;; tests/babel-adapter-test.lisp checks that no other file names them.

(defmacro %babel-define-character-encoding (name documentation &rest options)
  `(babel-encodings::define-character-encoding ,name ,documentation ,@options))

(defmacro %babel-define-decoder (name lambda-list &body body)
  `(babel-encodings::define-decoder ,name ,lambda-list ,@body))

(defmacro %babel-define-encoder (name lambda-list &body body)
  `(babel-encodings::define-encoder ,name ,lambda-list ,@body))

(defmacro %babel-define-code-point-counter (name lambda-list &body body)
  `(babel-encodings::define-code-point-counter ,name ,lambda-list ,@body))

(defmacro %babel-define-octet-counter (name lambda-list &body body)
  `(babel-encodings::define-octet-counter ,name ,lambda-list ,@body))

(defmacro %babel-define-unibyte-decoder (name lambda-list &body body)
  `(babel-encodings::define-unibyte-decoder ,name ,lambda-list ,@body))

(defmacro %babel-define-unibyte-encoder (name lambda-list &body body)
  `(babel-encodings::define-unibyte-encoder ,name ,lambda-list ,@body))

(defmacro %babel-handle-error (&rest args)
  "Babel's coding-error signal, inside the body of a unibyte coder (a local
   macro there)."
  `(babel-encodings::handle-error ,@args))

(defun %babel-unlist-encoding (name)
  "Remove NAME from Babel's enumerated *SUPPORTED-CHARACTER-ENCODINGS*."
  (setf babel-encodings::*supported-character-encodings*
        (remove name babel-encodings::*supported-character-encodings*))
  name)

(defun %babel-remove-abstract-mapping (name)
  "Remove NAME's abstract mapping, the default set of INSTANTIATE-CONCRETE-MAPPINGS."
  (remhash name babel-encodings::*abstract-mappings*)
  name)

(defun %babel-abstract-mapping-names ()
  "Names that have an abstract mapping in Babel."
  (alexandria:hash-table-keys babel-encodings::*abstract-mappings*))

(defun %babel-global-tables ()
  "Babel's global tables a charset system adds to, as symbols. Babel reads
   each through its variable on every call, so a load can bind private
   copies and publish them on success."
  (list 'babel-encodings::*supported-character-encodings*
        'babel-encodings::*character-encodings*
        'babel-encodings::*abstract-mappings*
        'babel::*string-vector-mappings*
        #+sbcl 'babel::*simple-base-string-vector-mappings*))

(defun %babel-string-vector-mappings ()
  "The concrete mappings Babel's string functions use."
  babel::*string-vector-mappings*)

;;; Driving a charset's own coders (#105): lookup, report mode, stepping over
;;; bad input. Exported Babel names, but how they are driven lives here.

(defun %babel-encoding-shape (babel-name)
  "(values CODE-UNIT-SIZE MAX-UNITS-PER-CHAR) of the Babel encoding BABEL-NAME."
  (let ((encoding (babel-encodings:get-character-encoding babel-name)))
    (values (babel-encodings:enc-code-unit-size encoding)
            (babel-encodings:enc-max-units-per-char encoding))))

(defun %babel-coders (babel-name)
  "(values COUNTER DECODER ENCODER MAX-UNITS) of the Babel encoding BABEL-NAME,
   for octet vectors and strings: its code-point counter, decoder and encoder
   functions and the octets of its longest character."
  (let ((mapping (babel-encodings:lookup-mapping (%babel-string-vector-mappings) babel-name)))
    (values (babel-encodings:code-point-counter mapping)
            (babel-encodings:decoder mapping)
            (babel-encodings:encoder mapping)
            (nth-value 1 (%babel-encoding-shape babel-name)))))

(defun %babel-count-code-points (counter octets start end max)
  "Run the code-point COUNTER over OCTETS [START, END), at most MAX code
   points (0: no limit), in report mode (replacement mode would hide the
   reports, #89), stepping over each ill-formed unit. Never signals.
   → (values STOP CUT BAD): where counting stopped; the position of a
   character END cuts short when that was the last report, else NIL; true
   when an ill-formed unit was seen. A report without a USE-VALUE restart
   stops at END, BAD true."
  (let ((cut nil) (bad nil))
    (multiple-value-bind (count stop)
        (handler-bind ((babel-encodings:character-decoding-error
                         (lambda (e)
                           (if (typep e 'babel-encodings:end-of-input-in-character)
                               (setf cut (babel-encodings:character-coding-error-position e))
                               (setf cut nil bad t))
                           (let ((restart (find-restart 'use-value e)))
                             (if restart
                                 (invoke-restart restart #xfffd)
                                 (return-from %babel-count-code-points
                                   (values end cut (or bad (null cut)))))))))
          (let ((babel-encodings:*suppress-character-coding-errors* nil))
            (funcall counter octets start end max)))
      (declare (ignore count))
      (values stop cut bad))))

(defun %babel-encode-code-point (encoder chars n out)
  "Encode CHARS [0, N), one code point, with ENCODER into OUT from 0, in
   report mode. → the octet count, or NIL when the charset cannot hold it."
  (handler-case
      (let ((babel-encodings:*suppress-character-coding-errors* nil))
        (funcall encoder chars 0 n out 0))
    (babel-encodings:character-encoding-error () nil)))

#+sbcl
(defun %babel-simple-base-string-vector-mappings ()
  "The concrete mappings Babel's string functions use for SIMPLE-BASE-STRING (SBCL)."
  babel::*simple-base-string-vector-mappings*)
