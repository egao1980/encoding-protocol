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

#+sbcl
(defun %babel-simple-base-string-vector-mappings ()
  "The concrete mappings Babel's string functions use for SIMPLE-BASE-STRING (SBCL)."
  babel::*simple-base-string-vector-mappings*)
