(in-package #:encoding-protocol/tests)

;;; Base16 fast path (#25). Python's bytes.hex() / bytes.fromhex() answers:
;;; tools/gen-base16-fixtures.py writes tests/fixtures/base16.sexp.

(defun base16-fixture ()
  (with-open-file (in (asdf:system-relative-pathname
                       "encoding-protocol" "tests/fixtures/base16.sexp")
                      :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*read-eval* nil)
            (*package* (find-package '#:encoding-protocol/tests)))
        (list (read in) (read in))))))

(defun random-octets (n)
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v) (setf (aref v i) (random 256)))))

(defun reference-hex (octets &optional (case :upper))
  "Plain FORMAT loop, the reference."
  (let ((hex (with-output-to-string (out)
               (loop for b across octets do (format out "~2,'0X" b)))))
    (if (eq case :lower) (string-downcase hex) hex)))

(defun vector-kinds (octets)
  "OCTETS as a simple vector, an adjustable one with a fill pointer, a
   displaced one and a (VECTOR T)."
  (let ((n (length octets)))
    (list octets
          (make-array n :element-type '(unsigned-byte 8) :adjustable t
                        :fill-pointer n :initial-contents octets)
          (let ((big (make-array (+ n 3) :element-type '(unsigned-byte 8)
                                         :initial-element 9)))
            (replace big octets :start1 2)
            (make-array n :element-type '(unsigned-byte 8) :displaced-to big
                          :displaced-index-offset 2))
          (coerce octets 'simple-vector))))

(deftest base16-matches-python
  (destructuring-bind (encodes decodes) (base16-fixture)
    (ok (> (length encodes) 20))
    (ok (every (lambda (row)
                 (destructuring-bind (bytes hex) row
                   (let ((v (coerce bytes '(simple-array (unsigned-byte 8) (*)))))
                     (and (string= hex (encode-base16 v :case :lower))
                          (string= (string-upcase hex) (encode v :encoding :base16))
                          (equalp v (decode hex :encoding :base16))
                          (equalp v (decode (string-upcase hex) :encoding :base16 :strict t))
                          (equalp v (decode-base16 hex :strict t))))))
               encodes)
        "bytes.hex() round trips")
    (loop for (input expected) in decodes
          do (if (eq expected :error)
                 (ok (signals (decode input :encoding :base16 :strict t)
                              'encoding-decode-error)
                     (format nil "fromhex rejects ~S" input))
                 (let ((v (coerce expected '(vector (unsigned-byte 8)))))
                   (ok (and (equalp v (decode input :encoding :base16))
                            (equalp v (decode input :encoding :base16 :strict t))
                            (equalp v (decode-base16 input)))
                       (format nil "fromhex ~S" input)))))))

(deftest base16-every-byte-value
  (let ((all (make-array 256 :element-type '(unsigned-byte 8))))
    (dotimes (i 256) (setf (aref all i) i))
    (ok (string= (reference-hex all) (encode all :encoding :base16)))
    (ok (string= (reference-hex all :lower) (encode-base16 all :case :lower)))
    (ok (string= (reference-hex all) (encode-base16 all :case :upper)))
    (ok (equalp all (decode (reference-hex all) :encoding :base16)))
    (ok (equalp all (decode (reference-hex all :lower) :encoding :base16)))
    (ok (equalp all (decode-base16 (reference-hex all :lower) :strict t)))))

(deftest base16-random-round-trips
  (let ((*random-state* (make-random-state t)))
    (dotimes (k 60)
      (let* ((n (if (< k 4) (nth k '(0 1 4095 4096)) (random 4097)))
             (v (random-octets n))
             (upper (reference-hex v))
             (lower (string-downcase upper))
             (good t))
        (dolist (x (vector-kinds v))
          (unless (and (string= upper (encode x :encoding :base16))
                       (string= upper (encode x :encoding :hex))
                       (string= lower (encode-base16 x :case :lower))
                       (string= upper (encode-base16 x)))
            (setf good nil)))
        (unless (and (equalp v (decode upper :encoding :base16))
                     (equalp v (decode lower :encoding :base16 :strict t))
                     (equalp v (decode-base16 lower)))
          (setf good nil))
        (ok good (format nil "length ~D" n))))))

(deftest base16-result-types
  (let ((v (random-octets 33)))
    (ok (typep (encode v :encoding :base16) '(simple-array character (*))))
    (ok (typep (encode-base16 v :case :lower) '(simple-array character (*))))
    (ok (typep (encode (second (vector-kinds v)) :encoding :base16)
               '(simple-array character (*))))
    (ok (typep (decode (encode v :encoding :base16) :encoding :base16)
               '(vector (unsigned-byte 8))))
    (ok (typep (decode-base16 "00ff") '(simple-array (unsigned-byte 8) (*))))
    (ok (string= "" (encode (octets) :encoding :base16)))
    (ok (equalp (octets) (decode "" :encoding :base16 :strict t)))))

(deftest base16-start-end
  (let* ((v (random-octets 40))
         (hex (reference-hex v)))
    (ok (string= (subseq hex 10 30) (encode-base16 v :start 5 :end 15)))
    (ok (string= (subseq hex 10) (encode-base16 v :start 5)))
    (ok (string= (string-downcase (subseq hex 0 8)) (encode-base16 v :end 4 :case :lower)))
    (ok (string= "" (encode-base16 v :start 7 :end 7)))
    (dolist (x (vector-kinds v))
      (ok (string= (subseq hex 2 20) (encode-base16 x :start 1 :end 10))))
    (ok (equalp (subseq v 5 15) (decode-base16 hex :start 10 :end 30)))
    (ok (equalp (subseq v 3) (decode-base16 (string-downcase hex) :start 6)))
    (ok (signals (encode-base16 v :start 41) 'error))
    (ok (signals (encode-base16 v :start 10 :end 5) 'error))
    (ok (signals (decode-base16 hex :end 81) 'error))))

(deftest base16-case-option
  (let ((v (octets #xAB #xCD #xEF)))
    (ok (string= "ABCDEF" (encode-base16 v)))
    (ok (string= "abcdef" (encode-base16 v :case :lower)))
    (ok (signals (encode-base16 v :case :title) 'type-error))))

(deftest base16-decode-odd-and-invalid
  ;; Lenient: whitespace is skipped and a dangling digit is dropped.
  (ok (equalp (octets #x12 #x34) (decode "12 3 4" :encoding :base16)))
  (ok (equalp (octets #x12) (decode "123" :encoding :base16)))
  (ok (equalp (octets #x12) (decode-base16 "123")))
  (ok (equalp (octets #x12 #x34) (decode (format nil "12~C~C34" #\Return #\Newline)
                                         :encoding :base16)))
  ;; Strict: both are errors.
  (ok (signals (decode "12 34" :encoding :base16 :strict t) 'encoding-decode-error))
  (ok (signals (decode "123" :encoding :base16 :strict t) 'encoding-decode-error))
  (ok (signals (decode-base16 "123" :strict t) 'encoding-decode-error))
  ;; Bad characters, also past Latin-1.
  (dolist (bad (list "1g" "g1" "0x12" "=1" (format nil "1~C" (code-char #x3B1))))
    (ok (signals (decode bad :encoding :base16) 'encoding-decode-error)
        (format nil "rejects ~S" bad))
    (ok (signals (decode-base16 bad) 'encoding-decode-error)))
  (ok (eql #\g (handler-case (decode "1g2" :encoding :base16)
                 (encoding-decode-error (e) (encoding-decode-error-character e)))))
  ;; Restarts: CONTINUE skips the character, USE-VALUE supplies a digit.
  (ok (equalp (octets #x12)
              (handler-bind ((encoding-decode-error
                               (lambda (e) (declare (ignore e)) (invoke-restart 'continue))))
                (decode "1g2" :encoding :base16))))
  (ok (equalp (octets #x1F #x23)
              (handler-bind ((encoding-decode-error
                               (lambda (e) (declare (ignore e)) (use-value 15))))
                (decode "1x23" :encoding :base16)))))

(deftest base16-string-kinds
  (let* ((v (random-octets 50))
         (hex (reference-hex v :lower))
         (fp (make-array (length hex) :element-type 'character :adjustable t
                                      :fill-pointer (length hex) :initial-contents hex)))
    (ok (equalp v (decode fp :encoding :base16)))
    (ok (equalp v (decode (coerce hex 'simple-base-string) :encoding :base16)))
    (ok (equalp v (decode-base16 fp :strict t)))
    (ok (equalp v (decode (map '(vector (unsigned-byte 8)) #'char-code hex)
                          :encoding :base16)))))
