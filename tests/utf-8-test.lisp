(in-package #:encoding-protocol/tests)

;;; Lenient and incremental UTF-8 (issue #21). Expected answers come from
;;; Python's UTF-8 codec (errors="replace" / "ignore", the incremental
;;; decoder's buffered tail): tools/gen-utf8-fixtures.py writes
;;; tests/fixtures/utf-8-replace.sexp. Python follows the Unicode maximal
;;; subpart practice, as the WHATWG Encoding Standard does. Characters are
;;; written with CODE-CHAR: ABCL reads no Unicode character names (#23).

(defvar *utf-8-cases* nil)

(defun utf-8-cases ()
  (or *utf-8-cases*
      (setf *utf-8-cases*
            (mapcar (lambda (row)
                      (destructuring-bind (bytes replace ignore tail) row
                        (list (apply #'octets bytes) (cps-string replace)
                              (cps-string ignore) tail)))
                    (first (fixture "utf-8-replace"))))))

(defun feed-split (octets cuts &key (replacement (code-char #xFFFD)))
  "OCTETS fed to one decoder in pieces cut at CUTS, then finished."
  (let ((decoder (make-utf-8-decoder :replacement replacement))
        (start 0))
    (with-output-to-string (out)
      (dolist (cut (append cuts (list (length octets))))
        (write-string (utf-8-decoder-feed decoder octets :start start :end cut) out)
        (setf start cut))
      (write-string (utf-8-decoder-finish decoder) out))))

(deftest utf-8-lenient-matches-python
  (let ((cases (utf-8-cases)))
    (ok (> (length cases) 200))
    (ok (every (lambda (c) (string= (second c) (decode-utf-8-lenient (first c)))) cases)
        "errors=replace: one U+FFFD per maximal subpart")
    (ok (every (lambda (c) (string= (third c) (decode-utf-8-lenient (first c) :replacement nil)))
               cases)
        ":replacement nil drops what errors=ignore drops")
    ;; Python's incremental decoder also holds ED A0..BF (a surrogate's
    ;; prefix) and replaces it later; WHATWG rejects it at once. Same text.
    (flet ((surrogate-tail-p (v)
             (let ((n (length v)))
               (and (>= n 2) (= #xED (aref v (- n 2))) (<= #xA0 (aref v (1- n)) #xBF)))))
      (let ((bad (loop for (v nil nil tail) in cases
                       unless (or (surrogate-tail-p v)
                                  (= tail (utf-8-incomplete-tail-length v)))
                         collect v)))
        (ok (null bad) (format nil "incomplete tails that differ: ~S" bad))))))

(deftest utf-8-lenient-table-3-8
  ;; Unicode 16, Table 3-8: 61 F1 80 80 E1 80 C2 62 80 63 80 BF 64
  (ok (string= (format nil "a~C~C~Cb~Cc~C~Cd" (code-char #xFFFD) (code-char #xFFFD)
                       (code-char #xFFFD) (code-char #xFFFD)
                       (code-char #xFFFD) (code-char #xFFFD))
               (decode-utf-8-lenient (octets #x61 #xF1 #x80 #x80 #xE1 #x80 #xC2 #x62
                                             #x80 #x63 #x80 #xBF #x64))))
  (ok (string= "a?b" (decode-utf-8-lenient (octets #x61 #xC0 #x62) :replacement #\?)))
  (ok (string= "é" (decode-utf-8-lenient (octets #x41 #xC3 #xA9 #x42) :start 1 :end 3)))
  (ok (string= "ok" (decode-utf-8-lenient (list 111 107))) "any octet sequence"))

(deftest utf-8-every-cut
  ;; Each case cut at every offset, and fed one byte at a time, decodes as
  ;; the whole buffer does.
  (let ((bad '()))
    (dolist (c (utf-8-cases))
      (let ((v (first c)) (expected (second c)))
        (loop for cut from 0 to (length v)
              unless (string= expected (feed-split v (list cut)))
                do (push (list v cut) bad))
        (unless (string= expected (feed-split v (loop for i from 1 below (length v) collect i)))
          (push (list v :bytewise) bad))
        (unless (string= (third c) (feed-split v (list (floor (length v) 2)) :replacement nil))
          (push (list v :ignore) bad))))
    (ok (null bad) (format nil "cuts that decode differently: ~S" (subseq bad 0 (min 5 (length bad)))))))

(deftest-parametrize utf-8-sequence-cuts
    ((piece) :ids ("2-byte" "3-byte" "4-byte" "U+10FFFF")
     ((code-point-string #xE9)) ((code-point-string #x20AC))
     ((code-point-string #x1F600)) ((code-point-string #x10FFFF)))
  (let* ((text (format nil "<~A>" piece))
         (v (encode text)))
    (loop for cut from 1 below (1- (length v))
          do (let ((decoder (make-utf-8-decoder)))
               (let ((a (utf-8-decoder-feed decoder v :end cut)))
                 (ok (= (if (< 1 cut (1- (length v))) (1- cut) 0)
                        (utf-8-decoder-pending decoder)))
                 (ok (string= text (concatenate 'string a
                                                (utf-8-decoder-feed decoder v :start cut)
                                                (utf-8-decoder-finish decoder)))))))))

(deftest utf-8-chunk-carries-tail
  (let ((v (octets #x61 #xE2 #x82)))         ; "a" + the first two bytes of €
    (multiple-value-bind (text consumed) (decode-utf-8-chunk v)
      (ok (string= "a" text))
      (ok (= 1 consumed)))
    (multiple-value-bind (text consumed) (decode-utf-8-chunk v :final t)
      (ok (string= (format nil "a~C" (code-char #xFFFD)) text) ":final t: one U+FFFD")
      (ok (= 3 consumed)))
    (multiple-value-bind (text consumed) (decode-utf-8-chunk v :final t :replacement nil)
      (ok (string= "a" text))
      (ok (= 3 consumed))))
  ;; An invalid prefix is no tail: it is replaced now.
  (multiple-value-bind (text consumed) (decode-utf-8-chunk (octets #x61 #xE0 #x80))
    (ok (string= (format nil "a~C~C" (code-char #xFFFD) (code-char #xFFFD)) text))
    (ok (= 3 consumed)))
  (ok (= 0 (utf-8-incomplete-tail-length (octets #xF0 #x9F #x98 #x80))))
  (ok (= 3 (utf-8-incomplete-tail-length (octets #xF0 #x9F #x98))))
  (ok (= 0 (utf-8-incomplete-tail-length (octets #xF0 #x8F #x98))) "overlong prefix")
  (ok (= 0 (utf-8-incomplete-tail-length (octets #xED #xA0))) "surrogate prefix")
  (ok (= 1 (utf-8-incomplete-tail-length (octets #xE2 #x82 #xAC #xE2) :end 4)))
  (ok (= 0 (utf-8-incomplete-tail-length (octets #xE2 #x82 #xAC #xE2) :end 3))))

(deftest utf-8-decoder-finish-flushes
  (let ((decoder (make-utf-8-decoder)))
    (ok (string= "" (utf-8-decoder-feed decoder (octets #xF0 #x9F))))
    (ok (= 2 (utf-8-decoder-pending decoder)))
    (ok (string= (string (code-char #xFFFD)) (utf-8-decoder-finish decoder)))
    (ok (= 0 (utf-8-decoder-pending decoder)) "finish resets")
    (ok (string= "" (utf-8-decoder-finish decoder)))
    (ok (string= "x" (utf-8-decoder-feed decoder (octets #x78))) "usable after finish"))
  (let ((decoder (make-utf-8-decoder)))
    (utf-8-decoder-feed decoder (octets #xE2))
    (ok (string= (format nil "~C!" (code-char #xFFFD))
                 (utf-8-decoder-feed decoder (octets #x21) :final t))
        ":final t on feed flushes")
    (utf-8-decoder-feed decoder (octets #xE2))
    (utf-8-decoder-reset decoder)
    (ok (string= "!" (utf-8-decoder-feed decoder (octets #x21))) "reset drops the held bytes")))

(deftest utf-8-decoder-byte-step
  ;; The byte-at-a-time entry point (terminal parsers): a code point, NIL
  ;; while a sequence is open, or U+FFFD with REPROCESS true when BYTE ends
  ;; a bad sequence without belonging to it.
  (flet ((run (bytes)
           (let ((decoder (make-utf-8-decoder)) (out '()))
             (dolist (b bytes)
               (loop
                 (multiple-value-bind (code reprocess) (utf-8-decoder-byte decoder b)
                   (when code (push code out))
                   (unless reprocess (return)))))
             (let ((flush (utf-8-decoder-flush decoder)))
               (when flush (push flush out)))
             (nreverse out))))
    (ok (equal '(#x20AC) (run '(#xE2 #x82 #xAC))))
    (ok (equal '(#xFFFD #x41) (run '(#xE2 #x82 #x41))))
    (ok (equal '(#xFFFD #xFFFD #x41) (run '(#xE0 #x80 #x41))) "E0 80: two subparts")
    (ok (equal '(#xFFFD) (run '(#xF0 #x9F #x98))) "flush: one U+FFFD")
    (let ((bad '()))
      (dolist (c (utf-8-cases))
        (unless (string= (second c) (apply #'concatenate 'string (mapcar #'code-point-string (run (coerce (first c) 'list)))))
          (push (first c) bad)))
      (ok (null bad) (format nil "byte steps that differ: ~S" (subseq bad 0 (min 5 (length bad))))))))

(deftest utf-8-sequence-length-checks
  (ok (= 1 (utf-8-sequence-length (octets #x41) 0)))
  (ok (= 2 (utf-8-sequence-length (octets #xC3 #xA9) 0)))
  (ok (= 3 (utf-8-sequence-length (octets #x41 #xE2 #x82 #xAC) 1)))
  (ok (= 4 (utf-8-sequence-length (octets #xF4 #x8F #xBF #xBF) 0)))
  (ok (= 0 (utf-8-sequence-length (octets #xF4 #x90 #x80 #x80) 0)) "above U+10FFFF")
  (ok (= 0 (utf-8-sequence-length (octets #xED #xA0 #x80) 0)) "surrogate")
  (ok (= 0 (utf-8-sequence-length (octets #xC0 #xAF) 0)) "overlong")
  (ok (= 0 (utf-8-sequence-length (octets #x80) 0)) "lone continuation")
  (ok (= 0 (utf-8-sequence-length (octets #xE2 #x82 #xAC) 0 2)) "cut by END"))

(deftest utf-8-lenient-large-buffer
  ;; Hot path: a long mixed buffer decodes in one pass and agrees with the
  ;; strict decoder on valid input.
  (let* ((text (with-output-to-string (s)
                 (dotimes (i 5000)
                   (write-string "line é € " s)
                   (write-string (code-point-string #x1F600) s)
                   (write-char #\Space s)
                   (write-char (code-char (+ 32 (mod i 90))) s))))
         (v (encode text)))
    (ok (string= text (decode-utf-8-lenient v)))
    (ok (string= (decode-utf-8-strict v) (decode-utf-8-lenient v)))))

(defun strict-with (handler octets &rest args)
  (handler-bind ((encoding-decode-error handler))
    (apply #'decode-utf-8-strict octets args)))

(deftest utf-8-strict-restarts-match-lenient
  ;; CONTINUE on every error = errors=replace; USE-VALUE "" = errors=ignore.
  (let ((cases (utf-8-cases)))
    (ok (every (lambda (c) (string= (second c) (strict-with #'continue (first c)))) cases)
        "CONTINUE gives one U+FFFD per maximal subpart")
    (ok (every (lambda (c)
                 (string= (third c)
                          (strict-with (lambda (e) (declare (ignore e)) (use-value ""))
                                       (first c))))
               cases)
        "USE-VALUE replaces the subpart"))
  (ok (string= "AxB" (strict-with (lambda (e) (declare (ignore e)) (use-value #\x))
                                  (octets #x41 #x80 #x42)))))

(defun strict-error (octets &rest args)
  (handler-case (progn (apply #'decode-utf-8-strict octets args) nil)
    (encoding-decode-error (e) e)))

(deftest utf-8-strict-error-data
  (let* ((v (octets #x41 #xC3 #x28 #x42))
         (e (strict-error v)))
    (ok (eql 1 (encoding-decode-error-position e)))
    (ok (eq v (encoding-decode-error-source e)))
    (ok (search "bad continuation" (encoding-error-message e))))
  (let ((e (strict-error (octets #x41 #xE2 #x82))))
    (ok (eql 1 (encoding-decode-error-position e)))
    (ok (search "truncated" (encoding-error-message e))))
  (ok (eql 2 (encoding-decode-error-position (strict-error (octets #x41 #x42 #xED #xA0 #x80)))))
  (ok (search "at 1" (princ-to-string (strict-error (octets #x41 #xC0 #xAF))))
      "the report carries the position")
  ;; Positions count in the caller's vector, also when it is copied.
  (let ((v (make-array 5 :element-type '(unsigned-byte 8) :adjustable t
                         :initial-contents '(#x41 #x41 #x41 #xFF #x41))))
    (ok (eql 3 (encoding-decode-error-position (strict-error v :start 1)))))
  (ok (string= "ABC" (decode-utf-8-strict (octets #x41 #x42 #x43 #x44) :end 3)))
  (ok (string= "B" (decode-utf-8-strict (octets #x41 #x42 #x43) :start 1 :end 2))))

(deftest encode-utf-8-and-length
  (let ((s (concatenate 'string "aé€" (code-point-string #x1F600))))
    (ok (equalp (encode s) (encode-utf-8 s)))
    (ok (= 10 (utf-8-length s)))
    (ok (equalp (octets #xC3 #xA9) (encode-utf-8 s :start 1 :end 2)))
    (ok (= 2 (utf-8-length s :start 1 :end 2)))
    (ok (string= s (decode-utf-8-strict (encode-utf-8 s)))))
  (let ((lone (coerce (list #\a (code-char #xD800) #\b) 'string)))
    (ok (equalp (octets #x61 #xEF #xBF #xBD #x62) (encode-utf-8 lone))
        "a lone surrogate encodes as U+FFFD")
    (ok (= 5 (utf-8-length lone))))
  (ok (signals (encode-utf-8 "abc" :start 2 :end 5) 'type-error)))
