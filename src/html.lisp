(in-package #:encoding-protocol)

;;; HTML character references (0.10.0, #29; moved from html-protocol 0.4.0).
;;; Decoding is the WHATWG tokenizer's character reference state (HTML Living
;;; Standard 13.2.5.72-80). Named references come from the WHATWG table
;;; (html-entities.lisp, generated from data/entities.json), longest match
;;; first, legacy names without ";" included. ATTRIBUTE selects the
;;; attribute-value rules: a legacy name followed by "=" or an ASCII
;;; alphanumeric stays as written. Parse errors are SIGNALled as
;;; HTML-PARSE-ISSUE and decoding goes on, as in a browser.
;;; Encoding is the escaping counterpart: & < > in text, & " < in a
;;; double-quoted attribute value.

(defvar *html-named-references*
  (let ((table (make-hash-table :test 'equal)))
    (dolist (row +html-named-character-reference-table+ table)
      (setf (gethash (first row) table)
            (apply #'concatenate 'string (mapcar #'code-point-string (rest row)))))))

(defparameter +html-longest-reference-name+
  (reduce #'max +html-named-character-reference-table+
          :key (lambda (row) (length (first row)))))

(defun html-named-character-reference (name)
  "The characters (a string) of the WHATWG named reference NAME (without
\"&\", with its \";\": \"amp;\"), or NIL."
  (check-type name string)
  (values (gethash name *html-named-references*)))

(defparameter +html-numeric-replacements+
  '((#x80 . #x20AC) (#x82 . #x201A) (#x83 . #x0192) (#x84 . #x201E)
    (#x85 . #x2026) (#x86 . #x2020) (#x87 . #x2021) (#x88 . #x02C6)
    (#x89 . #x2030) (#x8A . #x0160) (#x8B . #x2039) (#x8C . #x0152)
    (#x8E . #x017D) (#x91 . #x2018) (#x92 . #x2019) (#x93 . #x201C)
    (#x94 . #x201D) (#x95 . #x2022) (#x96 . #x2013) (#x97 . #x2014)
    (#x98 . #x02DC) (#x99 . #x2122) (#x9A . #x0161) (#x9B . #x203A)
    (#x9C . #x0153) (#x9E . #x017E) (#x9F . #x0178))
  "The numeric character reference end state's table: C1 controls read as
windows-1252.")

(defun %html-issue (code position)
  (signal 'html-parse-issue :code code :position position))

(defun %ascii-alphanumeric-p (c)
  (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9)))

(defun %noncharacter-p (code)
  (or (<= #xFDD0 code #xFDEF)
      (= (logand code #xFFFE) #xFFFE)))

(defun %html-numeric-value (code start)
  "The numeric character reference end state: the string for CODE."
  (cond
    ((zerop code)
     (%html-issue :null-character-reference start)
     (setf code #xFFFD))
    ((> code #x10FFFF)
     (%html-issue :character-reference-outside-unicode-range start)
     (setf code #xFFFD))
    ((<= #xD800 code #xDFFF)
     (%html-issue :surrogate-character-reference start)
     (setf code #xFFFD))
    ((%noncharacter-p code)
     (%html-issue :noncharacter-character-reference start))
    ((or (= code #x0D)
         (and (or (< code #x20) (<= #x7F code #x9F))
              (not (member code '(#x09 #x0A #x0C #x20)))))
     (%html-issue :control-character-reference start)
     (let ((replacement (cdr (assoc code +html-numeric-replacements+))))
       (when replacement (setf code replacement)))))
  (code-point-string code))

(defun %html-reference-code (string from to radix)
  "The value of the digits STRING[FROM, TO) in RADIX, in linear time: once it
   is above #x10FFFF (outside Unicode) it stays there and the rest of the
   digits are only skipped (WHATWG numeric character reference state)."
  (let ((code 0))
    (declare (type (integer 0 #x10FFFFF) code))
    (loop for k from from below to
          while (<= code #x10FFFF)
          do (setf code (+ (* code radix) (digit-char-p (char string k) radix))))
    code))

(defun %html-numeric-reference (string start end)
  "At \"&#\" (START at \"&\"): (values STRING NEXT) or NIL."
  (let* ((hex-p (and (< (+ start 2) end) (char-equal (char string (+ start 2)) #\x)))
         (radix (if hex-p 16 10))
         (from (+ start (if hex-p 3 2)))
         (to (or (position-if-not (lambda (c) (and (char< c (code-char 128))
                                                   (digit-char-p c radix)))
                                  string :start from :end end)
                 end)))
    (if (= to from)
        (progn (%html-issue :absence-of-digits-in-numeric-character-reference start)
               nil)
        (let ((code (%html-reference-code string from to radix))
              (next to))
          (if (and (< to end) (char= (char string to) #\;))
              (incf next)
              (%html-issue :missing-semicolon-after-character-reference start))
          (values (%html-numeric-value code start) next)))))

(defun %html-named-reference (string start end attribute)
  "At \"&\" + an ASCII alphanumeric: (values STRING NEXT) or NIL."
  (let* ((from (1+ start))
         (run-end (or (position-if-not #'%ascii-alphanumeric-p string
                                       :start from :end end)
                      end))
         (semicolon-p (and (< run-end end) (char= (char string run-end) #\;)))
         (match-end
           ;; the longest name in the table that the input starts with
           (or (and semicolon-p
                    (gethash (subseq string from (1+ run-end)) *html-named-references*)
                    (1+ run-end))
               (loop for to from (min run-end (+ from +html-longest-reference-name+)) above from
                     when (gethash (subseq string from to) *html-named-references*)
                       return to))))
    (cond
      ((null match-end)
       (when semicolon-p
         (%html-issue :unknown-named-character-reference start))
       nil)
      ((char= (char string (1- match-end)) #\;)
       (values (gethash (subseq string from match-end) *html-named-references*) match-end))
      ((and attribute (< match-end end)
            (let ((next (char string match-end)))
              (or (char= next #\=) (%ascii-alphanumeric-p next))))
       nil)
      (t
       (%html-issue :missing-semicolon-after-character-reference start)
       (values (gethash (subseq string from match-end) *html-named-references*) match-end)))))

(defun html-character-reference-at (string start &key (end (length string)) attribute)
  "The character reference at START of STRING (the index of its \"&\"),
read by the WHATWG rules up to END: (values DECODED NEXT), DECODED a string,
NEXT the index after the reference. NIL when no reference starts there: the
\"&\" is literal text. ATTRIBUTE: the attribute-value rules. Parse errors
are signalled as HTML-PARSE-ISSUE."
  (check-type string string)
  (when (and (< start end) (char= (char string start) #\&) (< (1+ start) end))
    (let ((c (char string (1+ start))))
      (cond ((char= c #\#) (%html-numeric-reference string start end))
            ((%ascii-alphanumeric-p c) (%html-named-reference string start end attribute))
            (t nil)))))

(defun decode-html (string &key (start 0) end attribute)
  "STRING from START to END with its character references decoded by the
WHATWG rules: named (the full table, legacy names without \";\"), decimal
and hex. ATTRIBUTE: the attribute-value rules (a legacy name followed by
\"=\" or an alphanumeric stays). Parse errors are signalled as
HTML-PARSE-ISSUE (not an error: unhandled, decoding goes on)."
  (check-type string string)
  (let ((end (or end (length string))))
    (with-output-to-string (out)
      (loop with i = start
            while (< i end)
            do (let ((amp (or (position #\& string :start i :end end) end)))
                 (write-string string out :start i :end amp)
                 (setf i amp)
                 (when (< i end)
                   (multiple-value-bind (decoded next)
                       (html-character-reference-at string i :end end :attribute attribute)
                     (if decoded
                         (progn (write-string decoded out) (setf i next))
                         (progn (write-char #\& out) (incf i))))))))))

(defparameter *html-escape-sets*
  '((:attribute (#\& . "&amp;") (#\" . "&quot;") (#\< . "&lt;"))
    (:text (#\& . "&amp;") (#\< . "&lt;") (#\> . "&gt;"))
    (:markupsafe (#\& . "&amp;") (#\< . "&lt;") (#\> . "&gt;")
                 (#\" . "&#34;") (#\' . "&#39;"))
    (:entity (#\& . "&amp;") (#\< . "&lt;") (#\> . "&gt;")
             (#\" . "&quot;") (#\' . "&#39;")))
  "ENCODE-HTML's escape sets: mode → alist of character → reference.")

(defun encode-html (string &key attribute quotes stream)
  "STRING with the characters HTML gives meaning written as character
references: & < > for text content, or with ATTRIBUTE & \" < for a
double-quoted attribute value. QUOTES (text mode only) also escapes \" and ',
so the result is safe in text and in a quoted attribute value: T (0.11.0) as
&#34; and &#39; (markupsafe's spelling, Jinja's escape); :ENTITY (0.13.0) as
&quot; and &#39; (mustache/spec, mustache.js). The sets are in
*HTML-ESCAPE-SETS*. With STREAM: write there and return NIL; else return a
new string."
  (check-type string string)
  (let ((set (cdr (assoc (cond (attribute :attribute)
                               ((null quotes) :text)
                               ((eq quotes :entity) :entity)
                               (t :markupsafe))
                         *html-escape-sets*)))
        (n (length string)))
    (flet ((emit (out)
             (loop with i = 0
                   for j = (or (position-if (lambda (c) (assoc c set)) string :start i) n)
                   do (write-string string out :start i :end j)
                   while (< j n)
                   do (write-string (cdr (assoc (char string j) set)) out)
                      (setf i (1+ j)))))
      (if stream
          (progn (emit stream) nil)
          (with-output-to-string (out) (emit out))))))

(defun %as-html-string (source)
  "SOURCE for the :HTML family as a string: a string, UTF-8 octets or a
character stream (read to its end)."
  (etypecase source
    (string source)
    ((vector (unsigned-byte 8)) (decode-utf-8-strict source))
    (stream (with-output-to-string (out)
              (loop for c = (read-char source nil nil)
                    while c do (write-char c out))))))
