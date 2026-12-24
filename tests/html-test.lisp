(in-package #:encoding-protocol/tests)

;;; 0.10.0: HTML character references (#29), the WHATWG tokenizer rules,
;;; moved here from html-protocol 0.4.0. Corpora: data/entities.json (every
;;; entry) and the html5lib tokenizer tests (tests/fixtures/html5lib, see
;;; data/NOTICE).

(defun issue-codes (thunk)
  "(values RESULT CODES): THUNK's value and the codes of the parse issues it
signalled, in order."
  (let ((codes '()))
    (handler-bind ((html-parse-issue
                     (lambda (c) (push (html-parse-issue-code c) codes))))
      (values (funcall thunk) (nreverse codes)))))

(defun read-json (name)
  ;; Octets through DECODE: ABCL 1.9.2's UTF-8 file streams misread a
  ;; 4-octet sequence.
  (json-protocol:decode
   (decode (with-open-file (in (asdf:system-relative-pathname "encoding-protocol" name)
                               :element-type '(unsigned-byte 8))
             (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
               (read-sequence octets in)
               octets)))))

(defun json-key (table key)
  (gethash key table))

(deftest-parametrize html-decode-text
    ((input expected codes)
     ("a &amp; b" "a & b" '())
     ("&lt;&gt;&quot;&apos;" "<>\"'" '())
     ("&#65;&#x42;&#X43;" "ABC" '())
     ("&#65" "A" '(:missing-semicolon-after-character-reference))
     ("&#97a" "aa" '(:missing-semicolon-after-character-reference))
     ("&#x61g" "ag" '(:missing-semicolon-after-character-reference))
     ("&amp" "&" '(:missing-semicolon-after-character-reference))
     ("&notit;" "¬it;" '(:missing-semicolon-after-character-reference))
     ("&notin;" "∉" '())
     ("&ampx" "&x" '(:missing-semicolon-after-character-reference))
     ("&bogus;" "&bogus;" '(:unknown-named-character-reference))
     ("&bogus" "&bogus" '())
     ("?a=1&b=2" "?a=1&b=2" '())
     ("& &; &#; &#x;" "& &; &#; &#x;"
      '(:absence-of-digits-in-numeric-character-reference
        :absence-of-digits-in-numeric-character-reference))
     ("&#0;" (string (code-char #xFFFD)) '(:null-character-reference))
     ("&#x110000;" (string (code-char #xFFFD)) '(:character-reference-outside-unicode-range))
     ("&#xD800;" (string (code-char #xFFFD)) '(:surrogate-character-reference))
     ("&#x80;" (string (code-char #x20AC)) '(:control-character-reference))
     ("&#x81;" (string (code-char #x81)) '(:control-character-reference))
     ("&#13;" (string (code-char 13)) '(:control-character-reference))
     ("&#9;" (string #\Tab) '())
     ("&#xFFFF;" (string (code-char #xFFFF)) '(:noncharacter-character-reference))
     ("&#99999999999999999999;" (string (code-char #xFFFD))
      '(:character-reference-outside-unicode-range))
     ("&#x20000;" (code-point-string #x20000) '())
     ("&NotNestedLessLess;" (coerce (list (code-char 10913) (code-char 824)) 'string) '())
     ("&" "&" '())
     ("" "" '()))
  (multiple-value-bind (result issues)
      (issue-codes (lambda () (decode-html input)))
    (ok (string= expected result) input)
    (ok (equal codes issues) input))
  (ok (string= expected (decode input :encoding :html)) "through DECODE"))

(deftest-parametrize html-decode-attribute
    ((input expected codes)
     ("&amp;" "&" '())
     ("&ampx" "&ampx" '())
     ("&amp=" "&amp=" '())
     ("&not=" "&not=" '())
     ("&lang=" "&lang=" '())
     ("&noti;" "&noti;" '())
     ("&amp " "& " '(:missing-semicolon-after-character-reference))
     ("&amp" "&" '(:missing-semicolon-after-character-reference))
     ("/q?a=1&copy=2" "/q?a=1&copy=2" '())
     ("&#58x" ":x" '(:missing-semicolon-after-character-reference)))
  (multiple-value-bind (result issues)
      (issue-codes (lambda () (decode-html input :attribute t)))
    (ok (string= expected result) input)
    (ok (equal codes issues) input))
  (ok (string= expected (decode input :encoding :html-attribute)) "through DECODE"))

(deftest html-decode-bounds
  (ok (string= "<" (decode-html "x&lt;y" :start 1 :end 5)))
  (ok (string= "&l" (decode-html "&lt;" :end 2)))
  (ok (signals (decode-html 42) 'type-error)))

(deftest html-decode-sources
  (ok (string= "a<b" (decode (encode "a&lt;b") :encoding :html)) "UTF-8 octets")
  (ok (string= "é<" (with-input-from-string (s "&eacute;&lt;")
                      (decode s :encoding :html)))
      "character stream")
  (ok (string= "<" (decode "&lt;" :encoding "HTML")) "name lookup")
  (ok (string= "&ampx" (decode "&ampx" :encoding "html-attr")) "alias"))

(deftest html-character-reference-at-values
  (ok (equal '("<" 4) (multiple-value-list (html-character-reference-at "&lt;x" 0))))
  (ok (equal '("&" 7) (multiple-value-list (html-character-reference-at "a &amp;" 2))))
  (ok (equal '("A" 4) (multiple-value-list (html-character-reference-at "&#65x" 0))))
  (ok (null (html-character-reference-at "&bogus;" 0)))
  (ok (null (html-character-reference-at "&ampx" 0 :attribute t)))
  (ok (null (html-character-reference-at "a" 0)))
  (ok (null (html-character-reference-at "&" 0))))

(deftest html-parse-issue-condition
  (let ((c (handler-case (progn (decode-html "ab&#0;") nil)
             (html-parse-issue (c) c))))
    (ok c)
    (ng (typep c 'error) "an issue is not an error: unhandled, decoding goes on")
    (ok (eq :null-character-reference (html-parse-issue-code c)))
    (ok (eql 2 (html-parse-issue-position c)))
    (ok (search "null-character-reference" (princ-to-string c)))))

(deftest html-named-character-reference-lookup
  (ok (string= "&" (html-named-character-reference "amp;")))
  (ok (string= "&" (html-named-character-reference "amp")))
  (ok (null (html-named-character-reference "lang")))
  (ok (string= "⟨" (html-named-character-reference "lang;"))))

;;; Encoding: the escaping counterpart.

(deftest html-encode-text
  (ok (string= "a&lt;b&gt;&amp;c \"q\" 'x'" (encode-html "a<b>&c \"q\" 'x'")))
  (ok (string= "a&lt;b&gt;&amp;c \"q\"" (encode "a<b>&c \"q\"" :encoding :html)))
  (ok (string= "" (encode-html "")))
  (ok (string= "plain é" (encode-html "plain é"))))

(deftest html-encode-attribute
  (ok (string= "&lt;a>&amp;&quot;b&quot; 'c'" (encode-html "<a>&\"b\" 'c'" :attribute t)))
  (ok (string= "&lt;a>&amp;&quot;b&quot;" (encode "<a>&\"b\"" :encoding :html-attribute))))

(deftest html-encode-quotes
  ;; markupsafe.escape (Jinja |e): & < > " ' -> &amp; &lt; &gt; &#34; &#39;
  (ok (string= "a&lt;b&gt;&amp;c &#34;q&#34; &#39;x&#39;"
               (encode-html "a<b>&c \"q\" 'x'" :quotes t)))
  (ok (string= "" (encode-html "" :quotes t)))
  (ok (string= "&#34;" (with-output-to-string (s)
                         (ok (null (encode-html "\"" :quotes t :stream s))))))
  (ok (string= "&quot;'" (encode-html "\"'" :attribute t :quotes t))
      "QUOTES is for text mode; :attribute keeps its rules"))

(deftest html-encode-quotes-entity
  ;; #52: mustache/spec spells " as &quot;, mustache.js ' as &#39;.
  (ok (string= "&amp;&lt;&gt;&quot;&#39;" (encode-html "&<>\"'" :quotes :entity)))
  (ok (string= "&quot;" (with-output-to-string (s)
                          (ok (null (encode-html "\"" :quotes :entity :stream s))))))
  (ok (string= "&amp;&lt;&gt;&#34;&#39;" (encode-html "&<>\"'" :quotes t))
      "T keeps markupsafe's spelling")
  (ok (string= "&quot;'" (encode-html "\"'" :attribute t :quotes :entity))
      "QUOTES is for text mode; :attribute keeps its rules"))

(deftest-parametrize html-long-numeric-reference-linear
    ;; #49: one reference of a million digits, decimal and hex.
    ((prefix digit)
     :ids ("decimal" "hex")
     ("&#" #\9)
     ("&#x" #\f))
  (let ((string (concatenate 'string prefix
                             (make-string 1000000 :initial-element digit) ";x"))
        (start (get-internal-real-time))
        (codes '()))
    (let ((decoded (handler-bind ((html-parse-issue
                                    (lambda (c) (push (html-parse-issue-code c) codes))))
                     (decode-html string))))
      (ok (< (- (get-internal-real-time) start) internal-time-units-per-second)
          "within one second")
      (ok (string= (coerce (list (code-char #xFFFD) #\x) 'string) decoded))
      (ok (equal '(:character-reference-outside-unicode-range) codes)))))

(deftest html-encode-stream
  (ok (string= "x&lt;y" (with-output-to-string (s)
                          (ok (null (encode-html "x<y" :stream s))))))
  (ok (string= "x&quot;y" (with-output-to-string (s)
                            (encode "x\"y" :encoding :html-attribute :stream s))))
  (ok (signals (encode-html 42) 'type-error))
  (ok (signals (encode #(1 2) :encoding :html) 'encoding-encode-error)))

(deftest html-encode-runs
  (ok (string= "" (encode-html "")))
  (ok (string= "plain text" (encode-html "plain text")))
  (ok (string= "&lt;&lt;a&amp;&amp;b&gt;" (encode-html "<<a&&b>")) "references at both ends")
  (ok (string= "&quot;'&lt;>" (encode-html "\"'<>" :attribute t :quotes t))
      "ATTRIBUTE ignores QUOTES and keeps >"))

(deftest html-round-trip
  (let ((hostile "<script>alert(\"x\" & 'y')</script> &amp; &lt"))
    (ok (string= hostile (decode (encode hostile :encoding :html) :encoding :html)))
    (ok (string= hostile (decode (encode hostile :encoding :html-attribute)
                                 :encoding :html-attribute)))))

(deftest html-serdes
  (ok (serdes-protocol:find-backend :html))
  (ok (serdes-protocol:find-backend :html-attribute))
  (ok (string= "&lt;b&gt;" (serdes-protocol:encode "<b>" :format :html)))
  (ok (string= "<b>" (serdes-protocol:decode "&lt;b&gt;" :format :html))))

;;; Every entry of the WHATWG table.

(deftest whatwg-entities-json
  (let ((table (read-json "data/entities.json"))
        (count 0) (bad '()))
    (maphash
     (lambda (key entry)
       (incf count)
       (let* ((expected (json-key entry "characters"))
              (points (coerce (json-key entry "codepoints") 'list))
              (legacy (char/= #\; (char key (1- (length key))))))
         (multiple-value-bind (text codes)
             (issue-codes (lambda () (decode-html key)))
           (unless (and (string= expected text)
                        (equal points (string-code-points text))
                        (string= expected (html-named-character-reference (subseq key 1)))
                        (equal codes (if legacy
                                         '(:missing-semicolon-after-character-reference)
                                         '()))
                        ;; attribute mode: a legacy name before = stays
                        (or (not legacy)
                            (string= (concatenate 'string key "=")
                                     (decode-html (concatenate 'string key "=")
                                                  :attribute t))))
             (push key bad)))))
     table)
    (ok (= 2231 count))
    (ok (null bad) (format nil "~D of ~D agree; first bad: ~S"
                           (- count (length bad)) count (first bad)))))

;;; html5lib tokenizer tests. A Data state case whose output is characters
;;; decodes in text mode; a <h a=VALUE> case decodes VALUE in attribute mode.
;;; Only the character-reference parse errors are compared.

(defun html5lib-case (test)
  "(values INPUT ATTRIBUTE-P EXPECTED CODES) for TEST, or NIL when it is
neither shape."
  (let* ((input (json-key test "input"))
         (output (coerce (json-key test "output") 'list))
         (codes (loop for e across (or (json-key test "errors") #())
                      for code = (json-key e "code")
                      when (search "character-reference" code)
                        collect (intern (string-upcase code) :keyword))))
    (cond
      ((every (lambda (token) (equal "Character" (aref token 0))) output)
       (values input nil
               (apply #'concatenate 'string
                      (mapcar (lambda (token) (aref token 1)) output))
               codes))
      ((and (= 1 (length output))
            (equal "StartTag" (aref (first output) 0))
            (eql 0 (search "<h a=" input)))
       (let* ((value (subseq input 5 (1- (length input))))
              (quoted (and (plusp (length value))
                           (member (char value 0) '(#\" #\')))))
         (values (if quoted (subseq value 1 (1- (length value))) value)
                 t
                 (json-key (aref (first output) 2) "a")
                 codes))))))

(defun check-html5lib (file)
  "→ (values count total bad)."
  (let ((tests (json-key (read-json file) "tests"))
        (count 0) (bad '()))
    (loop for test across tests
          do (multiple-value-bind (input attribute-p expected codes) (html5lib-case test)
               (when input
                 (incf count)
                 (multiple-value-bind (text issues)
                     (issue-codes (lambda () (decode-html input :attribute attribute-p)))
                   (unless (and (string= expected text) (equal codes issues))
                     (push (json-key test "description") bad))))))
    (values count (length tests) bad)))

(deftest-parametrize html5lib-tokenizer
    ((file) :ids ("entities" "numeric" "named")
     ("tests/fixtures/html5lib/entities.test")
     ("tests/fixtures/html5lib/numericEntities.test")
     ("tests/fixtures/html5lib/namedEntities.test"))
  (multiple-value-bind (count total bad) (check-html5lib file)
    (ok (= count total) (format nil "~D of ~D cases have a known shape" count total))
    (ok (null bad) (format nil "~A: ~D of ~D agree; first bad: ~S"
                           file (- count (length bad)) count (first bad)))))
