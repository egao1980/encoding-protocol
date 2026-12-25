(in-package #:encoding-protocol/tests)

;;; Issue #8: shift_jis, cp932, gb2312, gbk and euc-jp follow Python's
;;; codecs exactly. Each Python name is its own encoding: shift_jis is not
;;; cp932 (windows-31j), gb2312 is not gbk. Expected values: Python 3.12
;;; codecs, frozen by tools/gen-strict-cjk-fixtures.py in
;;; fixtures/strict-cjk.sexp.

(deftest-parametrize strict-cjk-alias
    ((name canonical)
     ("shift_jis" :shift-jis) ("Shift_JIS" :shift-jis) ("shift-jis" :shift-jis)
     ("shiftjis" :shift-jis) ("sjis" :shift-jis) ("s_jis" :shift-jis)
     ("x-sjis" :shift-jis) ("csShiftJIS" :shift-jis) (:shift_jis :shift-jis)
     ("windows-31j" :cp932) ("cp932" :cp932) ("ms932" :cp932) ("mskanji" :cp932)
     ("ms_kanji" :cp932) ("932" :cp932) ("csWindows31J" :cp932)
     ("gb2312" :gb2312) ("GB2312" :gb2312) ("csGB2312" :gb2312) ("gb2312-80" :gb2312)
     ("gb2312-1980" :gb2312) ("euc-cn" :gb2312) ("euccn" :gb2312) ("x-euc-cn" :gb2312)
     ("eucgb2312_cn" :gb2312) ("chinese" :gb2312) ("csiso58gb231280" :gb2312)
     ("iso-ir-58" :gb2312)
     ("gbk" :gbk) ("x-gbk" :gbk) ("cp936" :gbk) ("ms936" :gbk) ("windows-936" :gbk)
     ("936" :gbk)
     ("euc-jp" :euc-jp) ("EUC-JP" :euc-jp) ("eucjp" :euc-jp) ("x-euc-jp" :euc-jp)
     ("ujis" :euc-jp) ("u-jis" :euc-jp) ("csEUCPkdFmtJapanese" :euc-jp) (:eucjp :euc-jp))
  (ok (eq canonical (normalize-encoding name)))
  (ok (eq canonical (find-encoding name)))
  (ok (equalp (octets 97) (encode "a" :encoding name))))

;;; The cases named in the issue.
(deftest-parametrize strict-cjk-differs-from-superset
    ((name text expected)
     :ids ("shift_jis-wave-dash" "cp932-wave-dash" "shift_jis-circled-one"
           "cp932-circled-one" "gb2312-gbk-only" "gbk-gbk-only" "euc-jp-jis-x-0212"
           "euc-jp-fullwidth-tilde")
     ("shift_jis" #.(string (code-char #x301C)) '(#x81 #x60))
     ("cp932" #.(string (code-char #xFF5E)) '(#x81 #x60))
     ("shift_jis" #.(string (code-char #x2460)) :error)
     ("windows-31j" #.(string (code-char #x2460)) '(#x87 #x40))
     ("gb2312" #.(string (code-char #x6E2C)) :error)
     ("gbk" #.(string (code-char #x6E2C)) '(#x9C #x79))
     ("euc-jp" #.(string (code-char #xE9)) '(#x8F #xAB #xB1))
     ("euc-jp" #.(string (code-char #xFF5E)) :error))
  (cond ((eq expected :error)
         (ok (signals (encode (concatenate 'string "ab" text) :encoding name)
                      'encoding-transcode-error))
         (handler-case (encode (concatenate 'string "ab" text) :encoding name)
           (encoding-transcode-error (e)
             (ok (search (format nil "U+~4,'0X" (char-code (char text 0)))
                         (princ-to-string e)))
             (ok (search "index 2" (princ-to-string e))))))
        (t
         (ok (equalp (apply #'octets expected) (encode text :encoding name)))
         (ok (string= text (decode (apply #'octets expected) :encoding name))))))

(deftest strict-cjk-decode-differs-from-superset
  ;; 81 60: WAVE DASH in Shift_JIS, FULLWIDTH TILDE in CP932.
  (ok (string= (string (code-char #x301C)) (decode (octets #x81 #x60) :encoding "shift_jis")))
  (ok (string= (string (code-char #xFF5E)) (decode (octets #x81 #x60) :encoding "cp932")))
  ;; 87 40 (NEC row 13, ①) is CP932 only; 9C 79 (測) is GBK only.
  (ok (signals (decode (octets #x87 #x40) :encoding "shift_jis") 'encoding-transcode-error))
  (ok (signals (decode (octets #x9C #x79) :encoding "gb2312") 'encoding-transcode-error))
  ;; 8F AB B1: JIS X 0212 é.
  (ok (string= (string (code-char #xE9)) (decode (octets #x8F #xAB #xB1) :encoding "euc-jp"))))

(deftest-parametrize strict-cjk-truncated
    ((name bytes)
     :ids ("shift_jis-lead" "gb2312-lead" "euc-jp-lead" "euc-jp-0212-lead" "euc-jp-0212-two")
     ("shift_jis" '(#x61 #x93))
     ("gb2312" '(#x61 #xD6))
     ("euc-jp" '(#x61 #xA1))
     ("euc-jp" '(#x61 #x8F))
     ("euc-jp" '(#x61 #x8F #xAB)))
  (ok (signals (decode (apply #'octets bytes) :encoding name) 'encoding-transcode-error)))

(deftest strict-cjk-private-babel-names-hidden
  ;; #81: our Babel registrations for cp932 / gbk are no charset names, and
  ;; error text names the charset the caller asked for.
  (dolist (name '("cp932-python" "gbk-python" "CP932_PYTHON" :gbk-python))
    (ok (null (find-encoding name)) (format nil "~S resolves to nothing" name))
    (ok (signals (decode (octets #x61) :encoding name) 'encoding-unknown-encoding)))
  (flet ((message (bytes encoding)
           (handler-case (progn (decode (apply #'octets bytes) :encoding encoding) nil)
             (encoding-transcode-error (e) (princ-to-string e)))))
    (dolist (case '((:gbk (#xff #x61) ":GBK") (:cp932 (#x81 #x20) ":CP932")))
      (destructuring-bind (encoding bytes name) case
        (let ((text (message bytes encoding)))
          (ok (and text (search name text) (not (search "PYTHON" text)))
              (format nil "~S error text: ~A" encoding text)))))))

;;; Python's answers over every encodable BMP code point of each codec.
(deftest-parametrize strict-cjk-exhaustive
    ((codec)
     :ids ("shift_jis" "cp932" "gb2312" "gbk" "euc_jp")
     ("shift_jis") ("cp932") ("gb2312") ("gbk") ("euc_jp"))
  (let ((entries (fixture-entry "strict-cjk" codec))
        (round-trips 0)
        (bad '()))
    (flet ((miss (what)
             (when (< (length bad) 20) (push what bad))))
      (loop for (kind . args) in entries
            do (ecase kind
                 (:round-trip
                  (destructuring-bind (cps bytes) args
                    (let ((text (cps-string cps))
                          (octets (apply #'octets bytes)))
                      (incf round-trips (length cps))
                      (unless (equalp octets (encodes-p text codec))
                        (miss (list :encode (first cps))))
                      (unless (equal text (decodes-p octets codec))
                        (miss (list :decode (first cps)))))))
                 (:encode
                  (destructuring-bind (cp bytes) args
                    (unless (equalp (apply #'octets bytes) (encodes-p (cps-string (list cp)) codec))
                      (miss (list :encode cp)))))
                 (:decode
                  (destructuring-bind (bytes cp) args
                    (unless (equal (cps-string (list cp)) (decodes-p bytes codec))
                      (miss (list :decode bytes)))))
                 (:unencodable
                  (dolist (cp args)
                    (unless (eq :error (encodes-p (cps-string (list #x41 cp)) codec))
                      (miss (list :unencodable cp)))))
                 (:invalid
                  (dolist (bytes args)
                    (unless (eq :error (decodes-p bytes codec))
                      (miss (list :invalid bytes))))))))
    (ok (< 6900 round-trips) (format nil "~A: ~D code points" codec round-trips))
    (ok (null bad) (format nil "~A: first mismatches ~S" codec (reverse bad)))))
