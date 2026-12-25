(in-package #:encoding-protocol/tests)

;;; #51: unexported Babel names (BABEL or BABEL-ENCODINGS, double colon) are
;;; used in one file only, src/babel-adapter.lisp, so a Babel update breaks
;;; one place. The markers are built at run time so this file has none.

(defun lisp-files-under (directory)
  (directory (merge-pathnames "**/*.lisp"
                              (asdf:system-relative-pathname "encoding-protocol" directory))))

(defun mentions-babel-internals-p (path)
  "True when PATH names a Babel internal: a double-colon reference into
   BABEL or BABEL-ENCODINGS, or one of those package names quoted (as
   FIND-SYMBOL or INTERN take it). The markers are built in pieces so this
   file does not match itself."
  (let* ((quote-mark (string #\"))
         (markers (list (concatenate 'string "bab" "el::")
                        (concatenate 'string "bab" "el-encodings::")
                        (concatenate 'string quote-mark "bab" "el" quote-mark)
                        (concatenate 'string quote-mark "bab" "el-encodings" quote-mark))))
    (with-open-file (in path :external-format :utf-8)
      (loop for line = (read-line in nil nil)
            while line
            thereis (some (lambda (marker) (search marker line :test #'char-equal))
                          markers)))))

(deftest babel-internals-in-one-file
  (let ((files (remove-if-not #'mentions-babel-internals-p
                              (append (lisp-files-under "src/") (lisp-files-under "tests/")))))
    (ok (equal '("babel-adapter") (mapcar #'pathname-name files))
        (format nil "babel internals only in src/babel-adapter.lisp, found in ~{~A~^, ~}"
                (mapcar #'enough-namestring files)))))

(deftest-parametrize babel-driven-from-the-adapter
    ((file) ("src/text-stream.lisp") ("src/incomplete.lisp"))
  ;; #105: coder lookup, report mode and stepping over bad input go through
  ;; src/babel-adapter.lisp; these files name no Babel symbol at all.
  (let ((marker (concatenate 'string "bab" "el")))
    (ok (not (with-open-file (in (asdf:system-relative-pathname "encoding-protocol" file)
                                 :external-format :utf-8)
               (loop for line = (read-line in nil nil)
                     while line
                     thereis (or (search (concatenate 'string marker "-encodings:") line
                                         :test #'char-equal)
                                 (search (concatenate 'string "(" marker ":") line
                                         :test #'char-equal)))))
        (format nil "~A names no Babel symbol" file))))
