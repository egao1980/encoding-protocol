;;; Base16 timing: encode / decode on 32 octets, 64 octets and 1 MiB.
;;; Compiled, so the hand-written loop is compiled on every implementation:
;;; cl-repo sbcl --non-interactive --eval '(load (compile-file "bench/base16.lisp"))'

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require "asdf")
  (asdf:load-system "encoding-protocol"))

(defpackage #:encoding-protocol/bench (:use #:cl))
(in-package #:encoding-protocol/bench)

(defun octets (n)
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v) (setf (aref v i) (mod (* i 37) 256)))))

(defun hand-hex (v)
  "Hand-written reference loop."
  (declare (type (simple-array (unsigned-byte 8) (*)) v) (optimize speed))
  (let ((out (make-string (* 2 (length v))))
        (digits "0123456789ABCDEF"))
    (declare (type simple-string digits))
    (dotimes (i (length v) out)
      (let ((b (aref v i)))
        (setf (schar out (* 2 i)) (schar digits (ash b -4))
              (schar out (1+ (* 2 i))) (schar digits (logand b 15)))))))

(defun ns/op (thunk)
  "Nanoseconds per call: run THUNK until 0.3 s pass, best of 3."
  (funcall thunk)
  (let ((best nil))
    (dotimes (round 3 best)
      (let ((n 1))
        (loop
          (let ((t0 (get-internal-real-time)))
            (dotimes (i n) (funcall thunk))
            (let ((dt (/ (- (get-internal-real-time) t0)
                         internal-time-units-per-second)))
              (when (>= dt 3/10)
                (let ((ns (/ (* dt 1d9) n)))
                  (setf best (if best (min best ns) ns)))
                (return))
              (setf n (* n 2)))))))))

(defun row (label thunk)
  (let ((ns (ns/op thunk)))
    (if (>= ns 100000)
        (format t "~&~28A ~12,2F ms~%" label (/ ns 1d6))
        (format t "~&~28A ~12,1F ns~%" label ns))))

(format t "~&~A ~A~%" (lisp-implementation-type) (lisp-implementation-version))
(dolist (n '(32 64 1048576))
  (let* ((v (octets n))
         (hex (encoding-protocol:encode v :encoding :base16)))
    (row (format nil "encode ~D" n)
         (lambda () (encoding-protocol:encode v :encoding :base16)))
    (row (format nil "decode ~D" n)
         (lambda () (encoding-protocol:decode hex :encoding :base16)))
    (when (fboundp (find-symbol "ENCODE-BASE16" "ENCODING-PROTOCOL"))
      (let ((f (symbol-function (find-symbol "ENCODE-BASE16" "ENCODING-PROTOCOL"))))
        (row (format nil "encode-base16 :lower ~D" n)
             (lambda () (funcall f v :case :lower)))))
    (row (format nil "hand loop ~D" n) (lambda () (hand-hex v)))))
