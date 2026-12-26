(in-package #:binary-protocol/tests)

(defun unpack-error-offset (thunk)
  "The offset of the BINARY-UNPACK-ERROR that THUNK signals, or :NONE."
  (handler-case (progn (funcall thunk) :none)
    (binary-unpack-error (e) (binary-error-offset e))))

;;; The table of the Standard MIDI Files 1.0 specification, and #x80 from the issue.
(defparameter *vlq-vectors*
  '((#x00 #x00) (#x40 #x40) (#x7F #x7F)
    (#x80 #x81 #x00) (#x2000 #xC0 #x00) (#x3FFF #xFF #x7F)
    (#x4000 #x81 #x80 #x00) (#x100000 #xC0 #x80 #x00) (#x1FFFFF #xFF #xFF #x7F)
    (#x200000 #x81 #x80 #x80 #x00) (#x8000000 #xC0 #x80 #x80 #x00)
    (#x0FFFFFFF #xFF #xFF #xFF #x7F))
  "(integer octet ...)")

(deftest-parametrize vlq-vectors
    ((integer octets) :rows (mapcar (lambda (v) (list (first v) (rest v))) *vlq-vectors*)
     :ids (mapcar (lambda (v) (format nil "~(~X~)" (first v))) *vlq-vectors*))
  (let ((encoded (encode-vlq integer)))
    (ok (typep encoded '(simple-array (unsigned-byte 8) (*))))
    (ok (octets= octets encoded))
    (ok (equal (list integer (length octets)) (multiple-value-list (decode-vlq encoded))))))

(deftest vlq-offset-and-end
  (let ((octets #(9 #x81 #x00 #x05 #xFF)))
    (ok (equal '(128 3) (multiple-value-list (decode-vlq octets :offset 1))))
    (ok (equal '(5 4) (multiple-value-list (decode-vlq octets :offset 3 :end 4))))
    (ok (eql 5 (unpack-error-offset (lambda () (decode-vlq octets :offset 4)))) "cut by the buffer")
    (ok (eql 2 (unpack-error-offset (lambda () (decode-vlq octets :offset 1 :end 2)))) "cut by END")
    (ok (eql 3 (unpack-error-offset (lambda () (decode-vlq octets :offset 3 :end 3)))) "nothing to read")
    (ok (eql 5 (unpack-error-offset (lambda () (decode-vlq octets :offset 3 :end 6)))) "END past the buffer")))

(deftest vlq-longer-than-max-bytes
  (let ((five (encode-vlq (ash 1 28))))
    (ok (= 5 (length five)))
    (ok (eql 0 (unpack-error-offset (lambda () (decode-vlq five)))) "4 bytes unless told otherwise")
    (ok (eql (ash 1 28) (decode-vlq five :max-bytes 5)))
    (ok (eql (ash 1 28) (decode-vlq five :max-bytes nil)))
    (ok (eql 0 (unpack-error-offset (lambda () (decode-vlq #(#x81 #x80 0) :max-bytes 2)))))
    (ok (eql 3 (unpack-error-offset (lambda () (decode-vlq #(#x81 #x80 #x80))))) "short, not too long")))

(deftest vlq-refuses
  (ok (signals (encode-vlq -1) 'binary-pack-error))
  (ok (signals (encode-vlq 1.5) 'binary-pack-error))
  (ok (eql 1 (unpack-error-offset (lambda () (decode-vlq (vector #x81 300))))) "not an octet")
  (ok (signals (decode-vlq 12) 'binary-unpack-error))
  (ok (signals (decode-vlq #(1) :offset -1) 'type-error)))

(deftest pack-integer-24-bits
  (ok (typep (pack-integer 500000 3) '(simple-array (unsigned-byte 8) (*))))
  (ok (octets= #(#x07 #xA1 #x20) (pack-integer 500000 3)) "the tempo of 120 beats a minute")
  (ok (octets= #(#x20 #xA1 #x07) (pack-integer 500000 3 :endian :little)))
  (ok (octets= #(#xFF #xFF #xFE) (pack-integer -2 3 :signed t)))
  (ok (octets= #(#x80 0 0) (pack-integer (- (ash 1 23)) 3 :signed t))))

(deftest unpack-integer-24-bits
  (let ((octets #(1 #xFF #xFF #xFE)))
    (ok (eql #xFFFFFE (unpack-integer octets 3 :offset 1)))
    (ok (eql -2 (unpack-integer octets 3 :offset 1 :signed t)))
    (ok (eql #x01FFFF (unpack-integer octets 3)))
    (ok (eql #xFFFF01 (unpack-integer octets 3 :endian :little)))
    (ok (eql -255 (unpack-integer octets 3 :endian :little :signed t)))
    (ok (eql 2 (unpack-error-offset (lambda () (unpack-integer octets 3 :offset 2)))) "short")
    (ok (eql 1 (unpack-error-offset (lambda () (unpack-integer (vector 0 300 0) 3)))) "not an octet")))

(deftest-parametrize integers-of-every-width
    ((width) :rows '((1) (2) (3) (5) (6) (8) (16)) :ids '("1" "2" "3" "5" "6" "8" "16"))
  (dolist (endian '(:big :little))
    (dolist (signed '(nil t))
      (let* ((bits (* 8 width))
             (low (if signed (- (ash 1 (1- bits))) 0))
             (high (1- (+ low (ash 1 bits)))))
        (dolist (value (list low (1+ low) (ash high -1) high))
          (ok (eql value (unpack-integer (pack-integer value width :endian endian :signed signed) width
                                         :endian endian :signed signed))))
        (dolist (value (list (1- low) (1+ high)))
          (ok (signals (pack-integer value width :endian endian :signed signed) 'binary-pack-error)))))))

(deftest pack-integer-agrees-with-pack
  (ok (octets= (pack ">H" 513) (pack-integer 513 2)))
  (ok (octets= (pack "<i" -5) (pack-integer -5 4 :endian :little :signed t))))

(deftest pack-integer-refuses
  (ok (octets= #(0 0 7)
               (handler-bind ((binary-pack-error (lambda (c) (use-value 7 c))))
                 (pack-integer (ash 1 24) 3))))
  (ok (signals (pack-integer 1 0) 'type-error))
  (ok (signals (pack-integer 1 3 :endian :middle) 'type-error))
  (ok (signals (pack-integer "1" 3) 'binary-pack-error)))
