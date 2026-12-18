(in-package #:binary-protocol/tests)

(defun octets= (a b)
  (and (= (length a) (length b))
       (every #'= a b)))

(deftest pack-endian-ints
  (ok (octets= #(1 0 0 0) (pack "<I" 1)))
  (ok (octets= #(0 0 0 1) (pack ">I" 1)))
  (ok (octets= #(#xfe #xff) (pack "<h" -2)))
  (ok (octets= #(#xff #xfe) (pack ">h" -2)))
  (ok (octets= #(1 0 2 0) (pack "<2H" 1 2)))
  (ok (octets= #(0 1 0 2 0 0 0 3) (pack ">hhl" 1 2 3)))
  (ok (octets= #(#xff) (pack "<b" -1)))
  (ok (octets= #(0 0 0 0 0 0 0 1) (pack ">Q" 1))))

(deftest pack-pad-bool-char-string
  (ok (octets= #(0 0 0 0) (pack "4x")))
  (ok (octets= #(1) (pack "?" t)))
  (ok (octets= #(0) (pack "?" nil)))
  (ok (octets= #(65) (pack "c" #\A)))
  (ok (octets= #(97 98 0) (pack "3s" "ab")))
  (ok (octets= #(97 98 99) (pack "3s" "abcd"))))

(deftest pack-floats
  (ok (octets= #(0 0 #x80 #x3f) (pack "<f" 1.0)))
  (ok (octets= #(#x3f #x80 0 0) (pack ">f" 1.0)))
  (ok (octets= #(0 0 0 0 0 0 #xf0 #x3f) (pack "<d" 1.0d0))))

(deftest unpack-roundtrip
  (ok (equal '(1 2 3) (unpack ">hhl" (pack ">hhl" 1 2 3))))
  (ok (equal '(-2) (unpack "<h" (pack "<h" -2))))
  (ok (equal '(t) (unpack "?" (pack "?" t))))
  (ok (equal '(nil) (unpack "?" (pack "?" nil))))
  (ok (equal '(#\A) (unpack "c" (pack "c" #\A)))))

(deftest unpack-string
  (ok (octets= #(97 98 0) (first (unpack "3s" (pack "3s" "ab"))))))

(deftest float-roundtrip
  (ok (= 1.0s0 (first (unpack "<f" (pack "<f" 1.0)))))
  (ok (= -2.0s0 (first (unpack ">f" (pack ">f" -2.0)))))
  (ok (= 1.0d0 (first (unpack "<d" (pack "<d" 1.0d0))))))

(deftest ieee-specials-unpack-as-in-python
  ;; struct.unpack('!d', ...) / ('!f', ...) give inf, -inf and nan; with
  ;; SBCL's default float traps they used to be ARITHMETIC-ERRORs.
  (let ((inf (first (unpack "!d" #(127 240 0 0 0 0 0 0))))
        (-inf (first (unpack "!f" #(255 128 0 0))))
        (nan (first (unpack "!d" #(127 248 0 0 0 0 0 0))))
        (snan (first (unpack "!d" #(127 240 0 0 0 0 0 1)))))
    (ok (and (typep inf 'double-float) (> inf most-positive-double-float)) "+infinity")
    (ok (and (typep -inf 'single-float) (< -inf most-negative-single-float)) "-infinity")
    (ok (float-features:float-nan-p nan) "a quiet NaN")
    (ok (float-features:float-nan-p snan) "a signalling NaN reads as a NaN too")))

(deftest ieee-specials-pack-as-in-python
  ;; struct.pack bytes for inf, -inf and nan.
  (let ((inf (first (unpack "!d" #(127 240 0 0 0 0 0 0))))
        (nan (first (unpack "!d" #(127 240 0 0 0 0 0 1)))))
    (ok (octets= #(127 240 0 0 0 0 0 0) (pack "!d" inf)))
    (ok (octets= #(255 128 0 0) (pack "!f" (- inf))) "-inf as a single")
    (ok (octets= #(127 248 0 0 0 0 0 0) (pack "!d" nan)) "NaN is written as Python's quiet NaN")
    (ok (octets= #(127 192 0 0) (pack "!f" nan)))))

(defun hex-octets (hex)
  (let ((out (make-array (floor (length hex) 2))))
    (dotimes (i (length out) out)
      (setf (aref out i) (parse-integer hex :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))))

;;; Python 3.13 struct.pack('>f' / '>d', value).hex() for each value.
(defparameter *ieee-vectors*
  `((">f" ,float-features:double-float-positive-infinity "7f800000")
    (">d" ,float-features:double-float-positive-infinity "7ff0000000000000")
    (">f" ,float-features:double-float-negative-infinity "ff800000")
    (">d" ,float-features:double-float-negative-infinity "fff0000000000000")
    (">f" -0d0 "80000000")
    (">d" -0d0 "8000000000000000")
    (">f" 0.1d0 "3dcccccd")
    (">d" 0.1d0 "3fb999999999999a")
    (">f" 3.4028234663852886d38 "7f7fffff")
    (">f" 3.402823567797336d38 "7f7fffff")
    (">f" 1.1754943508222875d-38 "00800000")
    (">f" 1.1754942106924411d-38 "007fffff")
    (">f" 1.401298464324817d-45 "00000001")
    (">f" 1.0509738482436129d-45 "00000001")
    (">f" 2.2250738585072014d-308 "00000000")
    (">d" 1.7976931348623157d308 "7fefffffffffffff")
    (">d" 2.2250738585072014d-308 "0010000000000000")
    (">d" ,(expt 2 -1074) "0000000000000001")
    (">d" ,(- (expt 2 -1022) (expt 2 -1074)) "000fffffffffffff")
    (">d" ,(expt 2 1023) "7fe0000000000000")))

(deftest ieee-pack-as-in-python
  (loop for (fmt value hex) in *ieee-vectors*
        do (ok (octets= (hex-octets hex) (pack fmt value))
               (format nil "~A ~S packs as ~A" fmt value hex))))

(deftest ieee-unpack-round-trips
  ;; Every vector's bits read back and pack to the same bits: infinities,
  ;; signed zero, max and min finite, denormals.
  (loop for (fmt nil hex) in *ieee-vectors*
        for octets = (hex-octets hex)
        do (ok (octets= octets (pack fmt (first (unpack fmt octets))))
               (format nil "~A ~A round-trips" fmt hex)))
  (ok (= (expt 2 -149) (rational (first (unpack ">f" (hex-octets "00000001")))))
      "smallest single denormal")
  (ok (= (expt 2 -1074) (rational (first (unpack ">d" (hex-octets "0000000000000001")))))
      "smallest double denormal")
  (ok (= most-positive-single-float (first (unpack ">f" (hex-octets "7f7fffff")))))
  (ok (= most-negative-double-float (first (unpack ">d" (hex-octets "ffefffffffffffff"))))))

(deftest pack-into-offset
  (let ((buf (make-array 6 :element-type '(unsigned-byte 8) :initial-contents '(9 9 9 9 9 9))))
    (pack-into buf "<H" '(7) :start 2)
    (ok (octets= #(9 9 7 0 9 9) buf))))

(defun ff-buffer (n)
  (make-array n :element-type '(unsigned-byte 8) :initial-element 255))

(deftest pack-into-zeroes-pad-bytes
  ;; #7, Python: struct.pack_into("<xxH", b, 0, 1) -> 00000100
  (ok (octets= #(0 0 1 0) (pack-into (ff-buffer 4) "<xxH" '(1)))))

(deftest pack-into-writes-nothing-on-error
  ;; #7: the caller's buffer is untouched when the values do not fit.
  (dolist (case '(("<H" (1 2)) ("<HH" (1)) ("<HH" (1 70000)) ("<Hf" (1 1d300))))
    (let ((buf (ff-buffer 8)))
      (ok (signals (pack-into buf (first case) (second case)) 'binary-pack-error)
          (first case))
      (ok (octets= (ff-buffer 8) buf) (first case)))))

(deftest pack-float-errors-are-pack-errors
  ;; #7, Python: "float too large to pack with f format" /
  ;; "required argument is not a float".
  (ok (signals (pack "<f" 1d300) 'binary-pack-error))
  (ok (signals (pack "<f" -1d300) 'binary-pack-error))
  (ok (signals (pack "<f" (expt 10 39)) 'binary-pack-error))
  (ok (signals (pack "<f" 3.4028235677973366d38) 'binary-pack-error)
      "rounds past the largest single")
  (ok (signals (pack "<d" (expt 10 400)) 'binary-pack-error))
  (ok (signals (pack "<f" "x") 'binary-pack-error))
  (ok (signals (pack "<d" :x) 'binary-pack-error)))

(deftest hostile-counts-fail-fast
  ;; Declared counts larger than the data fail before any allocation.
  (let ((t0 (get-internal-real-time)))
    (ok (signals (unpack "<1000000000s" (pack "<4s" "abcd")) 'binary-unpack-error))
    (ok (signals (unpack "<1000000000I" (pack "<I" 1)) 'binary-unpack-error))
    (ok (signals (pack-into (ff-buffer 8) "<1000000000x" '()) 'binary-pack-error))
    (ok (signals (pack "<1000000000H" 1) 'binary-pack-error))
    (ok (< (- (get-internal-real-time) t0) (* 2 internal-time-units-per-second))
        "under two seconds")))

(deftest unpack-from-offset
  (ok (equal '(7) (unpack-from "<H" #(9 9 7 0 9 9) :offset 2))))

(deftest pack-overflow
  (ok (signals (pack "<B" 256) 'binary-pack-error))
  (ok (signals (pack "<h" 40000) 'binary-pack-error)))

(deftest pack-overflow-use-value
  (ok (octets= #(3)
               (handler-bind ((binary-pack-error
                               (lambda (c)
                                 (use-value 3 c))))
                 (pack "<B" 256)))))

(deftest arity-errors
  (ok (signals (pack "<HH" 1) 'binary-pack-error))
  (ok (signals (pack "<H" 1 2) 'binary-pack-error)))

(deftest unpack-short
  (ok (signals (unpack "<I" #(1 2)) 'binary-unpack-error)))

(deftest native-endian-roundtrip
  (ok (equal '(#x1122) (unpack "=H" (pack "=H" #x1122))))
  (ok (equal '(#x01020304) (unpack "=I" (pack "=I" #x01020304)))))

(deftest unpack-from-checks-only-read-bytes
  ;; #4: a general vector is checked only over the bytes the format reads.
  (ok (equal '(7) (unpack-from "<H" (vector 9 :junk 7 0 300 9) :offset 2)))
  (ok (equal '(7) (unpack "<H" (vector 9 :junk 7 0 300 9) :start 2))))

(deftest unpack-from-bad-element-offset
  (let ((c (handler-case (unpack-from "<H" (vector 9 9 7 300) :offset 2)
             (binary-unpack-error (e) e))))
    (ok (typep c 'binary-unpack-error))
    (ok (eql 3 (binary-error-offset c)) "error names the bad byte")))

(deftest unpack-from-not-a-vector
  (ok (signals (unpack "<H" '(1 2)) 'binary-unpack-error))
  (ok (signals (unpack-from "<H" "ab") 'binary-unpack-error)))

(deftest unpack-from-octet-vector-many-fields
  ;; Field-by-field reads over a large octet buffer (#4: no whole-buffer scan).
  (let ((buf (make-array 1000000 :element-type '(unsigned-byte 8) :initial-element 1)))
    (ok (= 5000 (loop for i from 0 below 5000
                      sum (first (unpack-from "B" buf :offset i)))))))
