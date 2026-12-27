(in-package #:binary-protocol/tests)

;;; FLOAT-BITS / BITS-FLOAT. The hex columns are Python's struct.pack with e, f
;;; and d; :OVERFLOW is its OverflowError.

(deftest-parametrize float-bits-as-python
    ((value half single double)
     :rows '((1d0 #x3c00 #x3f800000 #x3ff0000000000000)
             (-2f0 #xc000 #xc0000000 #xc000000000000000)
             (-2 #xc000 #xc0000000 #xc000000000000000)
             (1/2 #x3800 #x3f000000 #x3fe0000000000000)
             (0 0 0 0)
             (0f0 0 0 0)
             (-0f0 #x8000 #x80000000 #x8000000000000000)
             (-0d0 #x8000 #x80000000 #x8000000000000000)
             ;; around the largest half
             (65504d0 #x7bff #x477fe000 #x40effc0000000000)
             (65519.99d0 #x7bff #x477feffd #x40effdffae147ae1)
             (65520d0 :overflow #x477ff000 #x40effe0000000000)
             (-65520d0 :overflow #xc77ff000 #xc0effe0000000000)
             ;; subnormal halves, ties to even
             (5.960464477539063d-8 1 #x33800000 #x3e70000000000000)
             (2.9802322387695312d-8 0 #x33000000 #x3e60000000000000)
             (2.980232238769532d-8 1 #x33000000 #x3e60000000000001)
             (6.103515625d-5 #x0400 #x38800000 #x3f10000000000000)
             (6.097555160522461d-5 #x03ff #x387fc000 #x3f0ff80000000000)
             (6.1005353927612305d-5 #x0400 #x387fe000 #x3f0ffc0000000000)
             ;; rounded once, from the double
             (0.1d0 #x2e66 #x3dcccccd #x3fb999999999999a)
             (1.00048828125d0 #x3c00 #x3f801000 #x3ff0020000000000)
             (1.0004882812500002d0 #x3c01 #x3f801000 #x3ff0020000000001)
             (1.00146484375d0 #x3c02 #x3f803000 #x3ff0060000000000)
             ;; around the largest and the smallest single
             (3.4028235677973362d38 :overflow #x7f7fffff #x47efffffefffffff)
             (3.4028235677973366d38 :overflow :overflow #x47effffff0000000)
             (7d-46 0 0 #x368ff868bf4d956a)
             (8d-46 0 1 #x369244ce242c5561)
             (1d-300 0 0 #x01a56e1fc2f8f359)))
  (loop for size in '(16 32 64)
        for expected in (list half single double)
        do (ok (eql expected
                    (handler-case (float-bits value size)
                      (floating-point-overflow () :overflow)))
               (format nil "~D bits" size))))

(deftest-parametrize every-bit-pattern-kept
    ((size bits)
     :rows '(;; infinities
             (16 #x7c00) (16 #xfc00) (32 #x7f800000) (32 #xff800000)
             (64 #x7ff0000000000000) (64 #xfff0000000000000)
             ;; quiet NaNs, sign and payload
             (32 #x7fc00000) (32 #xffc00000) (32 #x7fc12345) (32 #xffffffff)
             (64 #x7ff8000000000000) (64 #xfff8000000000000)
             (64 #x7ff8000012345678) (64 #xffffffffffffffff)
             ;; signalling NaNs
             (32 #x7f800001) (32 #xffa12345)
             (64 #x7ff0000000000001) (64 #xfff4000012345678)
             ;; zeros, subnormals, extremes
             (32 0) (32 #x80000000) (32 1) (32 #x80000001) (32 #x007fffff)
             (32 #x00800000) (32 #x7f7fffff) (32 #xff7fffff)
             (64 0) (64 #x8000000000000000) (64 1) (64 #x8000000000000001)
             (64 #x000fffffffffffff) (64 #x0010000000000000)
             (64 #x7fefffffffffffff) (64 #xffefffffffffffff)))
  (let ((x (bits-float bits size)))
    (ok (typep x (if (= size 32) 'single-float 'double-float)))
    (ok (= bits (float-bits x size)) (format nil "~(~X~)" (float-bits x size)))))

(deftest every-half
  (ok (null (loop for bits below 65536
                  unless (= bits (float-bits (bits-float bits 16) 16))
                    collect bits))
      "all 65536 halves come back, NaN payloads too")
  (ok (null (loop for bits below 65536
                  for exponent = (ldb (byte 5 10) bits)
                  for fraction = (ldb (byte 10 0) bits)
                  unless (or (= exponent 31)
                             (= (rational (bits-float bits 16))
                                (* (if (logbitp 15 bits) -1 1)
                                   (if (zerop exponent)
                                       (/ fraction (expt 2 24))
                                       (* (+ 1024 fraction) (expt 2 (- exponent 25)))))))
                    collect bits))
      "and have the value of the formula"))

(deftest-parametrize nan-between-sizes
    ((from bits to expected)
     :rows '((32 #xffc12345 64 #xfff82468a0000000)
             (64 #xfff82468a0000000 32 #xffc12345)
             (64 #x7ff8000000000000 16 #x7e00)
             (16 #xfe01 64 #xfff8040000000000)
             ;; the payload bits that fit are zero: still a NaN
             (64 #x7ff0000000000001 32 #x7fc00000)
             (32 #x7f800001 16 #x7e00)))
  (ok (= expected (float-bits (bits-float bits from) to))
      (format nil "~(~X~)" (float-bits (bits-float bits from) to))))

(deftest infinities
  (ok (> (bits-float #x7c00 16) most-positive-double-float))
  (ok (< (bits-float #xff800000 32) most-negative-single-float))
  (ok (= #x7f800000 (float-bits (bits-float #x7ff0000000000000 64) 32))
      "an infinity is no overflow")
  (ok (= #xfc00 (float-bits (bits-float #xff800000 32) 16))))

(deftest float-bits-arguments
  (ok (signals (float-bits "1" 32) 'type-error))
  (ok (signals (float-bits 1f0 80) 'type-error))
  (ok (signals (bits-float -1 32) 'type-error))
  (ok (signals (bits-float #x10000 16) 'type-error))
  (ok (signals (float-bits (expt 10 400) 64) 'floating-point-overflow))
  (ok (signals (float-bits (- (expt 10 400)) 16) 'floating-point-overflow)))
