(in-package #:binary-protocol)

(defmacro with-ieee-traps-masked (&body body)
  "BODY with the float traps masked, so infinities, NaNs and denormals are
values, not ARITHMETIC-ERRORs. float-features: the same path on every
implementation."
  `(float-features:with-float-traps-masked
       (:overflow :underflow :inexact :invalid :divide-by-zero)
     ,@body))

(defun %nan-p (x)
  "Is X a float NaN? Tests the bits: (= NaN NaN) can trap."
  (and (floatp x) (float-features:float-nan-p x)))

(defun %inf-p (x)
  "Is X a float infinity?"
  (and (floatp x) (float-features:float-infinity-p x)))

(defun %fraction-width (size)
  "Fraction bits of the IEEE format of SIZE bits."
  (ecase size (16 10) (32 23) (64 52)))

(defun %overflow (value)
  (error 'floating-point-overflow :operation 'float :operands (list value)))

(defun %rational-bits (value size)
  "IEEE bits of the rational VALUE in SIZE bits, rounded once to nearest, ties
to even, in integer arithmetic."
  (if (zerop value)
      0
      (let* ((magnitude (abs value))
             (width (%fraction-width size))
             (bias (1- (ash 1 (- size width 2))))
             (guess (- (integer-length (numerator magnitude))
                       (integer-length (denominator magnitude))))
             (exponent (if (< magnitude (expt 2 guess)) (1- guess) guess))
             ;; a subnormal has the exponent of the smallest normal
             (exponent (max exponent (- 1 bias)))
             ;; the leading 1 of a normal, and a carry out of the fraction, go
             ;; on into the exponent field
             (bits (+ (values (round (* magnitude (expt 2 (- width exponent)))))
                      (ash (+ exponent bias -1) width))))
        (when (>= bits (ash (1- (ash 1 (- size width 1))) width))
          (%overflow value))
        (if (minusp value) (logior bits (ash 1 (1- size))) bits))))

(defun %rational-to-double (value)
  ;; Past this bound FLOAT is an error of its own on each implementation.
  (when (>= (abs value) (- (expt 2 1024) (expt 2 970)))
    (%overflow value))
  ;; ABCL: FLOAT of a ratio is 0 for subnormals and can be 1 ulp off.
  #+abcl (decode-float64 (%rational-bits value 64))
  #-abcl (with-ieee-traps-masked (float value 1d0)))

(defun %round-float (value size)
  "Real VALUE, no NaN, rounded to nearest in the float of SIZE bits, 32 or 64,
as Python's struct (an integer goes through a double first). A finite VALUE too
large for the format is a FLOATING-POINT-OVERFLOW (Python: OverflowError)."
  (let ((value (if (floatp value) value (%rational-to-double value))))
    (cond ((= size 64) (with-ieee-traps-masked (float value 1d0)))
          ((typep value 'single-float) value)
          ((%inf-p value)
           (if (plusp value)
               float-features:single-float-positive-infinity
               float-features:single-float-negative-infinity))
          ((zerop value) (if (minusp (float-sign value)) -0f0 0f0))
          (t
           ;; ABCL: FLOAT of a double out of range is a TYPE-ERROR.
           #+abcl (decode-float32 (%rational-bits (rational value) 32))
           #-abcl (let ((f (with-ieee-traps-masked (float value 1f0))))
                    (if (%inf-p f) (%overflow value) f))))))

(defun %raw-bits (x)
  "The bits of the float X, a NaN's payload too."
  (etypecase x
    (double-float
     ;; ABCL's own functions give the one canonical NaN.
     #+abcl (ldb (byte 64 0) (java:jstatic "doubleToRawLongBits" "java.lang.Double" x))
     #-abcl (float-features:double-float-bits x))
    (single-float
     #+abcl (ldb (byte 32 0) (java:jstatic "floatToRawIntBits" "java.lang.Float" x))
     #-abcl (float-features:single-float-bits x))))

(defun %encode-float-bits (value single-p)
  "IEEE binary32 (SINGLE-P) or binary64 bits of VALUE. A NaN is written as
the quiet NaN 7fc00000 / 7ff8000000000000."
  (cond ((not (%nan-p value)) (%raw-bits (%round-float value (if single-p 32 64))))
        (single-p #x7fc00000)
        (t #x7ff8000000000000)))

(defun encode-float32 (value)
  (%encode-float-bits value t))

(defun encode-float64 (value)
  (%encode-float-bits value nil))

(defun decode-float32 (bits)
  "The single float of BITS; infinities and NaNs (signalling ones too) as
Python's struct.unpack returns them."
  (with-ieee-traps-masked (float-features:bits-single-float bits)))

(defun decode-float64 (bits)
  "The double float of BITS, as DECODE-FLOAT32."
  (with-ieee-traps-masked (float-features:bits-double-float bits)))

;;; FLOAT-BITS and BITS-FLOAT: the conversions other wire formats need. Unlike
;;; PACK they keep NaN payloads, and they know halves. NaNs and halves are
;;; converted as integers: float arithmetic may trap on a signalling NaN or set
;;; its quiet bit.

(deftype float-size ()
  "The IEEE 754 interchange formats binary16, binary32 and binary64."
  '(member 16 32 64))

(defun %nan-to-size (bits from to)
  "The NaN BITS of FROM bits in TO bits: same sign, and the payload aligned at
the quiet bit. A payload with nothing left in TO bits becomes the quiet NaN."
  (let* ((from-width (%fraction-width from))
         (to-width (%fraction-width to))
         (payload (ash (ldb (byte from-width 0) bits) (- to-width from-width))))
    (logior (ash (ldb (byte 1 (1- from)) bits) (1- to))
            (ash (1- (ash 1 (- to to-width 1))) to-width)
            (if (zerop payload) (ash 1 (1- to-width)) payload))))

(defun %half-to-double-bits (bits)
  "Double bits of the half BITS (no NaN)."
  (let ((sign (ash (ldb (byte 1 15) bits) 63))
        (exponent (ldb (byte 5 10) bits))
        (fraction (ldb (byte 10 0) bits)))
    (cond ((= exponent 31) (logior sign (ash #x7ff 52)))
          ((plusp exponent)
           (logior sign (ash (+ exponent 1008) 52) (ash fraction 42)))
          ((zerop fraction) sign)
          (t ;; a subnormal half is a normal double
           (let ((high (1- (integer-length fraction))))
             (logior sign
                     (ash (+ high 999) 52)
                     (ash (ldb (byte high 0) fraction) (- 52 high))))))))

(defun float-bits (value size)
  "The IEEE 754 bits of the real VALUE as an unsigned integer of SIZE bits: 16,
32 or 64. Rounds to nearest, ties to even; a finite VALUE too large for SIZE is a
FLOATING-POINT-OVERFLOW. Infinities, the sign of zero, subnormals and NaNs with
their payload are kept."
  (check-type value real)
  (check-type size float-size)
  (cond ((%nan-p value)
         (%nan-to-size (%raw-bits value) (if (typep value 'double-float) 64 32) size))
        ((/= size 16) (%raw-bits (%round-float value size)))
        (t (let* ((double (%round-float value 64))
                  (sign (if (minusp (float-sign double)) #x8000 0)))
             (logior sign (if (%inf-p double)
                              #x7c00
                              (%rational-bits (rational double) 16)))))))

(defun bits-float (bits size)
  "The float of the IEEE 754 BITS, an unsigned integer of SIZE bits: a double for
64, a single for 32. A half (16) comes as the double of the same value, as in
Python. The reverse of FLOAT-BITS for every bit pattern."
  (check-type size float-size)
  (unless (typep bits `(unsigned-byte ,size))
    (error 'type-error :datum bits :expected-type `(unsigned-byte ,size)))
  (ecase size
    (32 (decode-float32 bits))
    (64 (decode-float64 bits))
    (16 (decode-float64 (if (and (= (ldb (byte 5 10) bits) 31)
                                 (plusp (ldb (byte 10 0) bits)))
                            (%nan-to-size bits 16 64)
                            (%half-to-double-bits bits))))))
