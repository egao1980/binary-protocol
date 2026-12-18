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

(defun %round-float (value proto)
  "Real VALUE rounded to nearest in PROTO's float format, as Python's struct
(an integer goes through a double first). A finite VALUE too large for the
format is a FLOATING-POINT-OVERFLOW (Python: OverflowError)."
  (let ((f (with-ieee-traps-masked
               (float (if (floatp value) value (float value 1d0)) proto))))
    (when (and (%inf-p f) (not (%inf-p value)))
      (error 'floating-point-overflow :operation 'float :operands (list value)))
    f))

(defun %encode-float-bits (value single-p)
  "IEEE binary32 (SINGLE-P) or binary64 bits of VALUE. A NaN is written as
the quiet NaN 7fc00000 / 7ff8000000000000."
  (let ((f (%round-float value (if single-p 1f0 1d0))))
    (cond ((%nan-p f) (if single-p #x7fc00000 #x7ff8000000000000))
          (single-p (float-features:single-float-bits f))
          (t (float-features:double-float-bits f)))))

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
