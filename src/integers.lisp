(in-package #:binary-protocol)

;;; Integers outside the struct mini-language: any width (#3) and variable-length
;;; quantities (#2). PACK, UNPACK and CALCSIZE stay as Python's struct.

(defun pack-integer (value width &key (endian :big) signed)
  "VALUE in WIDTH bytes, as a fresh octet vector. ENDIAN is :BIG or :LITTLE;
SIGNED: two's complement. A VALUE that does not fit is a BINARY-PACK-ERROR with
the USE-VALUE restart, as in PACK."
  (check-type width (integer 1))
  (check-type endian (member :big :little))
  (let ((octets (make-octets width)))
    (write-int octets 0 width endian (coerce-int value width signed))
    octets))

(defun unpack-integer (octets width &key (offset 0) (endian :big) signed)
  "The integer in the WIDTH bytes of OCTETS from OFFSET. Fewer bytes than that:
BINARY-UNPACK-ERROR at OFFSET."
  (check-type width (integer 1))
  (check-type offset (integer 0))
  (check-type endian (member :big :little))
  (%check-octets octets offset width)
  (unless (<= (+ offset width) (length octets))
    (error 'binary-unpack-error
           :offset offset
           :message (cl:format nil "buffer too short: need ~D bytes from ~D" width offset)))
  (let ((bits (read-int octets offset width endian)))
    (if signed (signed-value bits width) bits)))

(defun encode-vlq (integer)
  "INTEGER as a variable-length quantity (big-endian base 128, bit 7 set on every
byte but the last), shortest form, as a fresh octet vector: #x80 -> #(#x81 0).
Anything but a non-negative integer is a BINARY-PACK-ERROR."
  (unless (typep integer '(integer 0))
    (error 'binary-pack-error
           :message (cl:format nil "expected a non-negative integer, got ~S" integer)))
  (let* ((count (max 1 (ceiling (integer-length integer) 7)))
         (octets (make-octets count)))
    (dotimes (k count octets)
      (let ((group (ldb (byte 7 (* 7 (- count k 1))) integer)))
        (setf (aref octets k) (if (< k (1- count)) (logior group #x80) group))))))

(defun decode-vlq (octets &key (offset 0) end (max-bytes 4))
  "The variable-length quantity at OFFSET of OCTETS, as (values integer
next-offset). No byte at or after END (default: the length) is read.
BINARY-UNPACK-ERROR at END when it comes before the last byte of the quantity,
and at OFFSET when the quantity is longer than MAX-BYTES. The default 4 is the
limit of Standard MIDI Files; NIL is no limit."
  (check-type offset (integer 0))
  (check-type end (or null (integer 0)))
  (check-type max-bytes (or null (integer 1)))
  (%check-octets octets offset 0)
  (let* ((end (or end (length octets)))
         (limit (if max-bytes (min end (+ offset max-bytes)) end))
         (value 0))
    (unless (<= end (length octets))
      (error 'binary-unpack-error
             :offset (length octets)
             :message (cl:format nil "end ~D is past the buffer" end)))
    (loop for i from offset below limit
          for octet = (aref octets i)
          do (%check-octets octets i 1)
             (setf value (logior (ash value 7) (logand octet #x7F)))
             (unless (logbitp 7 octet)
               (return-from decode-vlq (values value (1+ i)))))
    (if (and max-bytes (>= (- end offset) max-bytes))
        (error 'binary-unpack-error
               :offset offset
               :message (cl:format nil "variable-length quantity longer than ~D bytes" max-bytes))
        (error 'binary-unpack-error
               :offset end
               :message "buffer ends inside a variable-length quantity"))))
