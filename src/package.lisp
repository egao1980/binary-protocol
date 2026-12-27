(defpackage #:binary-protocol
  (:use #:cl)
  (:nicknames #:stack-binary)
  (:export #:binary-error
           #:binary-format-error
           #:binary-pack-error
           #:binary-unpack-error
           #:binary-error-message
           #:binary-error-format
           #:binary-error-offset

           #:calcsize
           #:pack
           #:unpack
           #:pack-into
           #:unpack-from

           #:pack-integer
           #:unpack-integer
           #:encode-vlq
           #:decode-vlq
           #:float-bits
           #:bits-float))

(in-package #:binary-protocol)
