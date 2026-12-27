# binary-protocol

Python [`struct`](https://docs.python.org/3/library/struct.html) pack / unpack for [cl-stack](https://github.com/egao1980/cl-stack). Pure Lisp. Encodings stay in [`encoding-protocol`](https://github.com/egao1980/encoding-protocol) (RFC 4648 / QP).

```lisp
(asdf:load-system "binary-protocol")

(stack-binary:pack "<I" 1)
;; => #(1 0 0 0)

(stack-binary:unpack ">hhl" (stack-binary:pack ">hhl" 1 2 3))
;; => (1 2 3)

(stack-binary:calcsize "<2hI")
;; => 8
```

Endian: `<` `>` `!` `=` `@`. `@` / `=` use native endian and **standard** sizes (no C alignment).

Codes: `x` `c` `b` `B` `?` `h` `H` `i` `I` `l` `L` `q` `Q` `f` `d` `s`. Not `e` `n` `N` `P` `p`.

## Integers outside the format language

Python's `struct` has no code for these, so they are functions of their own and `pack` / `calcsize` stay
Python-compatible.

```lisp
(stack-binary:pack-integer 500000 3)               ; any width: a MIDI tempo in 24 bits
;; => #(7 161 32)
(stack-binary:unpack-integer #(0 7 161 32) 3 :offset 1)
;; => 500000
(stack-binary:unpack-integer #(254 255 255) 3 :endian :little :signed t)
;; => -2

(stack-binary:encode-vlq 128)                      ; variable-length quantity, shortest form
;; => #(129 0)
(stack-binary:decode-vlq #(129 0 64))
;; => 128, 2                                       ; the integer and the next offset
```

- `pack-integer value width &key (endian :big) signed`: out of range is a `binary-pack-error` with
  `use-value`, as in `pack`.
- `unpack-integer octets width &key (offset 0) (endian :big) signed`: a short buffer is a
  `binary-unpack-error` whose offset is `offset`.
- `decode-vlq octets &key (offset 0) end (max-bytes 4)` reads nothing at or after `end`. A quantity cut
  short is a `binary-unpack-error` at `end`; one longer than `max-bytes` is one at `offset`. 4 is the
  limit of Standard MIDI Files; `nil` is no limit.

## IEEE 754 bits

For other wire formats (CBOR, Avro, ...): the same on SBCL, CCL and ABCL.

```lisp
(stack-binary:float-bits 1.5d0 16)                 ; value, size: 16, 32 or 64
;; => 15872                                        ; #x3e00
(stack-binary:bits-float #x3e00 16)
;; => 1.5d0
```

- `bits-float` gives a double for 64 and 16 (as Python's `e`), a single for 32.
- Every bit pattern comes back: infinities, `-0.0`, subnormals, NaN sign and payload. (`pack` writes any
  NaN as the quiet NaN.)
- `float-bits` rounds to nearest, ties to even. A finite value too large for the size is a
  `floating-point-overflow`.
- A NaN keeps the payload bits that fit when the size changes.

## License

MIT — see [LICENSE](LICENSE).
