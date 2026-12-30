# sml-msgpack

[![CI](https://github.com/sjqtentacles/sml-msgpack/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-msgpack/actions/workflows/ci.yml)

MessagePack binary serialization (spec v2.0) in pure Standard ML

## Installation

```
smlpkg add github.com/sjqtentacles/sml-msgpack
smlpkg sync
```

## Usage

```sml
(* Build a one-byte string from an int 0-255 *)
fun b (n : int) : string = String.str (Char.chr n)
fun bs (ns : int list) : string = String.concat (List.map b ns)

(* Encode values to the MessagePack wire format *)
val () = print (Msgpack.encode Msgpack.Nil)                 (* 0xc0 *)
val () = print (Msgpack.encode (Msgpack.Bool true))         (* 0xc3 *)
val () = print (Msgpack.encode (Msgpack.Int (IntInf.fromInt 256)))
                                                            (* 0xcd 0x01 0x00 *)
val () = print (Msgpack.encode (Msgpack.Str "hello"))       (* 0xa5 hello *)

(* The smallest encoding family is always chosen automatically *)
val arr = Msgpack.Array [ Msgpack.Int (IntInf.fromInt 1)
                        , Msgpack.Int (IntInf.fromInt 2)
                        , Msgpack.Int (IntInf.fromInt 3) ]
val () = print (Msgpack.encode arr)                         (* 0x93 0x01 0x02 0x03 *)

val m = Msgpack.Map [(Msgpack.Str "a", Msgpack.Int (IntInf.fromInt 1))]
val () = print (Msgpack.encode m)                           (* 0x81 0xa1 0x61 0x01 *)

(* Floats are always encoded as IEEE 754 float64 (0xcb) *)
val () = print (Msgpack.encode (Msgpack.Float 3.14))

(* Binary blobs and extension types *)
val () = print (Msgpack.encode (Msgpack.Bin (bs [0xde, 0xad])))
val () = print (Msgpack.encode (Msgpack.Ext (1, b 0x02)))

(* Decode raises Fail on malformed/truncated input and on trailing bytes *)
val decoded = Msgpack.decode (bs [0x93, 0x01, 0x02, 0x03])
(* val decoded = Array [Int 1, Int 2, Int 3] *)
```

The data model:

```sml
datatype t
  = Nil
  | Bool   of bool
  | Int    of IntInf.int
  | Float  of real
  | Str    of string
  | Bin    of string
  | Array  of t list
  | Map    of (t * t) list
  | Ext    of int * string
```

`encode : t -> string` serializes a value, choosing the smallest format
family for each value (fixint/uint/int families, fixstr/str8/16/32,
bin8/16/32, fixarray/array16/32, fixmap/map16/32, fixext/ext8/16/32).
It raises `Fail` for an `Int` outside -2^63 .. 2^64-1 and for an `Ext` type
outside -128 .. 255. The type is a signed byte, and negative types are reserved
by the spec, e.g. -1 for timestamps. `encode` accepts 128 .. 255 as the unsigned
spelling of -128 .. -1; `decode` always returns the signed value, so
`Ext (255, s)` comes back as `Ext (~1, s)`.
`decode : string -> t` parses a string holding exactly one value and raises
`Fail` on malformed or truncated input and on trailing bytes.
`decodePrefix : string * int -> t * int` parses the value at an offset and
returns the offset after it, for concatenated values.
All multibyte integers are big-endian per the MessagePack specification.

`encodeCanonical : t -> string` produces a *canonical* encoding so that equal
values always serialize to identical bytes. MessagePack has no official
canonical spec, so this library defines one:

- **Minimal encoding** — every value uses the shortest format family. The
  plain `encode` already does this, so `encodeCanonical` reuses it for all
  non-map values (and is byte-for-byte equal to `encode` on any map-free
  value).
- **Sorted map keys** — within every map, each key is itself canonically
  encoded to bytes, and the entries are emitted in ascending *bytewise
  lexicographic* order of those key bytes (compared byte by byte, with a
  shorter prefix sorting first). This is applied recursively to nested maps
  and arrays.

```sml
(* Keys are sorted by their encoded bytes, regardless of insertion order. *)
val m = Msgpack.Map [ (Msgpack.Int (IntInf.fromInt 3), Msgpack.Int (IntInf.fromInt 4))
                    , (Msgpack.Int (IntInf.fromInt 1), Msgpack.Int (IntInf.fromInt 2)) ]
val () = print (Msgpack.encodeCanonical m)   (* 0x82 0x01 0x02 0x03 0x04 *)
```

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
encodes and decodes a nested `Map`/`Array`/`Float` value, and shows
`encodeCanonical` producing identical bytes for the same map regardless of
key insertion order (output is byte-identical under MLton and Poly/ML):

```
MessagePack encode/decode round trip over a nested value:
  encoded length      = 61 bytes
  decoded value       = {Str name: Str sml-msgpack, Str version: Int 2, Str tags: [Str codec, Str binary], Str ratio: Float 0.855}
  round-trip matches  = true

encodeCanonical ignores map key insertion order:
  canonical(m1) length = 10 bytes
  canonical(m2) length = 10 bytes
  canonical bytes equal = true
```

## Testing

```
make test       # MLton
make test-poly  # Poly/ML
```

## License

MIT
