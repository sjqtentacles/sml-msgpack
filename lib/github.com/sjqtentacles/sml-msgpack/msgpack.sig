(* msgpack.sig — MessagePack (spec v2.0) encoder/decoder contract *)
signature MSGPACK =
sig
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

  (* Raises Fail for an `Int` outside -2^63 .. 2^64-1 or an `Ext` type outside
     -128 .. 255, which the format cannot represent. The type is a signed byte;
     128 .. 255 is accepted as the unsigned spelling of -128 .. -1, and `decode`
     always returns the signed value: `Ext (255, s)` comes back as
     `Ext (~1, s)`. *)
  val encode : t -> string

  (* Decodes a string holding exactly one value. Raises Fail on malformed or
     truncated input and on bytes left over after the value. *)
  val decode : string -> t

  (* `decodePrefix (s, i)` decodes the value starting at offset `i` and also
     returns the offset just after it, for reading several values in a row.
     Raises Fail on malformed or truncated input, or if `i` is not within
     0 .. size s. *)
  val decodePrefix : string * int -> t * int

  (* Canonical encoding: the minimal MessagePack encoding (same byte choices
     as `encode`, which already picks the shortest format family) with map
     keys emitted in ascending bytewise lexicographic order of their own
     canonical-encoded key bytes (plain byte-string comparison: byte by byte,
     a shorter prefix sorting first). Applied recursively to nested maps and
     arrays, so equal values always produce identical bytes regardless of the
     order map keys were supplied in. *)
  val encodeCanonical : t -> string
end
