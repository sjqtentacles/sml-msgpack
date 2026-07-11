(* demo.sml - encode/decode a nested MessagePack value and show that
   encodeCanonical is independent of map key insertion order. Deterministic:
   no wall-clock, no raw byte dumps of encoded output (Float uses a fixed
   decimal format with negative zero normalized). *)

structure M = Msgpack

fun normZero (r : real) : real = if Real.== (r, 0.0) then 0.0 else r
fun fmtReal (r : real) : string = Real.fmt (StringCvt.FIX (SOME 3)) (normZero r)

(* t has no built-in show; render it ourselves so we can print/compare the
   decoded value instead of dumping raw bytes. *)
fun toString M.Nil        = "Nil"
  | toString (M.Bool b)   = "Bool " ^ Bool.toString b
  | toString (M.Int i)    = "Int " ^ IntInf.toString i
  | toString (M.Float r)  = "Float " ^ fmtReal r
  | toString (M.Str s)    = "Str " ^ s
  | toString (M.Bin s)    = "Bin<" ^ Int.toString (String.size s) ^ ">"
  | toString (M.Ext (ty, data)) =
      "Ext(" ^ Int.toString ty ^ ",<" ^ Int.toString (String.size data) ^ ">)"
  | toString (M.Array xs) =
      "[" ^ String.concatWith ", " (List.map toString xs) ^ "]"
  | toString (M.Map ps) =
      "{" ^ String.concatWith ", "
              (List.map (fn (k, v) => toString k ^ ": " ^ toString v) ps) ^ "}"

val () = print "MessagePack encode/decode round trip over a nested value:\n"

val value =
  M.Map
    [ (M.Str "name", M.Str "sml-msgpack")
    , (M.Str "version", M.Int (IntInf.fromInt 2))
    , (M.Str "tags", M.Array [M.Str "codec", M.Str "binary"])
    , (M.Str "ratio", M.Float 0.855)
    ]

val encoded = M.encode value
val () = print ("  encoded length      = "
                ^ Int.toString (String.size encoded) ^ " bytes\n")

val decoded = M.decode encoded
val () = print ("  decoded value       = " ^ toString decoded ^ "\n")
val () = print ("  round-trip matches  = "
                ^ (if toString decoded = toString value then "true" else "false")
                ^ "\n")

val () = print "\nencodeCanonical ignores map key insertion order:\n"
val m1 = M.Map [ (M.Str "b", M.Int (IntInf.fromInt 2))
              , (M.Str "a", M.Int (IntInf.fromInt 1))
              , (M.Str "c", M.Int (IntInf.fromInt 3)) ]
val m2 = M.Map [ (M.Str "c", M.Int (IntInf.fromInt 3))
              , (M.Str "a", M.Int (IntInf.fromInt 1))
              , (M.Str "b", M.Int (IntInf.fromInt 2)) ]
val c1 = M.encodeCanonical m1
val c2 = M.encodeCanonical m2
val () = print ("  canonical(m1) length = "
                ^ Int.toString (String.size c1) ^ " bytes\n")
val () = print ("  canonical(m2) length = "
                ^ Int.toString (String.size c2) ^ " bytes\n")
val () = print ("  canonical bytes equal = "
                ^ (if c1 = c2 then "true" else "false") ^ "\n")
