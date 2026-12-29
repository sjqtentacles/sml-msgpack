(* test.sml — MessagePack (spec v2.0) test suite with exact byte vectors *)
structure Tests =
struct

  (* Build a one-byte string from an int 0-255 *)
  fun b (n : int) : string = String.str (Char.chr n)
  fun bs (ns : int list) : string = String.concat (List.map b ns)

  (* Convert a string to a hex dump for error messages *)
  fun hexDump (s : string) : string =
    String.concat
      (List.map
        (fn c =>
          let val n = Char.ord c
              val hi = n div 16
              val lo = n mod 16
              fun hex d = if d < 10 then Char.chr (d + 48)
                          else Char.chr (d + 87)
          in String.implode [hex hi, hex lo, #" "] end)
        (String.explode s))

  fun fromBytes (ns : int list) : string = bs ns
  fun bytes (s : string) : int list = List.map Char.ord (String.explode s)

  fun checkEncode (name : string) (item : Msgpack.t) (expected : string) =
    let val actual = Msgpack.encode item
    in
      if actual = expected then
        Harness.check name true
      else
        ( print ("  FAIL - " ^ name ^ ": expected " ^ hexDump expected ^
                 " got " ^ hexDump actual ^ "\n")
        ; Harness.check name false )
    end

  fun roundtrip name item =
    let val enc = Msgpack.encode item
        val dec = Msgpack.decode enc
    in
      if Msgpack.encode dec = enc then
        Harness.check name true
      else
        ( print ("  FAIL - " ^ name ^ ": roundtrip mismatch " ^
                 hexDump enc ^ "vs " ^ hexDump (Msgpack.encode dec) ^ "\n")
        ; Harness.check name false )
    end

  fun checkCanonical (name : string) (item : Msgpack.t) (expected : string) =
    let val actual = Msgpack.encodeCanonical item
    in
      if actual = expected then
        Harness.check name true
      else
        ( print ("  FAIL - " ^ name ^ ": expected " ^ hexDump expected ^
                 " got " ^ hexDump actual ^ "\n")
        ; Harness.check name false )
    end

  (* decode (encodeCanonical v) re-encodes canonically to the same bytes.
     (The datatype `t` carries a `real`, so it is not an equality type; we
     compare canonical byte strings, which is the meaningful invariant.) *)
  fun roundtripCanonical name item =
    let val enc = Msgpack.encodeCanonical item
        val dec = Msgpack.decode enc
    in
      if Msgpack.encodeCanonical dec = enc then
        Harness.check name true
      else
        ( print ("  FAIL - " ^ name ^ ": canonical roundtrip mismatch " ^
                 hexDump enc ^ "vs " ^ hexDump (Msgpack.encodeCanonical dec) ^ "\n")
        ; Harness.check name false )
    end

  (* encodeCanonical must equal encode on any map-free value. *)
  fun checkAgreesWithEncode name item =
    let val c = Msgpack.encodeCanonical item
        val e = Msgpack.encode item
    in
      if c = e then Harness.check name true
      else
        ( print ("  FAIL - " ^ name ^ ": canonical " ^ hexDump c ^
                 " <> encode " ^ hexDump e ^ "\n")
        ; Harness.check name false )
    end

  fun run () =
    let
      val () = Harness.reset ()

      (* ---------------------------------------------------------------- *)
      (* Section 1: Nil and Bool                                          *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Nil and Bool"

      val () = checkEncode "Nil"        Msgpack.Nil          (b 0xc0)
      val () = checkEncode "Bool true"  (Msgpack.Bool true)  (b 0xc3)
      val () = checkEncode "Bool false" (Msgpack.Bool false) (b 0xc2)

      (* ---------------------------------------------------------------- *)
      (* Section 2: Integers                                              *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Integers"

      fun ii n = Msgpack.Int (IntInf.fromInt n)

      val () = checkEncode "Int 0"      (ii 0)    (b 0x00)
      val () = checkEncode "Int 127"    (ii 127)  (b 0x7f)
      val () = checkEncode "Int ~1"     (ii ~1)   (b 0xff)
      val () = checkEncode "Int ~32"    (ii ~32)  (b 0xe0)
      val () = checkEncode "Int 128"    (ii 128)  (bs [0xcc, 0x80])
      val () = checkEncode "Int 256"    (ii 256)  (bs [0xcd, 0x01, 0x00])
      val () = checkEncode "Int ~128"   (ii ~128) (bs [0xd0, 0x80])
      val () = checkEncode "Int ~32768" (ii ~32768) (bs [0xd1, 0x80, 0x00])

      (* ---------------------------------------------------------------- *)
      (* Section 3: Str and Bin                                           *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Str and Bin"

      val () = checkEncode "Str empty" (Msgpack.Str "") (b 0xa0)
      val () = checkEncode "Str hello"
                 (Msgpack.Str "hello")
                 (bs [0xa5, 0x68, 0x65, 0x6c, 0x6c, 0x6f])

      (* 32-char string -> str8 (0xd9 0x20 ...) *)
      val str32 = String.implode (List.tabulate (32, fn _ => #"x"))
      val () = checkEncode "Str 32 chars -> str8"
                 (Msgpack.Str str32)
                 (bs [0xd9, 0x20] ^ str32)

      val () = checkEncode "Bin de ad"
                 (Msgpack.Bin (bs [0xde, 0xad]))
                 (bs [0xc4, 0x02, 0xde, 0xad])

      (* ---------------------------------------------------------------- *)
      (* Section 4: Array and Map                                         *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Array and Map"

      val () = checkEncode "Array empty" (Msgpack.Array []) (b 0x90)
      val () = checkEncode "Array [1,2,3]"
                 (Msgpack.Array [ii 1, ii 2, ii 3])
                 (bs [0x93, 0x01, 0x02, 0x03])

      val () = checkEncode "Map empty" (Msgpack.Map []) (b 0x80)
      val () = checkEncode "Map [(a,1)]"
                 (Msgpack.Map [(Msgpack.Str "a", ii 1)])
                 (bs [0x81, 0xa1, 0x61, 0x01])

      (* ---------------------------------------------------------------- *)
      (* Section 5: Float and Ext                                         *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Float and Ext"

      (* Float always encodes as float64 (0xcb) + 8 bytes *)
      val () = Harness.checkInt "Float 3.14 length"
                 (9, String.size (Msgpack.encode (Msgpack.Float 3.14)))
      val () = Harness.checkInt "Float 3.14 tag"
                 (0xcb, Char.ord (String.sub (Msgpack.encode (Msgpack.Float 3.14), 0)))

      val () = checkEncode "Ext(1, 0x02)"
                 (Msgpack.Ext (1, b 0x02))
                 (bs [0xd4, 0x01, 0x02])  (* fixext1 *)

      (* ---------------------------------------------------------------- *)
      (* Section 6: Roundtrip and errors                                  *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Roundtrip and errors"

      val () = roundtrip "RT Nil"        Msgpack.Nil
      val () = roundtrip "RT Bool true"  (Msgpack.Bool true)
      val () = roundtrip "RT Bool false" (Msgpack.Bool false)
      val () = roundtrip "RT Int 0"      (ii 0)
      val () = roundtrip "RT Int 127"    (ii 127)
      val () = roundtrip "RT Int 128"    (ii 128)
      val () = roundtrip "RT Int 256"    (ii 256)
      val () = roundtrip "RT Int ~1"     (ii ~1)
      val () = roundtrip "RT Int ~32"    (ii ~32)
      val () = roundtrip "RT Int ~128"   (ii ~128)
      val () = roundtrip "RT Int ~32768" (ii ~32768)
      val () = roundtrip "RT Int 70000"  (ii 70000)
      val () = roundtrip "RT Int big"    (Msgpack.Int (IntInf.* (IntInf.fromInt 65536, IntInf.fromInt 65536)))
      val () = roundtrip "RT Str empty"  (Msgpack.Str "")
      val () = roundtrip "RT Str hello"  (Msgpack.Str "hello")
      val () = roundtrip "RT Str 32"     (Msgpack.Str str32)
      val () = roundtrip "RT Bin"        (Msgpack.Bin (bs [0xde, 0xad]))
      val () = roundtrip "RT Array"      (Msgpack.Array [ii 1, ii 2, ii 3])
      val () = roundtrip "RT Map"        (Msgpack.Map [(Msgpack.Str "a", ii 1)])
      val () = roundtrip "RT Ext"        (Msgpack.Ext (1, b 0x02))

      (* Float roundtrips: compare decoded real value *)
      fun rtFloat name r =
        let val dec = Msgpack.decode (Msgpack.encode (Msgpack.Float r))
        in case dec of
             Msgpack.Float r' => Harness.check name (Real.== (r, r'))
           | _ => Harness.check name false
        end
      val () = rtFloat "RT Float 3.14" 3.14
      val () = rtFloat "RT Float 0.0"  0.0
      val () = rtFloat "RT Float ~1.0" ~1.0

      (* Error: truncated input raises Fail *)
      val () = Harness.checkRaises "decode truncated str"
                 (fn () => Msgpack.decode (bs [0xa5, 0x68]))
      val () = Harness.checkRaises "decode truncated int"
                 (fn () => Msgpack.decode (bs [0xcd, 0x01]))
      val () = Harness.checkRaises "decode empty"
                 (fn () => Msgpack.decode "")

      (* ---------------------------------------------------------------- *)
      (* Section 6b: Boundaries                                           *)
      (* ---------------------------------------------------------------- *)
      fun failsWith name msg thunk =
        Harness.checkString name
          (msg, (ignore (thunk ()); "no exception")
                handle Fail s => s | e => exnName e)

      val () = Harness.section "Subnormal and signed-zero floats"
      (* f64 bytes -> real -> the same bytes *)
      fun f64 name ns =
        let val s = bs (0xcb :: ns)
        in Harness.checkString name
             (hexDump s, hexDump (Msgpack.encode (Msgpack.decode s))) end
      val () = checkEncode "smallest subnormal" (Msgpack.Float 4.9E~324)
                 (bs [0xcb, 0, 0, 0, 0, 0, 0, 0, 1])
      val () = checkEncode "smallest normal"
                 (Msgpack.Float 2.2250738585072014E~308)
                 (bs [0xcb, 0, 0x10, 0, 0, 0, 0, 0, 0])
      val () = f64 "smallest subnormal bytes"  [0, 0, 0, 0, 0, 0, 0, 1]
      val () = f64 "negative subnormal bytes"  [0x80, 0, 0, 0, 0, 0, 0, 3]
      val () = f64 "middle subnormal bytes"    [0, 0x05, 0x12, 0x34, 0x56, 0x78, 0x9a, 0xbc]
      val () = f64 "largest subnormal bytes"
                 [0, 0x0f, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]
      val () = f64 "largest negative subnormal bytes"
                 [0x80, 0x0f, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]
      val () = f64 "smallest normal bytes"     [0, 0x10, 0, 0, 0, 0, 0, 0]
      val () = f64 "largest finite bytes"
                 [0x7f, 0xef, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]
      val () = f64 "negative zero bytes"       [0x80, 0, 0, 0, 0, 0, 0, 0]
      val () = f64 "positive zero bytes"       [0, 0, 0, 0, 0, 0, 0, 0]

      val () = Harness.section "Integer range"
      fun pow2 k = IntInf.pow (IntInf.fromInt 2, k)
      val oneI = IntInf.fromInt 1
      val () = checkEncode "2^64 - 1" (Msgpack.Int (pow2 64 - oneI))
                 (bs [0xcf, 255, 255, 255, 255, 255, 255, 255, 255])
      val () = checkEncode "~2^63" (Msgpack.Int (~ (pow2 63)))
                 (bs [0xd3, 0x80, 0, 0, 0, 0, 0, 0, 0])
      val () = failsWith "2^64" "msgpack: integer out of range"
                 (fn () => Msgpack.encode (Msgpack.Int (pow2 64)))
      val () = failsWith "~2^63 - 1" "msgpack: integer out of range"
                 (fn () => Msgpack.encode (Msgpack.Int (~ (pow2 63) - oneI)))
      val () = failsWith "canonical 2^64" "msgpack: integer out of range"
                 (fn () => Msgpack.encodeCanonical
                             (Msgpack.Array [Msgpack.Int (pow2 64)]))

      val () = Harness.section "Ext type is signed"
      fun extType s = case Msgpack.decode s of
                          Msgpack.Ext (t, _) => t
                        | _ => 9999
      val () = checkEncode "Ext ~1"   (Msgpack.Ext (~1, "x"))   (bs [0xd4, 0xff, 0x78])
      val () = checkEncode "Ext ~128" (Msgpack.Ext (~128, "x")) (bs [0xd4, 0x80, 0x78])
      val () = checkEncode "Ext 127"  (Msgpack.Ext (127, "x"))  (bs [0xd4, 0x7f, 0x78])
      val () = Harness.checkInt "fixext type ff" (~1, extType (bs [0xd4, 0xff, 0x78]))
      val () = Harness.checkInt "fixext type 80" (~128, extType (bs [0xd4, 0x80, 0x78]))
      val () = Harness.checkInt "fixext type 7f" (127, extType (bs [0xd4, 0x7f, 0x78]))
      val () = Harness.checkInt "ext8 type ff"
                 (~1, extType (bs [0xc7, 0x03, 0xff, 1, 2, 3]))
      val () = List.app
        (fn t => failsWith ("Ext " ^ Int.toString t ^ " rejected")
                   "msgpack: ext type out of range"
                   (fn () => Msgpack.encode (Msgpack.Ext (t, "x"))))
        [256, ~129]
      (* the unsigned spelling of a negative type gives the same bytes *)
      val () = checkEncode "Ext 128 is Ext ~128" (Msgpack.Ext (128, "x"))
                 (bs [0xd4, 0x80, 0x78])
      val () = checkEncode "Ext 255 is Ext ~1" (Msgpack.Ext (255, "abc"))
                 (bs [0xc7, 0x03, 0xff, 0x61, 0x62, 0x63])
      val () = Harness.checkInt "Ext 200 decodes as ~56"
                 (~56, extType (Msgpack.encode (Msgpack.Ext (200, "x"))))
      val () = Harness.checkBool "canonical Ext 255 = Ext ~1"
                 (true, Msgpack.encodeCanonical (Msgpack.Ext (255, "x"))
                        = Msgpack.encodeCanonical (Msgpack.Ext (~1, "x")))

      val () = Harness.section "Huge 32-bit lengths"
      val () = List.app
        (fn (name, tag) =>
           List.app
             (fn (n, ns) =>
                failsWith (name ^ " of length " ^ n) "msgpack: truncated input"
                  (fn () => Msgpack.decode (bs (tag :: ns @ [1, 1, 1]))))
             [ ("4", [0, 0, 0, 4]), ("2^31-1", [127, 255, 255, 255])
             , ("2^31", [128, 0, 0, 0]), ("2^32-1", [255, 255, 255, 255]) ])
        [("bin32", 0xc6), ("ext32", 0xc9), ("str32", 0xdb),
         ("array32", 0xdd), ("map32", 0xdf)]
      val () = Harness.checkString "bin32 filling the input"
                 ("c4 03 01 01 01 ",
                  hexDump (Msgpack.encode
                             (Msgpack.decode (bs [0xc6, 0, 0, 0, 3, 1, 1, 1]))))
      val () = Harness.checkString "array32 filling the input"
                 ("93 01 01 01 ",
                  hexDump (Msgpack.encode
                             (Msgpack.decode (bs [0xdd, 0, 0, 0, 3, 1, 1, 1]))))

      val () = Harness.section "Trailing bytes and decodePrefix"
      val () = failsWith "decode with a trailing byte"
                 "msgpack: trailing bytes after the value"
                 (fn () => Msgpack.decode (bs [1, 2]))
      fun prefix (s, i) =
        let val (v, next) = Msgpack.decodePrefix (s, i)
        in hexDump (Msgpack.encode v) ^ "@" ^ Int.toString next end
      val stream = bs [0x01, 0x92, 0x02, 0x03, 0xc0]
      val () = Harness.checkString "first value"  ("01 @1", prefix (stream, 0))
      val () = Harness.checkString "second value" ("92 02 03 @4", prefix (stream, 1))
      val () = Harness.checkString "last value"   ("c0 @5", prefix (stream, 4))
      val () = failsWith "at the end" "msgpack: unexpected end of input"
                 (fn () => prefix (stream, 5))
      val () = failsWith "past the end" "msgpack: start offset out of range"
                 (fn () => prefix (stream, 6))
      val () = failsWith "negative offset" "msgpack: start offset out of range"
                 (fn () => prefix (stream, ~1))

      val () = Harness.section "Unknown format byte"
      val () = failsWith "0xc1" "msgpack: unknown format byte 0xc1"
                 (fn () => Msgpack.decode (b 0xc1))

      (* ---------------------------------------------------------------- *)
      (* Section 7: Canonical encoding                                    *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Canonical encoding"

      (* fixmap {1:2, 3:4} -> 82 01 02 03 04 *)
      val () = checkCanonical "Canonical fixmap {1:2,3:4}"
                 (Msgpack.Map [(ii 1, ii 2), (ii 3, ii 4)])
                 (bs [0x82, 0x01, 0x02, 0x03, 0x04])

      (* Determinism: integer keys 5,1,3,2 supplied scrambled, with values
         50,10,30,20; canonical output sorts keys ascending (1,2,3,5):
           84 01 0a 02 14 03 1e 05 32 *)
      val () = checkCanonical "Canonical scrambled int keys -> sorted"
                 (Msgpack.Map [ (ii 5, ii 50), (ii 1, ii 10)
                              , (ii 3, ii 30), (ii 2, ii 20) ])
                 (bs [0x84, 0x01, 0x0a, 0x02, 0x14, 0x03, 0x1e, 0x05, 0x32])

      (* String keys "b","a" scrambled -> "a" emitted before "b":
           82 a1 61 01 a1 62 02 *)
      val () = checkCanonical "Canonical scrambled str keys -> sorted"
                 (Msgpack.Map [ (Msgpack.Str "b", ii 2)
                              , (Msgpack.Str "a", ii 1) ])
                 (bs [0x82, 0xa1, 0x61, 0x01, 0xa1, 0x62, 0x02])

      (* Recursion into nested maps: outer keys "z","a" and an inner map with
         keys 2,1 (all scrambled) both come out sorted. Outer "a" < "z";
         inner 1 < 2. *)
      val nestedScrambled =
        Msgpack.Map [ (Msgpack.Str "z", Msgpack.Map [(ii 2, ii 20), (ii 1, ii 10)])
                    , (Msgpack.Str "a", ii 1) ]
      val () = checkCanonical "Canonical nested map sorted recursively"
                 nestedScrambled
                 (bs [ 0x82
                     , 0xa1, 0x61, 0x01                       (* "a": 1 *)
                     , 0xa1, 0x7a                             (* "z": *)
                     , 0x82, 0x01, 0x0a, 0x02, 0x14 ])        (*   {1:10,2:20} *)

      (* encodeCanonical agrees with encode on map-free values *)
      val () = checkAgreesWithEncode "Canonical = encode: Nil" Msgpack.Nil
      val () = checkAgreesWithEncode "Canonical = encode: Int 256" (ii 256)
      val () = checkAgreesWithEncode "Canonical = encode: Str hello"
                 (Msgpack.Str "hello")
      val () = checkAgreesWithEncode "Canonical = encode: Array"
                 (Msgpack.Array [ii 1, ii 2, ii 3])
      val () = checkAgreesWithEncode "Canonical = encode: Bin"
                 (Msgpack.Bin (bs [0xde, 0xad]))

      (* decode (encodeCanonical v) re-encodes canonically to the same bytes *)
      val () = roundtripCanonical "Canonical RT Int" (ii 70000)
      val () = roundtripCanonical "Canonical RT Str" (Msgpack.Str "hello")
      val () = roundtripCanonical "Canonical RT Array"
                 (Msgpack.Array [ii 1, ii 2, ii 3])
      val () = roundtripCanonical "Canonical RT scrambled map"
                 (Msgpack.Map [ (ii 5, ii 50), (ii 1, ii 10)
                              , (ii 3, ii 30), (ii 2, ii 20) ])
      val () = roundtripCanonical "Canonical RT nested map" nestedScrambled

      (* ---------------------------------------------------------------- *)
      (* Section 8: Properties (sml-check)                                *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Properties (sml-check)"

      (* decode(encode v) is the central law for this codec. Msgpack.t
         carries a `real` field so it is not an equality type; we compare
         via re-encoding to bytes, exactly as the hand-written `roundtrip`
         helper above does. A small recursive generator (depth capped at 2)
         builds nested arrays/maps over nil/bool/int/str/bin/float/ext
         leaves. *)

      val genByteStr : string Check.gen =
        Check.map (String.implode o List.map Char.chr)
          (Check.resize 16 (Check.listOf (Check.choose (0, 255))))

      (* Signed IntInf magnitudes, both signs, built from products of two
         bounded ints so values reach well past 32 bits (up to ~1e18, safely
         under the int64 range this codec supports) without ever overflowing
         MLton's 32-bit default `int` during generation. *)
      val genBigInt : IntInf.int Check.gen =
        Check.map2 (fn a => fn b => IntInf.fromInt a * IntInf.fromInt b)
          (Check.choose (~1000000000, 1000000000)) (Check.choose (~1000000000, 1000000000))

      fun genLeaf () : Msgpack.t Check.gen =
        Check.oneof
          [ Check.pure Msgpack.Nil
          , Check.map Msgpack.Bool Check.bool
          , Check.map Msgpack.Int genBigInt
          , Check.map Msgpack.Str genByteStr
          , Check.map Msgpack.Bin genByteStr
          , Check.map Msgpack.Float (Check.realRange (~1000.0, 1000.0))
          , Check.map2 (fn t => fn d => Msgpack.Ext (t, d))
              (Check.choose (~128, 127)) genByteStr
          ]

      fun genValue (depth : int) : Msgpack.t Check.gen =
        if depth <= 0 then genLeaf ()
        else
          Check.oneof
            [ genLeaf ()
            , Check.map Msgpack.Array (Check.resize 3 (Check.listOf (genValue (depth - 1))))
            , Check.map Msgpack.Map
                (Check.resize 3
                   (Check.listOf (Check.tuple2 (genLeaf (), genValue (depth - 1)))))
            ]

      val genMsgpackValue : Msgpack.t Check.gen = genValue 2

      fun showValue (v : Msgpack.t) : string = hexDump (Msgpack.encode v)

      val () =
        Harness.check "prop: decode(encode v) round-trips (small nested values)"
          (case Check.quickCheck
                  (Check.forAll genMsgpackValue showValue
                     (fn v => Msgpack.encode (Msgpack.decode (Msgpack.encode v)) = Msgpack.encode v)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      val () =
        Harness.check "prop: decode(encodeCanonical v) re-encodes canonically to the same bytes"
          (case Check.quickCheck
                  (Check.forAll genMsgpackValue showValue
                     (fn v =>
                        Msgpack.encodeCanonical (Msgpack.decode (Msgpack.encodeCanonical v))
                          = Msgpack.encodeCanonical v)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      val () =
        Harness.check "prop: encode is deterministic"
          (case Check.quickCheck
                  (Check.forAll genMsgpackValue showValue
                     (fn v => Msgpack.encode v = Msgpack.encode v)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* encodeCanonical only ever reorders map entries; it never changes
         the total byte count. *)
      val () =
        Harness.check "prop: encodeCanonical has the same length as encode"
          (case Check.quickCheck
                  (Check.forAll genMsgpackValue showValue
                     (fn v => String.size (Msgpack.encodeCanonical v) = String.size (Msgpack.encode v))) of
               Check.Passed _ => true
             | Check.Failed _ => false)

    in
      Harness.run ()
    end

end
