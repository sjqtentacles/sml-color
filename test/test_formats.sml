(* test_formats.sml -- ARGB / ABGR / BGRA words, bytes, ints, RGB565 and
   short hex *)

structure FormatTests =
struct
  structure C = Color
  open Support

  val red = rgba (1.0, 0.0, 0.0, 1.0)
  (* r = 0x12, g = 0x34, b = 0x56, a = 0x78 *)
  val c = C.unpack 0wx12345678
  val words : Word32.word list =
    [0wx00000000, 0wxFFFFFFFF, 0wx12345678, 0wxDEADBEEF, 0wx80402010, 0wx000000FF, 0wxFF000000]

  fun run () =
    let
      val _ = Harness.section "packArgb / packAbgr / packBgra"
      val () = Harness.check "ARGB of opaque red = 0xFFFF0000" (C.packArgb red = 0wxFFFF0000)
      val () = Harness.check "ABGR of opaque red = 0xFF0000FF" (C.packAbgr red = 0wxFF0000FF)
      val () = Harness.check "BGRA of opaque red = 0x0000FFFF" (C.packBgra red = 0wx0000FFFF)
      val () = Harness.check "RGBA 0x12345678 as ARGB = 0x78123456" (C.packArgb c = 0wx78123456)
      val () = Harness.check "RGBA 0x12345678 as ABGR = 0x78563412" (C.packAbgr c = 0wx78563412)
      val () = Harness.check "RGBA 0x12345678 as BGRA = 0x56341278" (C.packBgra c = 0wx56341278)
      val () = checkRgba "unpackArgb 0x78123456" (c, C.unpackArgb 0wx78123456)
      val () = checkRgba "unpackAbgr 0x78563412" (c, C.unpackAbgr 0wx78563412)
      val () = checkRgba "unpackBgra 0x56341278" (c, C.unpackBgra 0wx56341278)
      val () = checkRgba "unpackArgb 0xFFFF0000 = red" (red, C.unpackArgb 0wxFFFF0000)
      val () = List.app
        (fn w => Harness.check "packArgb (unpackArgb w) = w" (C.packArgb (C.unpackArgb w) = w)) words
      val () = List.app
        (fn w => Harness.check "packAbgr (unpackAbgr w) = w" (C.packAbgr (C.unpackAbgr w) = w)) words
      val () = List.app
        (fn w => Harness.check "packBgra (unpackBgra w) = w" (C.packBgra (C.unpackBgra w) = w)) words
      val nan = Real.posInf - Real.posInf
      val () = Harness.check "clamping and NaN as in pack"
                 (C.packArgb (rgba (2.0, ~1.0, nan, 7.0)) = 0wxFFFF0000
                  andalso C.packAbgr (rgba (2.0, ~1.0, nan, 7.0)) = 0wxFF0000FF
                  andalso C.packBgra (rgba (2.0, ~1.0, nan, 7.0)) = 0wx0000FFFF)
      val () = Harness.check "ties go to even, as in pack"
                 (C.packArgb (rgba (0.3, 0.7, 0.5, 1.0)) = 0wxFF4CB280)

      val _ = Harness.section "toBytes / fromBytes"
      val (br, bg, bb, ba) = C.toBytes c
      val () = Harness.check "toBytes is (r, g, b, a)"
                 (br = 0wx12 andalso bg = 0wx34 andalso bb = 0wx56 andalso ba = 0wx78)
      val () = checkRgba "fromBytes" (c, C.fromBytes (0wx12, 0wx34, 0wx56, 0wx78))
      val () = checkRgba "fromBytes 255 = 1.0, 0 = 0.0"
                 (rgba (1.0, 0.0, 1.0, 0.0), C.fromBytes (0wxFF, 0wx00, 0wxFF, 0wx00))
      val () = Harness.check "toBytes clamps"
                 (C.toBytes (rgba (2.0, ~1.0, nan, 0.5)) = (0wxFF, 0wx00, 0wx00, 0wx80))
      val () = Harness.check "toBytes (fromBytes b) = b for every byte value"
                 (List.all
                    (fn i =>
                       let val w = Word8.fromInt i
                           val q = (w, Word8.fromInt (255 - i), w, Word8.fromInt (255 - i))
                       in C.toBytes (C.fromBytes q) = q end)
                    (List.tabulate (256, fn i => i)))

      val _ = Harness.section "toInts / fromInts"
      val () = Harness.check "toInts" (C.toInts c = (0x12, 0x34, 0x56, 0x78))
      val () = Harness.check "toInts red" (C.toInts red = (255, 0, 0, 255))
      val () = checkRgba "fromInts" (c, C.fromInts (0x12, 0x34, 0x56, 0x78))
      val () = checkRgba "fromInts clamps to 0-255"
                 (rgba (0.0, 1.0, 128.0 / 255.0, 1.0), C.fromInts (~5, 300, 128, 255))
      val () = checkRgba "fromInts at the int extremes"
                 (rgba (0.0, 1.0, 0.0, 1.0),
                  C.fromInts (valOf Int.minInt handle Option => ~1000000,
                              valOf Int.maxInt handle Option => 1000000, 0, 255))
      val () = Harness.check "toInts clamps and rounds half to even"
                 (C.toInts (rgba (2.0, ~1.0, 0.3, 0.7)) = (255, 0, 76, 178))
      val () = Harness.check "toInts NaN = 0" (C.toInts (rgba (nan, nan, nan, nan)) = (0, 0, 0, 0))
      val () = Harness.check "toInts (fromInts i) = i for every byte value"
                 (List.all
                    (fn i => C.toInts (C.fromInts (i, 255 - i, i, 255 - i)) = (i, 255 - i, i, 255 - i))
                    (List.tabulate (256, fn i => i)))

      val _ = Harness.section "RGB565"
      val () = Harness.check "white = 0xFFFF" (C.packRgb565 (rgb (1.0, 1.0, 1.0)) = 0wxFFFF)
      val () = Harness.check "black = 0x0000" (C.packRgb565 (rgb (0.0, 0.0, 0.0)) = 0wx0000)
      val () = Harness.check "red = 0xF800" (C.packRgb565 (rgb (1.0, 0.0, 0.0)) = 0wxF800)
      val () = Harness.check "green = 0x07E0" (C.packRgb565 (rgb (0.0, 1.0, 0.0)) = 0wx07E0)
      val () = Harness.check "blue = 0x001F" (C.packRgb565 (rgb (0.0, 0.0, 1.0)) = 0wx001F)
      val () = Harness.check "clamps" (C.packRgb565 (rgb (2.0, ~1.0, nan)) = 0wxF800)
      val () = checkRgb "unpack 0xFFFF is exactly white (bit replication)"
                 (rgb (1.0, 1.0, 1.0), C.unpackRgb565 0wxFFFF)
      val () = Harness.check "and bit for bit so"
                 (let val {r, g, b} = C.unpackRgb565 0wxFFFF
                  in Real.== (r, 1.0) andalso Real.== (g, 1.0) andalso Real.== (b, 1.0) end)
      val () = checkRgb "unpack 0x0000 is black" (rgb (0.0, 0.0, 0.0), C.unpackRgb565 0wx0000)
      (* r5 = 16 -> 10000100b = 132, g6 = 32 -> 10000010b = 130, b5 = 1 -> 00001000b = 8 *)
      val () = checkRgb "replication of 16 / 32 / 1"
                 (rgb (132.0 / 255.0, 130.0 / 255.0, 8.0 / 255.0), C.unpackRgb565 0wx8401)
      val () = checkRgb "the high 16 bits are ignored" (C.unpackRgb565 0wx8401, C.unpackRgb565 0wxABCD8401)
      fun allWords (w : Word32.word) =
        w > 0wxFFFF orelse (C.packRgb565 (C.unpackRgb565 w) = w andalso allWords (w + 0w1))
      val () = Harness.check "packRgb565 (unpackRgb565 w) = w for all 65536 words" (allWords 0w0)

      val _ = Harness.section "toHexShort"
      fun short (name, expected, w) = Harness.checkString name (expected, C.toHexShort (C.unpack w))
      val () = List.app short
        [ ("opaque red", "#f00", 0wxFF0000FF), ("red, alpha 0x88", "#f008", 0wxFF000088)
        , ("#123456 has no short form", "#123456", 0wx123456FF)
        , ("#12345678 has no short form", "#12345678", 0wx12345678)
        , ("short color but alpha 0x80: long form", "#ffffff80", 0wxFFFFFF80)
        , ("long color with short alpha: long form", "#12345688", 0wx12345688)
        , ("#11223344", "#1234", 0wx11223344), ("transparent black", "#0000", 0wx00000000)
        , ("white", "#fff", 0wxFFFFFFFF), ("black", "#000", 0wx000000FF)
        , ("#aabbcc", "#abc", 0wxAABBCCFF), ("#aabbcd", "#aabbcd", 0wxAABBCDFF) ]
      val () = Harness.checkString "clamps" ("#f00", C.toHexShort (rgba (2.0, ~1.0, nan, 7.0)))
      val () = Harness.check "fromHex (toHexShort c) = c for every named color"
                 (Vector.all
                    (fn (_, col) => case C.fromHex (C.toHexShort col) of
                                        SOME col' => C.pack col = C.pack col'
                                      | NONE => false)
                    C.namedColors)
      val () = Harness.check "fromHex (toHexShort c) = c over a spread of words"
                 (List.all
                    (fn i =>
                       let val w = Word32.fromInt i * 0wx01010101 + Word32.fromInt (i mod 7) * 0wx00110011
                       in case C.fromHex (C.toHexShort (C.unpack w)) of
                              SOME col => C.pack col = w
                            | NONE => false
                       end)
                    (List.tabulate (256, fn i => i)))
      val () = Harness.check "never longer than toHex"
                 (List.all (fn w => String.size (C.toHexShort (C.unpack w)) <= String.size (C.toHex (C.unpack w)))
                    words)
    in
      ()
    end
end
