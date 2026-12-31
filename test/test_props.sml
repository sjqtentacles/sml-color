(* test_props.sml -- properties checked over a deterministic grid: 17 steps
   per channel (k/16, all exactly representable), 4913 colors *)

structure PropTests =
struct
  structure C = Color
  open Support

  val steps = 17
  fun level k = Real.fromInt k / 16.0

  (* true when p holds at every grid color *)
  fun allGrid (p : C.rgb -> bool) =
    let
      fun go i =
        i >= steps * steps * steps
        orelse (p (rgb (level (i mod steps), level ((i div steps) mod steps),
                        level (i div (steps * steps))))
                andalso go (i + 1))
    in
      go 0
    end

  (* a coarser 5-step grid for properties over pairs: 125 * 125 pairs *)
  val coarse =
    List.tabulate (125, fn i => rgb (Real.fromInt (i mod 5) / 4.0,
                                     Real.fromInt ((i div 5) mod 5) / 4.0,
                                     Real.fromInt (i div 25) / 4.0))
  fun allPairs p = List.all (fn a => List.all (fn b => p (a, b)) coarse) coarse

  fun hueOk (h : real) = h >= 0.0 andalso h < 360.0
  fun sameRgba (a : C.rgba, b : C.rgba) =
    Real.== (#r a, #r b) andalso Real.== (#g a, #g b)
    andalso Real.== (#b a, #b b) andalso Real.== (#a a, #a b)
  fun allInts n p = let fun go i = i >= n orelse (p i andalso go (i + 1)) in go 0 end

  fun run () =
    let
      val _ = Harness.section "grid: round-trips"
      val () = Harness.check "HSV round-trip to 1E~12"
                 (allGrid (fn c => C.approxRgb 1E~12 (c, C.hsvToRgb (C.rgbToHsv c))))
      val () = Harness.check "HSL round-trip to 1E~12"
                 (allGrid (fn c => C.approxRgb 1E~12 (c, C.hslToRgb (C.rgbToHsl c))))
      val () = Harness.check "HWB round-trip to 1E~12"
                 (allGrid (fn c => C.approxRgb 1E~12 (c, C.hwbToRgb (C.rgbToHwb c))))
      val () = Harness.check "CMYK round-trip to 1E~12"
                 (allGrid (fn c => C.approxRgb 1E~12 (c, C.cmykToRgb (C.rgbToCmyk c))))
      val () = Harness.check "Lab round-trip to 1E~4"
                 (allGrid (fn c => C.approxRgb 1E~4 (c, C.fromLab (C.toLab c))))
      val () = Harness.check "LCh round-trip to 1E~4"
                 (allGrid (fn c => C.approxRgb 1E~4 (c, C.fromLch (C.toLch c))))
      val () = Harness.check "Oklab round-trip to 1E~5"
                 (allGrid (fn c => C.approxRgb 1E~5 (c, C.fromOklab (C.toOklab c))))
      val () = Harness.check "Oklch round-trip to 1E~5"
                 (allGrid (fn c => C.approxRgb 1E~5 (c, C.fromOklch (C.toOklch c))))
      val () = Harness.check "linear round-trip to 1E~12"
                 (allGrid (fn c => C.approxRgb 1E~12 (c, C.rgbToSrgb (C.rgbToLinear c))))

      val _ = Harness.section "grid: ranges"
      val () = Harness.check "HSV hue in [0, 360), s and v in [0, 1]"
                 (allGrid (fn c => let val {h, s, v} = C.rgbToHsv c
                                   in hueOk h andalso s >= 0.0 andalso s <= 1.0
                                      andalso v >= 0.0 andalso v <= 1.0 end))
      val () = Harness.check "HSL hue in [0, 360), s and l in [0, 1]"
                 (allGrid (fn c => let val {h, s, l} = C.rgbToHsl c
                                   in hueOk h andalso s >= 0.0 andalso s <= 1.0
                                      andalso l >= 0.0 andalso l <= 1.0 end))
      val () = Harness.check "LCh hue in [0, 360), chroma >= 0"
                 (allGrid (fn c => let val {h, c = ch, ...} = C.toLch c in hueOk h andalso ch >= 0.0 end))
      val () = Harness.check "Oklch hue in [0, 360), chroma >= 0"
                 (allGrid (fn c => let val {h, c = ch, ...} = C.toOklch c in hueOk h andalso ch >= 0.0 end))
      val () = Harness.check "HSV, HSL and HWB agree on the hue"
                 (allGrid (fn c => Real.== (#h (C.rgbToHsv c), #h (C.rgbToHsl c))
                                   andalso Real.== (#h (C.rgbToHsv c), #h (C.rgbToHwb c))))
      val () = Harness.check "Lab L* within [0, 100.001]"
                 (allGrid (fn c => let val l = #l (C.toLab c) in l >= 0.0 andalso l <= 100.001 end))
      val () = Harness.check "relative luminance within [0, 1]"
                 (allGrid (fn c => let val y = C.relativeLuminance c in y >= 0.0 andalso y <= 1.0 + 1E~12 end))
      val () = Harness.check "every grid color is in gamut and gamutMap leaves it alone"
                 (allGrid (fn c => C.inGamut c andalso C.approxRgb 1E~4 (c, C.gamutMap (C.toLch c))))

      val _ = Harness.section "transfer functions: monotone and inverse"
      val n = 1024
      fun u i = Real.fromInt i / Real.fromInt n
      val () = Harness.check "srgbToLinear strictly increasing on [0, 1]"
                 (allInts n (fn i => C.srgbToLinear (u i) < C.srgbToLinear (u (i + 1))))
      val () = Harness.check "linearToSrgb strictly increasing on [0, 1]"
                 (allInts n (fn i => C.linearToSrgb (u i) < C.linearToSrgb (u (i + 1))))
      val () = Harness.check "linearToSrgb o srgbToLinear = id to 1E~12"
                 (allInts (n + 1) (fn i => Real.abs (C.linearToSrgb (C.srgbToLinear (u i)) - u i) <= 1E~12))
      val () = Harness.check "srgbToLinear o linearToSrgb = id to 1E~12"
                 (allInts (n + 1) (fn i => Real.abs (C.srgbToLinear (C.linearToSrgb (u i)) - u i) <= 1E~12))
      val () = Harness.check "both stay within [0, 1] on [0, 1]"
                 (allInts (n + 1) (fn i => C.srgbToLinear (u i) >= 0.0 andalso C.srgbToLinear (u i) <= 1.0
                                           andalso C.linearToSrgb (u i) >= 0.0 andalso C.linearToSrgb (u i) <= 1.0))
      val () = Harness.check "srgbToLinear lies below the identity inside (0, 1)"
                 (allInts (n - 1) (fn i => C.srgbToLinear (u (i + 1)) < u (i + 1)))

      val _ = Harness.section "all 256 byte values per channel"
      fun word (shift, i) = Word32.<< (Word32.fromInt i, shift)
      val shifts : Word.word list = [0w24, 0w16, 0w8, 0w0]
      val () = Harness.check "pack (unpack w) = w"
                 (List.all (fn s => allInts 256 (fn i => C.pack (C.unpack (word (s, i))) = word (s, i))) shifts)
      val () = Harness.check "pack (unpack w) = w with all four channels set"
                 (allInts 256 (fn i => let val w = Word32.fromInt i * 0wx01010101 in C.pack (C.unpack w) = w end))
      val () = Harness.check "fromHex (toHex c) = c, bit for bit"
                 (List.all
                    (fn s => allInts 256
                       (fn i => let val c = C.unpack (word (s, i))
                                in case C.fromHex (C.toHex c) of
                                       SOME c' => sameRgba (c, c')
                                     | NONE => false
                                end))
                    shifts)
      val () = Harness.check "the three other word layouts round-trip too"
                 (List.all
                    (fn s => allInts 256
                       (fn i => let val w = word (s, i)
                                in C.packArgb (C.unpackArgb w) = w andalso C.packAbgr (C.unpackAbgr w) = w
                                   andalso C.packBgra (C.unpackBgra w) = w
                                end))
                    shifts)
      val () = Harness.check "toHexRgb agrees with toHex on the first seven characters"
                 (allInts 256
                    (fn i => let val c = C.unpack (Word32.fromInt i * 0wx01020301)
                             in C.toHexRgb (C.rgbaToRgb c) = String.substring (C.toHex c, 0, 7) end))

      val _ = Harness.section "color differences over 125 x 125 pairs"
      val () = Harness.check "deltaE2000 is symmetric"
                 (allPairs (fn (a, b) =>
                    Real.abs (C.deltaE2000 (C.toLab a, C.toLab b) - C.deltaE2000 (C.toLab b, C.toLab a)) <= 1E~9))
      val () = Harness.check "deltaE2000 is zero on equal inputs"
                 (List.all (fn a => Real.abs (C.deltaE2000 (C.toLab a, C.toLab a)) <= 1E~9) coarse)
      val () = Harness.check "deltaE2000 is positive on distinct grid colors"
                 (allPairs (fn (a, b) => C.approxRgb 0.0 (a, b) orelse C.deltaE2000 (C.toLab a, C.toLab b) > 0.1))
      val () = Harness.check "deltaE76 and deltaEOK are symmetric and non-negative"
                 (allPairs (fn (a, b) =>
                    Real.== (C.deltaE (a, b), C.deltaE (b, a)) andalso C.deltaE (a, b) >= 0.0
                    andalso Real.== (C.deltaEOK (C.toOklab a, C.toOklab b), C.deltaEOK (C.toOklab b, C.toOklab a))))
      val () = Harness.check "contrastRatio is symmetric and within [1, 21]"
                 (allPairs (fn (a, b) =>
                    let val k = C.contrastRatio (a, b)
                    in Real.== (k, C.contrastRatio (b, a)) andalso k >= 1.0 andalso k <= 21.0 + 1E~9 end))

      val _ = Harness.section "mix endpoints over 125 x 125 pairs"
      fun opaque c = C.rgbToRgba 1.0 c
      val () = Harness.check "mix at t = 0 returns the first color exactly"
                 (allPairs (fn (a, b) => sameRgba (opaque a, C.mix (opaque a, opaque b, 0.0))))
      val () = Harness.check "mix at t = 1 returns the second color exactly"
                 (allPairs (fn (a, b) => sameRgba (opaque b, C.mix (opaque a, opaque b, 1.0))))
      val () = Harness.check "mix at t = 0.5 is the average exactly"
                 (allPairs (fn (a, b) =>
                    sameRgba ({ r = (#r a + #r b) / 2.0, g = (#g a + #g b) / 2.0,
                                b = (#b a + #b b) / 2.0, a = 1.0 },
                              C.mix (opaque a, opaque b, 0.5))))
      val () = Harness.check "over with an opaque backdrop and alpha 0.5 is that same average"
                 (allPairs (fn (a, b) =>
                    C.approx 1E~12 (C.mix (opaque a, opaque b, 0.5),
                                    C.over (C.rgbToRgba 0.5 b, opaque a))))
      val () = Harness.check "blend Normal = composite SourceOver = over"
                 (allPairs (fn (a, b) =>
                    let val s = C.rgbToRgba 0.25 a and d = C.rgbToRgba 0.75 b
                    in C.approx 1E~12 (C.over (s, d), C.blend C.Normal (s, d))
                       andalso C.approx 1E~12 (C.over (s, d), C.composite C.SourceOver (s, d)) end))
      val () = Harness.check "every blend mode of in-range colors stays in range"
                 (List.all
                    (fn m => allPairs (fn (a, b) =>
                       let val {r, g, b, a = al} = C.blend m (C.rgbToRgba 0.5 a, C.rgbToRgba 0.75 b)
                           fun ok x = x >= ~1E~12 andalso x <= 1.0 + 1E~12
                       in ok r andalso ok g andalso ok b andalso ok al end))
                    [C.Normal, C.Multiply, C.Screen, C.Overlay, C.Darken, C.Lighten, C.ColorDodge,
                     C.ColorBurn, C.HardLight, C.SoftLight, C.Difference, C.Exclusion, C.Hue,
                     C.Saturation, C.Color, C.Luminosity])
    in
      ()
    end
end
