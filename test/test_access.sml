(* test_access.sml -- WCAG contrast and the manipulation helpers *)

structure AccessTests =
struct
  structure C = Color
  open Support

  val white = rgb (1.0, 1.0, 1.0)
  val black = rgb (0.0, 0.0, 0.0)
  val red   = rgb (1.0, 0.0, 0.0)
  val green = rgb (0.0, 1.0, 0.0)
  val blue  = rgb (0.0, 0.0, 1.0)
  fun gray8 n = let val v = Real.fromInt n / 255.0 in rgb (v, v, v) end
  fun sameRgb (a : C.rgb, b : C.rgb) =
    Real.== (#r a, #r b) andalso Real.== (#g a, #g b) andalso Real.== (#b a, #b b)

  fun run () =
    let
      val _ = Harness.section "relativeLuminance (WCAG 2.x)"
      val () = checkClose "black = 0" (0.0, C.relativeLuminance black)
      val () = checkClose "white = 1" (1.0, C.relativeLuminance white)
      val () = checkClose "red = 0.2126" (0.2126, C.relativeLuminance red)
      val () = checkClose "green = 0.7152" (0.7152, C.relativeLuminance green)
      val () = checkClose "blue = 0.0722" (0.0722, C.relativeLuminance blue)
      val () = Harness.check "sRGB 0.5 gray ~ 0.2140"
                 (Real.abs (C.relativeLuminance (rgb (0.5, 0.5, 0.5)) - 0.2140) < 1E~4)
      val () = checkClose "linear segment: 0.03 / 12.92" (0.03 / 12.92, C.relativeLuminance (rgb (0.03, 0.03, 0.03)))
      val () = checkClose "channels above 1 are clamped" (1.0, C.relativeLuminance (rgb (2.0, 3.0, 4.0)))
      val () = checkClose "channels below 0 are clamped" (0.0, C.relativeLuminance (rgb (~2.0, ~3.0, ~4.0)))

      val _ = Harness.section "contrastRatio"
      val () = checkClose "black on white = 21" (21.0, C.contrastRatio (black, white))
      val () = checkClose "white on black = 21 (symmetric)" (21.0, C.contrastRatio (white, black))
      val () = checkClose "a color against itself = 1" (1.0, C.contrastRatio (rgb (0.2, 0.4, 0.6), rgb (0.2, 0.4, 0.6)))
      val () = checkClose "red on white = 1.05 / 0.2626" (1.05 / 0.2626, C.contrastRatio (red, white))
      val () = checkClose "blue on black = 0.1222 / 0.05" (0.1222 / 0.05, C.contrastRatio (blue, black))
      (* the well-known pair around the AA threshold *)
      val () = Harness.check "#777777 on white ~ 4.48"
                 (Real.abs (C.contrastRatio (gray8 0x77, white) - 4.48) < 0.005)
      val () = Harness.check "#767676 on white ~ 4.54"
                 (Real.abs (C.contrastRatio (gray8 0x76, white) - 4.54) < 0.005)
      val () = checkClose "symmetric on arbitrary colors"
                 (C.contrastRatio (rgb (0.9, 0.1, 0.3), rgb (0.2, 0.4, 0.6)),
                  C.contrastRatio (rgb (0.2, 0.4, 0.6), rgb (0.9, 0.1, 0.3)))
      val () = Harness.check "never below 1"
                 (List.all (fn c => List.all (fn d => C.contrastRatio (c, d) >= 1.0) swatches) swatches)

      val _ = Harness.section "meetsAA / meetsAAA"
      val normal = { large = false } and large = { large = true }
      val () = Harness.check "AA: #767676 on white passes" (C.meetsAA normal (gray8 0x76, white))
      val () = Harness.check "AA: #777777 on white fails" (not (C.meetsAA normal (gray8 0x77, white)))
      val () = Harness.check "AA large: #777777 on white passes" (C.meetsAA large (gray8 0x77, white))
      val () = Harness.check "AA large: red on white passes (3.998 >= 3)" (C.meetsAA large (red, white))
      val () = Harness.check "AA: red on white fails (3.998 < 4.5)" (not (C.meetsAA normal (red, white)))
      val () = Harness.check "AA large: yellow on white fails" (not (C.meetsAA large (rgb (1.0, 1.0, 0.0), white)))
      val () = Harness.check "AAA: black on white passes" (C.meetsAAA normal (black, white))
      val () = Harness.check "AAA: #767676 on white fails" (not (C.meetsAAA normal (gray8 0x76, white)))
      val () = Harness.check "AAA large: #767676 on white passes" (C.meetsAAA large (gray8 0x76, white))
      val () = Harness.check "AAA large: #777777 on white fails" (not (C.meetsAAA large (gray8 0x77, white)))
      val () = Harness.check "argument order does not matter"
                 (C.meetsAA normal (white, gray8 0x76) andalso not (C.meetsAA normal (white, gray8 0x77)))

      val _ = Harness.section "bestTextColor"
      val () = checkRgb "on white: black" (black, C.bestTextColor white)
      val () = checkRgb "on black: white" (white, C.bestTextColor black)
      val () = checkRgb "on yellow: black" (black, C.bestTextColor (rgb (1.0, 1.0, 0.0)))
      val () = checkRgb "on navy: white" (white, C.bestTextColor (rgb (0.0, 0.0, 0.5)))
      val () = checkRgb "on red: black (5.25 against 4.0)" (black, C.bestTextColor red)
      val () = checkRgb "on blue: white" (white, C.bestTextColor blue)
      val () = checkRgb "on sRGB mid-gray: black" (black, C.bestTextColor (rgb (0.5, 0.5, 0.5)))
      val () = Harness.check "the choice is never the worse of the two"
                 (List.all
                    (fn c => C.contrastRatio (c, C.bestTextColor c)
                             >= C.contrastRatio (c, white) - 1E~12
                             andalso C.contrastRatio (c, C.bestTextColor c)
                                     >= C.contrastRatio (c, black) - 1E~12)
                    swatches)

      val _ = Harness.section "withAlpha / lerpRgb / invert / grayscale"
      val () = checkRgba "withAlpha replaces alpha only"
                 (rgba (0.2, 0.4, 0.6, 0.25), C.withAlpha 0.25 (rgba (0.2, 0.4, 0.6, 0.9)))
      val () = checkRgb "lerpRgb t=0" (red, C.lerpRgb (red, blue, 0.0))
      val () = checkRgb "lerpRgb t=1" (blue, C.lerpRgb (red, blue, 1.0))
      val () = checkRgb "lerpRgb t=0.5" (rgb (0.5, 0.0, 0.5), C.lerpRgb (red, blue, 0.5))
      val () = checkRgb "lerpRgb extrapolates" (rgb (~1.0, 0.0, 2.0), C.lerpRgb (red, blue, 2.0))
      val () = checkRgb "invert white = black" (black, C.invert white)
      val () = checkRgb "invert (0.2, 0.4, 0.6)" (rgb (0.8, 0.6, 0.4), C.invert (rgb (0.2, 0.4, 0.6)))
      val () = checkRgb "invert is an involution" (rgb (0.2, 0.4, 0.6), C.invert (C.invert (rgb (0.2, 0.4, 0.6))))
      val () = checkRgb "grayscale white = white" (white, C.grayscale white)
      val () = checkRgb "grayscale black = black" (black, C.grayscale black)
      val () = checkRgb "grayscale of a gray is that gray" (rgb (0.3, 0.3, 0.3), C.grayscale (rgb (0.3, 0.3, 0.3)))
      val y = C.linearToSrgb 0.2126
      val () = checkRgb "grayscale red = sRGB of linear 0.2126" (rgb (y, y, y), C.grayscale red)
      val () = Harness.check "which is ~0.4985, not the naive average 1/3" (Real.abs (y - 0.4985) < 1E~4)
      val () = List.app
        (fn c => checkClose "grayscale keeps the relative luminance"
                   (C.relativeLuminance c, C.relativeLuminance (C.grayscale c)))
        [red, green, blue, rgb (0.2, 0.4, 0.6), rgb (0.9, 0.1, 0.3)]

      val _ = Harness.section "rotateHue / complement"
      val () = checkRgb "red + 120 = green" (green, C.rotateHue 120.0 red)
      val () = checkRgb "red - 120 = blue" (blue, C.rotateHue (~120.0) red)
      val () = checkRgb "red + 360 = red" (red, C.rotateHue 360.0 red)
      val () = checkRgb "red + 480 = green" (green, C.rotateHue 480.0 red)
      val () = checkRgb "rotation keeps saturation and lightness"
                 (rgb (0.2, 0.4, 0.6), C.rotateHue 120.0 (rgb (0.4, 0.6, 0.2)))
      val () = checkRgb "complement red = cyan" (rgb (0.0, 1.0, 1.0), C.complement red)
      val () = checkRgb "complement of a gray is that gray" (rgb (0.3, 0.3, 0.3), C.complement (rgb (0.3, 0.3, 0.3)))
      val () = checkRgb "complement twice = identity" (rgb (0.2, 0.4, 0.6), C.complement (C.complement (rgb (0.2, 0.4, 0.6))))
      val () = checkRgb "an infinite angle counts as hue 0, not NaN"
                 (red, C.rotateHue Real.posInf green)

      val _ = Harness.section "lighten / darken / saturate / desaturate"
      val () = checkRgb "lighten 0.25 red" (rgb (1.0, 0.5, 0.5), C.lighten 0.25 red)
      val () = checkRgb "darken 0.25 red" (rgb (0.5, 0.0, 0.0), C.darken 0.25 red)
      val () = checkRgb "lighten 1 = white" (white, C.lighten 1.0 (rgb (0.2, 0.4, 0.6)))
      val () = checkRgb "darken 1 = black" (black, C.darken 1.0 (rgb (0.2, 0.4, 0.6)))
      val () = checkRgb "lighten 0 = identity" (rgb (0.2, 0.4, 0.6), C.lighten 0.0 (rgb (0.2, 0.4, 0.6)))
      val () = checkRgb "lighten a negative amount = darken"
                 (C.darken 0.1 (rgb (0.2, 0.4, 0.6)), C.lighten (~0.1) (rgb (0.2, 0.4, 0.6)))
      val () = checkClose "lighten adds to HSL lightness"
                 (0.5, #l (C.rgbToHsl (C.lighten 0.1 (rgb (0.2, 0.4, 0.6)))))
      val () = checkRgb "desaturate 1 red = mid-gray" (rgb (0.5, 0.5, 0.5), C.desaturate 1.0 red)
      val () = checkRgb "desaturate 0.5 red" (rgb (0.75, 0.25, 0.25), C.desaturate 0.5 red)
      val () = checkRgb "saturate 0.5 undoes it" (red, C.saturate 0.5 (rgb (0.75, 0.25, 0.25)))
      val () = checkRgb "saturate past 1 clamps" (red, C.saturate 5.0 (rgb (0.75, 0.25, 0.25)))
      val () = checkRgb "saturating a gray uses its canonical hue 0"
                 (C.hslToRgb { h = 0.0, s = 0.5, l = 0.5 }, C.saturate 0.5 (rgb (0.5, 0.5, 0.5)))
      val () = checkClose "saturate adds to HSL saturation"
                 (0.75, #s (C.rgbToHsl (C.saturate 0.25 (rgb (0.2, 0.4, 0.6)))))

      val _ = Harness.section "tint / shade / tone"
      val () = checkRgb "tint 0.5 red" (rgb (1.0, 0.5, 0.5), C.tint 0.5 red)
      val () = checkRgb "shade 0.5 red" (rgb (0.5, 0.0, 0.0), C.shade 0.5 red)
      val () = checkRgb "tone 0.5 red" (rgb (0.75, 0.25, 0.25), C.tone 0.5 red)
      val () = checkRgb "tint 0 = identity" (rgb (0.2, 0.4, 0.6), C.tint 0.0 (rgb (0.2, 0.4, 0.6)))
      val () = checkRgb "tint 1 = white" (white, C.tint 1.0 (rgb (0.2, 0.4, 0.6)))
      val () = checkRgb "shade 1 = black" (black, C.shade 1.0 (rgb (0.2, 0.4, 0.6)))
      val () = checkRgb "tone 1 = mid-gray" (rgb (0.5, 0.5, 0.5), C.tone 1.0 (rgb (0.2, 0.4, 0.6)))
      val () = checkRgb "amount above 1 clamps" (white, C.tint 7.0 red)
      val () = checkRgb "amount below 0 clamps" (red, C.shade (~7.0) red)
      val () = checkRgb "tint 0.25 (0.2, 0.4, 0.6)" (rgb (0.4, 0.55, 0.7), C.tint 0.25 (rgb (0.2, 0.4, 0.6)))

      val _ = Harness.section "harmonies"
      fun rgbList name (expected, actual) =
        Harness.check name
          (List.length expected = List.length actual
           andalso ListPair.all (C.approxRgb eps) (expected, actual))
      val () = rgbList "triadic red = red, green, blue" ([red, green, blue], C.triadic red)
      val () = rgbList "tetradic red"
                 ([red, rgb (0.5, 1.0, 0.0), rgb (0.0, 1.0, 1.0), rgb (0.5, 0.0, 1.0)], C.tetradic red)
      val () = rgbList "analogous red"
                 ([rgb (1.0, 0.0, 0.5), red, rgb (1.0, 0.5, 0.0)], C.analogous red)
      val () = rgbList "splitComplementary red"
                 ([red, rgb (0.0, 1.0, 0.5), rgb (0.0, 0.5, 1.0)], C.splitComplementary red)
      val odd = rgb (0.123, 0.456, 0.789)
      val () = Harness.check "the argument itself is a member, bit for bit"
                 (sameRgb (odd, hd (C.triadic odd)) andalso sameRgb (odd, hd (C.tetradic odd))
                  andalso sameRgb (odd, hd (C.splitComplementary odd))
                  andalso sameRgb (odd, List.nth (C.analogous odd, 1)))
      val () = Harness.check "every member keeps HSL saturation and lightness"
                 (List.all
                    (fn c => close (#s (C.rgbToHsl odd), #s (C.rgbToHsl c))
                             andalso close (#l (C.rgbToHsl odd), #l (C.rgbToHsl c)))
                    (C.triadic odd @ C.tetradic odd @ C.analogous odd @ C.splitComplementary odd))
      val () = rgbList "harmonies of a gray are that gray"
                 ([rgb (0.4, 0.4, 0.4), rgb (0.4, 0.4, 0.4), rgb (0.4, 0.4, 0.4)],
                  C.triadic (rgb (0.4, 0.4, 0.4)))
    in
      ()
    end
end
