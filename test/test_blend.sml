(* test_blend.sml -- premultiplied alpha, source-over, Porter-Duff operators
   and the W3C blend modes *)

structure BlendTests =
struct
  structure C = Color
  open Support

  val red  = rgba (1.0, 0.0, 0.0, 1.0)
  val blue = rgba (0.0, 0.0, 1.0, 1.0)
  val clear = rgba (0.0, 0.0, 0.0, 0.0)
  fun same (a : C.rgba, b : C.rgba) =
    Real.== (#r a, #r b) andalso Real.== (#g a, #g b)
    andalso Real.== (#b a, #b b) andalso Real.== (#a a, #a b)

  fun run () =
    let
      val _ = Harness.section "premultiply / unpremultiply"
      val c = rgba (1.0, 0.5, 0.25, 0.5)
      val () = checkRgba "premultiply scales r,g,b by alpha"
                 (rgba (0.5, 0.25, 0.125, 0.5), C.premultiply c)
      val () = checkRgba "unpremultiply divides by alpha"
                 (c, C.unpremultiply (rgba (0.5, 0.25, 0.125, 0.5)))
      val () = checkRgba "round-trip" (c, C.unpremultiply (C.premultiply c))
      val () = Harness.check "premultiply of an opaque color is the identity"
                 (same (rgba (0.3, 0.6, 0.9, 1.0), C.premultiply (rgba (0.3, 0.6, 0.9, 1.0))))
      val () = checkRgba "premultiply alpha 0 = transparent black"
                 (clear, C.premultiply (rgba (0.3, 0.6, 0.9, 0.0)))
      val () = Harness.check "unpremultiply alpha 0 = all zero"
                 (same (clear, C.unpremultiply (rgba (0.3, 0.6, 0.9, 0.0))))
      val () = Harness.check "unpremultiply negative alpha = all zero"
                 (same (clear, C.unpremultiply (rgba (0.3, 0.6, 0.9, ~0.5))))
      val nan = Real.posInf - Real.posInf
      val () = Harness.check "unpremultiply NaN alpha = all zero"
                 (same (clear, C.unpremultiply (rgba (0.3, 0.6, 0.9, nan))))

      val _ = Harness.section "over (source-over)"
      val halfRed = rgba (1.0, 0.0, 0.0, 0.5)
      val halfBlue = rgba (0.0, 0.0, 1.0, 0.5)
      val () = Harness.check "opaque source is returned as is"
                 (same (red, C.over (red, blue)))
      val () = Harness.check "transparent source returns the backdrop as is"
                 (same (rgba (0.1, 0.7, 0.3, 0.6), C.over (rgba (0.9, 0.9, 0.9, 0.0), rgba (0.1, 0.7, 0.3, 0.6))))
      val () = checkRgba "half red over opaque blue"
                 (rgba (0.5, 0.0, 0.5, 1.0), C.over (halfRed, blue))
      val () = checkRgba "half red over transparent = half red"
                 (halfRed, C.over (halfRed, clear))
      val () = checkRgba "half red over half blue"
                 (rgba (2.0 / 3.0, 0.0, 1.0 / 3.0, 0.75), C.over (halfRed, halfBlue))
      val () = checkRgba "quarter white over opaque black"
                 (rgba (0.25, 0.25, 0.25, 1.0), C.over (rgba (1.0, 1.0, 1.0, 0.25), rgba (0.0, 0.0, 0.0, 1.0)))
      val () = checkRgba "transparent over transparent = transparent black"
                 (clear, C.over (clear, clear))
      val () = checkRgba "over of a color with itself (opaque backdrop) keeps the color"
                 (rgba (0.2, 0.4, 0.6, 1.0), C.over (rgba (0.2, 0.4, 0.6, 0.3), rgba (0.2, 0.4, 0.6, 1.0)))
      (* associativity of source-over *)
      val x = rgba (0.9, 0.2, 0.1, 0.4) and y = rgba (0.1, 0.8, 0.3, 0.7)
      val z = rgba (0.2, 0.3, 0.9, 0.5)
      val () = checkRgba "over is associative"
                 (C.over (x, C.over (y, z)), C.over (C.over (x, y), z))

      val _ = Harness.section "overLinear"
      val () = Harness.check "opaque source is returned as is"
                 (same (red, C.overLinear (red, blue)))
      val () = Harness.check "transparent source returns the backdrop as is"
                 (same (blue, C.overLinear (clear, blue)))
      val black = rgba (0.0, 0.0, 0.0, 1.0)
      val halfWhite = rgba (1.0, 1.0, 1.0, 0.5)
      val lin = C.linearToSrgb 0.5
      val () = checkRgba "half white over black is linear 0.5, i.e. sRGB ~0.735"
                 (rgba (lin, lin, lin, 1.0), C.overLinear (halfWhite, black))
      val () = Harness.check "which is lighter than the gamma-space result"
                 (#r (C.overLinear (halfWhite, black)) > #r (C.over (halfWhite, black)) + 0.2)
      val () = Harness.check "known value 0.7354" (Real.abs (lin - 0.7354) < 1E~4)
      val hl = C.overLinear (halfRed, halfBlue)
      val () = checkClose "alpha is the same as over's" (0.75, #a hl)
      (* linear weights 2/3 and 1/3, re-encoded *)
      val () = checkRgba "half red over half blue, in linear light"
                 (rgba (C.linearToSrgb (2.0 / 3.0), 0.0, C.linearToSrgb (1.0 / 3.0), 0.75), hl)
      val () = checkRgba "half red over transparent = half red"
                 (halfRed, C.overLinear (halfRed, clear))
      val () = checkRgba "a color over itself keeps the color"
                 (rgba (0.2, 0.4, 0.6, 1.0), C.overLinear (rgba (0.2, 0.4, 0.6, 0.3), rgba (0.2, 0.4, 0.6, 1.0)))

      val _ = Harness.section "mixPremul"
      val () = checkRgba "red to transparent black at 0.5 stays red"
                 (rgba (1.0, 0.0, 0.0, 0.5), C.mixPremul (red, clear, 0.5))
      val () = checkRgba "whereas straight mix darkens it"
                 (rgba (0.5, 0.0, 0.0, 0.5), C.mix (red, clear, 0.5))
      val () = checkRgba "red to transparent white at 0.25 is still pure red"
                 (rgba (1.0, 0.0, 0.0, 0.75), C.mixPremul (red, rgba (1.0, 1.0, 1.0, 0.0), 0.25))
      val () = checkRgba "opaque endpoints: same as mix"
                 (C.mix (red, blue, 0.3), C.mixPremul (red, blue, 0.3))
      val odd = rgba (0.1, 0.7, 0.3, 0.6)
      val () = Harness.check "t = 0 returns the first color as is" (same (odd, C.mixPremul (odd, blue, 0.0)))
      val () = Harness.check "t = 1 returns the second color as is" (same (odd, C.mixPremul (blue, odd, 1.0)))
      val () = Harness.check "t < 0 clamps" (same (odd, C.mixPremul (odd, blue, ~3.0)))
      val () = Harness.check "t > 1 clamps" (same (odd, C.mixPremul (blue, odd, 3.0)))
      val () = Harness.check "NaN t counts as 0" (same (odd, C.mixPremul (odd, blue, nan)))
      val () = checkRgba "two transparent colors mix to transparent black"
                 (clear, C.mixPremul (rgba (1.0, 0.0, 0.0, 0.0), rgba (0.0, 1.0, 0.0, 0.0), 0.5))
      val () = checkRgba "alpha is interpolated linearly, color weighted by alpha"
                 (rgba (0.25, 0.0, 0.75, 0.4),
                  C.mixPremul (rgba (1.0, 0.0, 0.0, 0.2), rgba (0.0, 0.0, 1.0, 0.6), 0.5))

      val _ = Harness.section "Porter-Duff operators"
      (* source alpha 0.8, backdrop alpha 0.25: no two operators share an
         expected value, and 1 - alpha differs from alpha for both *)
      val s = rgba (1.0, 0.0, 0.0, 0.8)
      val d = rgba (0.0, 0.0, 1.0, 0.25)
      fun pd name (oper, expected) = checkRgba name (expected, C.composite oper (s, d))
      val () = pd "clear" (C.Clear, clear)
      val () = pd "copy" (C.Copy, s)
      val () = pd "destination" (C.Destination, d)
      val () = pd "source-over" (C.SourceOver, rgba (0.8 / 0.85, 0.0, 0.05 / 0.85, 0.85))
      val () = pd "destination-over" (C.DestinationOver, rgba (0.6 / 0.85, 0.0, 0.25 / 0.85, 0.85))
      val () = pd "source-in" (C.SourceIn, rgba (1.0, 0.0, 0.0, 0.2))
      val () = pd "destination-in" (C.DestinationIn, rgba (0.0, 0.0, 1.0, 0.2))
      val () = pd "source-out" (C.SourceOut, rgba (1.0, 0.0, 0.0, 0.6))
      val () = pd "destination-out" (C.DestinationOut, rgba (0.0, 0.0, 1.0, 0.05))
      val () = pd "source-atop" (C.SourceAtop, rgba (0.8, 0.0, 0.2, 0.25))
      val () = pd "destination-atop" (C.DestinationAtop, rgba (0.75, 0.0, 0.25, 0.8))
      val () = pd "xor" (C.Xor, rgba (0.6 / 0.65, 0.0, 0.05 / 0.65, 0.65))
      val () = pd "lighter" (C.Lighter, rgba (0.8, 0.0, 0.25, 1.0))
      val () = checkRgba "source-over agrees with over" (C.over (s, d), C.composite C.SourceOver (s, d))
      val () = checkRgba "destination-over is over with the arguments swapped"
                 (C.over (d, s), C.composite C.DestinationOver (s, d))
      val () = checkRgba "source-in on an opaque backdrop is the source"
                 (s, C.composite C.SourceIn (s, blue))
      val () = checkRgba "source-in on a transparent backdrop is nothing"
                 (clear, C.composite C.SourceIn (s, clear))
      val () = checkRgba "source-out on an opaque backdrop is nothing"
                 (clear, C.composite C.SourceOut (s, blue))
      val () = checkRgba "xor of two opaque colors is nothing"
                 (clear, C.composite C.Xor (red, blue))
      val () = checkRgba "lighter of opaque red and blue is magenta"
                 (rgba (1.0, 0.0, 1.0, 1.0), C.composite C.Lighter (red, blue))
      val () = checkRgba "lighter saturates at white"
                 (rgba (1.0, 1.0, 1.0, 1.0),
                  C.composite C.Lighter (rgba (1.0, 1.0, 1.0, 1.0), rgba (1.0, 1.0, 1.0, 1.0)))
      val () = checkRgba "source-atop keeps the backdrop's alpha"
                 (rgba (1.0, 0.0, 0.0, 1.0), C.composite C.SourceAtop (red, blue))
      val () = checkRgba "alphas above 1 are clamped"
                 (C.composite C.SourceOver (rgba (1.0, 0.0, 0.0, 1.0), d),
                  C.composite C.SourceOver (rgba (1.0, 0.0, 0.0, 5.0), d))
      val () = List.app
        (fn oper => checkRgba "every operator on two transparent colors is transparent black"
                      (clear, C.composite oper (clear, clear)))
        [C.Clear, C.Copy, C.Destination, C.SourceOver, C.DestinationOver, C.SourceIn,
         C.DestinationIn, C.SourceOut, C.DestinationOut, C.SourceAtop,
         C.DestinationAtop, C.Xor, C.Lighter]

      val _ = Harness.section "separable blend modes (spec formulas, opaque colors)"
      (* B(cb, cs) read off the red channel of two opaque grays *)
      fun b1 mode (cb, cs) =
        #r (C.blend mode (rgba (cs, cs, cs, 1.0), rgba (cb, cb, cb, 1.0)))
      (* fixed-point labels: Real.toString differs between the compilers *)
      val fix2 = Real.fmt (StringCvt.FIX (SOME 2))
      fun t name mode cases =
        List.app (fn ((cb, cs), expected) =>
                    checkClose (name ^ " B(" ^ fix2 cb ^ ", " ^ fix2 cs ^ ")")
                      (expected, b1 mode (cb, cs)))
                 cases
      val () = t "normal" C.Normal
                 [((0.25, 0.5), 0.5), ((1.0, 0.0), 0.0), ((0.0, 1.0), 1.0)]
      val () = t "multiply" C.Multiply
                 [((0.5, 0.5), 0.25), ((0.25, 1.0), 0.25), ((0.0, 0.5), 0.0), ((1.0, 0.25), 0.25)]
      val () = t "screen" C.Screen
                 [((0.5, 0.5), 0.75), ((0.25, 0.5), 0.625), ((0.0, 0.25), 0.25), ((1.0, 0.5), 1.0)]
      val () = t "overlay" C.Overlay
                 [((0.25, 0.5), 0.25), ((0.5, 0.5), 0.5), ((1.0, 0.25), 1.0), ((0.0, 0.5), 0.0),
                  ((0.75, 0.5), 0.75), ((0.25, 1.0), 0.5)]
      val () = t "darken" C.Darken
                 [((0.25, 0.5), 0.25), ((0.5, 0.25), 0.25), ((1.0, 0.0), 0.0)]
      val () = t "lighten" C.Lighten
                 [((0.25, 0.5), 0.5), ((0.5, 0.25), 0.5), ((1.0, 0.0), 1.0)]
      val () = t "color-dodge" C.ColorDodge
                 [((0.0, 1.0), 0.0), ((0.25, 1.0), 1.0), ((0.25, 0.5), 0.5), ((0.5, 0.5), 1.0),
                  ((0.5, 0.25), 2.0 / 3.0), ((1.0, 0.0), 1.0), ((0.25, 0.0), 0.25)]
      val () = t "color-burn" C.ColorBurn
                 [((1.0, 0.0), 1.0), ((0.5, 0.0), 0.0), ((0.5, 0.5), 0.0), ((0.5, 1.0), 0.5),
                  ((0.25, 0.5), 0.0), ((1.0, 0.25), 1.0), ((0.75, 0.5), 0.5)]
      val () = t "hard-light" C.HardLight
                 [((0.5, 0.25), 0.25), ((0.25, 0.5), 0.25), ((0.25, 1.0), 1.0), ((0.5, 0.75), 0.75),
                  ((1.0, 0.0), 0.0)]
      val () = t "soft-light" C.SoftLight
                 [((0.5, 0.25), 0.375), ((0.5, 0.5), 0.5), ((0.25, 0.0), 0.0625), ((0.25, 1.0), 0.5),
                  ((0.5, 1.0), Math.sqrt 0.5), ((1.0, 1.0), 1.0), ((0.0, 1.0), 0.0),
                  ((0.0, 0.0), 0.0), ((1.0, 0.0), 1.0)]
      val () = t "difference" C.Difference
                 [((0.25, 1.0), 0.75), ((1.0, 0.25), 0.75), ((0.5, 0.5), 0.0), ((0.0, 0.5), 0.5)]
      val () = t "exclusion" C.Exclusion
                 [((0.5, 0.5), 0.5), ((0.25, 1.0), 0.75), ((1.0, 1.0), 0.0), ((0.0, 0.25), 0.25)]
      val () = checkRgba "overlay is hard-light with the layers swapped"
                 (C.blend C.HardLight (rgba (0.2, 0.6, 0.9, 1.0), rgba (0.7, 0.3, 0.4, 1.0)),
                  C.blend C.Overlay (rgba (0.7, 0.3, 0.4, 1.0), rgba (0.2, 0.6, 0.9, 1.0)))
      val () = checkRgba "channels blend independently"
                 (rgba (0.25, 0.5, 0.0, 1.0),
                  C.blend C.Multiply (rgba (0.5, 1.0, 0.0, 1.0), rgba (0.5, 0.5, 0.7, 1.0)))

      val _ = Harness.section "non-separable blend modes (spec formulas, opaque colors)"
      (* Lum = 0.3 R + 0.59 G + 0.11 B. Backdrop (0.5, 0.25, 0): Sat 0.5, Lum
         0.2975. Source (0, 1, 0.5): Sat 1, Lum 0.645. Values worked by hand
         from SetLum / SetSat / ClipColor. *)
      val cb = rgba (0.5, 0.25, 0.0, 1.0)
      val cs = rgba (0.0, 1.0, 0.5, 1.0)
      fun ns name (mode, (r, g, b)) =
        Harness.check name (C.approx 1E~5 (rgba (r, g, b, 1.0), C.blend mode (cs, cb)))
      val () = ns "hue" (C.Hue, (0.0, 0.4612403, 0.2306202))
      val () = ns "saturation" (C.Saturation, (0.5, 0.25, 0.0))
      val () = ns "color" (C.Color, (0.0, 0.4612403, 0.2306202))
      val () = ns "luminosity" (C.Luminosity, (0.8475, 0.5975, 0.3475))
      (* blue over red: Lum 0.11 over Lum 0.3 *)
      fun ns2 name (mode, (r, g, b)) =
        Harness.check name (C.approx 1E~5 (rgba (r, g, b, 1.0), C.blend mode (blue, red)))
      val () = ns2 "color: blue over red" (C.Color, (0.2134831, 0.2134831, 1.0))
      val () = ns2 "hue: blue over red" (C.Hue, (0.2134831, 0.2134831, 1.0))
      val () = ns2 "saturation: blue over red" (C.Saturation, (1.0, 0.0, 0.0))
      val () = ns2 "luminosity: blue over red" (C.Luminosity, (0.3666667, 0.0, 0.0))
      fun lum ({r, g, b, ...} : C.rgba) = 0.3 * r + 0.59 * g + 0.11 * b
      val () = List.app
        (fn (name, mode) =>
           checkClose (name ^ " keeps the backdrop's luminosity")
             (lum cb, lum (C.blend mode (cs, cb))))
        [("hue", C.Hue), ("saturation", C.Saturation), ("color", C.Color)]
      val () = checkClose "luminosity takes the source's luminosity"
                 (lum cs, lum (C.blend C.Luminosity (cs, cb)))
      val () = checkRgba "hue of a gray source on a gray backdrop is the backdrop"
                 (rgba (0.4, 0.4, 0.4, 1.0),
                  C.blend C.Hue (rgba (0.9, 0.9, 0.9, 1.0), rgba (0.4, 0.4, 0.4, 1.0)))

      val _ = Harness.section "blend with alpha"
      val modes =
        [C.Normal, C.Multiply, C.Screen, C.Overlay, C.Darken, C.Lighten, C.ColorDodge,
         C.ColorBurn, C.HardLight, C.SoftLight, C.Difference, C.Exclusion, C.Hue,
         C.Saturation, C.Color, C.Luminosity]
      val () = Harness.checkInt "16 modes" (16, List.length modes)
      val sa = rgba (0.9, 0.2, 0.1, 0.4)
      val da = rgba (0.1, 0.8, 0.3, 0.7)
      val () = checkRgba "normal = over" (C.over (sa, da), C.blend C.Normal (sa, da))
      val () = List.app
        (fn m => checkRgba "any mode on a transparent backdrop is the source"
                   (sa, C.blend m (sa, clear)))
        modes
      val () = List.app
        (fn m => checkRgba "any mode with a transparent source is the backdrop"
                   (da, C.blend m (rgba (0.9, 0.2, 0.1, 0.0), da)))
        modes
      val () = List.app
        (fn m => checkClose "alpha is the source-over alpha in every mode"
                   (0.4 + 0.7 * 0.6, #a (C.blend m (sa, da))))
        modes
      val () = checkRgba "multiply of two half-transparent mid-grays"
                 (rgba (5.0 / 12.0, 5.0 / 12.0, 5.0 / 12.0, 0.75),
                  C.blend C.Multiply (rgba (0.5, 0.5, 0.5, 0.5), rgba (0.5, 0.5, 0.5, 0.5)))
      val () = checkRgba "screen of half white on opaque black is half gray"
                 (rgba (0.5, 0.5, 0.5, 1.0),
                  C.blend C.Screen (rgba (1.0, 1.0, 1.0, 0.5), rgba (0.0, 0.0, 0.0, 1.0)))
      val () = checkRgba "two transparent colors blend to transparent black"
                 (clear, C.blend C.Multiply (clear, clear))
    in
      ()
    end
end
