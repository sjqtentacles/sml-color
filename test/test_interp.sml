(* test_interp.sml -- lerp / mix and clamping *)

structure InterpTests =
struct
  structure C = Color
  open Support

  fun run () =
    let
      val _ = Harness.section "lerp / mix"
      val a = rgba (0.0, 0.0, 0.0, 0.0)
      val b = rgba (1.0, 1.0, 1.0, 1.0)
      val () = checkRgba "lerp t=0 = a" (a, C.lerp (a, b, 0.0))
      val () = checkRgba "lerp t=1 = b" (b, C.lerp (a, b, 1.0))
      val () = checkRgba "lerp t=0.5 = midpoint"
                 (rgba (0.5,0.5,0.5,0.5), C.lerp (a, b, 0.5))
      val () = checkRgba "mix t=0 = a" (a, C.mix (a, b, 0.0))
      val () = checkRgba "mix t=1 = b" (b, C.mix (a, b, 1.0))
      val () = checkRgba "mix t=0.25"
                 (rgba (0.25,0.25,0.25,0.25), C.mix (a, b, 0.25))

      val _ = Harness.section "mix clamps t, lerp does not"
      (* mix clamps t<0 to 0 -> a; t>1 to 1 -> b *)
      val () = checkRgba "mix t<0 clamps to a" (a, C.mix (a, b, ~0.5))
      val () = checkRgba "mix t>1 clamps to b" (b, C.mix (a, b, 1.5))
      (* lerp extrapolates *)
      val () = checkRgba "lerp t=2 extrapolates"
                 (rgba (2.0,2.0,2.0,2.0), C.lerp (a, b, 2.0))

      val _ = Harness.section "channel clamp helpers"
      val () = checkRgb "clampRgb clamps out-of-range"
                 (rgb (1.0, 0.0, 0.5), C.clampRgb (rgb (1.5, ~0.2, 0.5)))
      val () = checkRgba "clampRgba clamps alpha"
                 (rgba (0.0,1.0,0.5,1.0), C.clampRgba (rgba (~1.0,2.0,0.5,3.0)))

      val _ = Harness.section "wrapHue"
      val nan = Real.posInf - Real.posInf
      val () = List.app
        (fn (name, input, expected) => checkClose name (expected, C.wrapHue input))
        [ ("0 stays 0", 0.0, 0.0), ("in range is unchanged", 123.5, 123.5)
        , ("360 wraps to 0", 360.0, 0.0), ("720 wraps to 0", 720.0, 0.0)
        , ("450 wraps to 90", 450.0, 90.0), ("-90 wraps to 270", ~90.0, 270.0)
        , ("-360 wraps to 0", ~360.0, 0.0), ("-450 wraps to 270", ~450.0, 270.0)
        , ("just below 360 is kept", 359.999, 359.999)
        , ("positive infinity gives 0", Real.posInf, 0.0)
        , ("negative infinity gives 0", Real.negInf, 0.0), ("NaN gives 0", nan, 0.0) ]
      val () = Harness.check "1E15 wraps to exactly 280 (the compilers agree up to here)"
                 (Real.== (C.wrapHue 1E15, 280.0) andalso Real.== (C.wrapHue (~1E15), 80.0))
      val () = Harness.check "a tiny negative angle wraps to 0, never to 360"
                 (Real.== (C.wrapHue (~1E~18), 0.0))
      val () = Harness.check "the result is always in [0, 360)"
                 (List.all (fn h => let val w = C.wrapHue h in w >= 0.0 andalso w < 360.0 end)
                    [~1E30, ~1E9, ~720.5, ~359.9999999, ~1E~300, 0.0, 1E~300, 359.9999999,
                     360.0000001, 1E9, 1E30, 1.7E308, ~1.7E308])

      val _ = Harness.section "clampHsv / clampHsl"
      val v = C.clampHsv { h = ~30.0, s = 1.5, v = ~1.0 }
      val () = Harness.check "clampHsv wraps the hue and clamps s, v"
                 (close (330.0, #h v) andalso close (1.0, #s v) andalso close (0.0, #v v))
      val l = C.clampHsl { h = 725.0, s = ~0.2, l = 7.0 }
      val () = Harness.check "clampHsl wraps the hue and clamps s, l"
                 (close (5.0, #h l) andalso close (0.0, #s l) andalso close (1.0, #l l))
      val v2 = C.clampHsv { h = 200.0, s = 0.25, v = 0.75 }
      val () = Harness.check "clampHsv leaves an in-range value alone"
                 (Real.== (200.0, #h v2) andalso Real.== (0.25, #s v2) andalso Real.== (0.75, #v v2))
      val l2 = C.clampHsl { h = nan, s = nan, l = Real.posInf }
      val () = Harness.check "clampHsl: NaN hue and saturation become 0, infinite lightness 1"
                 (Real.== (0.0, #h l2) andalso Real.== (0.0, #s l2) andalso Real.== (1.0, #l l2))
    in
      ()
    end
end
