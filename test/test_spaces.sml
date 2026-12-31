(* test_spaces.sml -- Oklab / Oklch, HWB, CMYK and gamut mapping *)

structure SpacesTests =
struct
  structure C = Color
  open Support

  fun lab (l, a, b) : C.lab = { l = l, a = a, b = b }
  fun nearLab tol name (e : C.lab, x : C.lab) = Harness.check name (C.approxLab tol (e, x))

  (* Independent reference: Ottosson's XYZ(D65) -> Oklab definition (matrices
     M1 and M2), fed from the sRGB -> XYZ matrix. The library uses his
     combined linear-sRGB matrix instead. *)
  fun cbrt x = if x < 0.0 then ~ (Math.pow (~ x, 1.0 / 3.0)) else Math.pow (x, 1.0 / 3.0)
  fun xyzToOklab (x, y, z) : C.lab =
    let
      val l = cbrt (0.8189330101 * x + 0.3618667424 * y - 0.1288597137 * z)
      val m = cbrt (0.0329845436 * x + 0.9293118715 * y + 0.0361456387 * z)
      val s = cbrt (0.0482003018 * x + 0.2643662691 * y + 0.6338517070 * z)
    in
      { l = 0.2104542553 * l + 0.7936177850 * m - 0.0040720468 * s,
        a = 1.9779984951 * l - 2.4285922050 * m + 0.4505937099 * s,
        b = 0.0259040371 * l + 0.7827717662 * m - 0.8086757660 * s }
    end
  fun refOklab (c : C.rgb) =
    let
      val {r, g, b} = C.rgbToLinear c
    in
      xyzToOklab (0.4124564 * r + 0.3575761 * g + 0.1804375 * b,
                  0.2126729 * r + 0.7151522 * g + 0.0721750 * b,
                  0.0193339 * r + 0.1191920 * g + 0.9503041 * b)
    end

  fun inUnit (x : real) = x >= 0.0 andalso x <= 1.0
  fun hueDist (a, b) =
    let val d = Real.abs (a - b) in if d > 180.0 then 360.0 - d else d end

  fun run () =
    let
      val _ = Harness.section "Oklab: Ottosson's published XYZ check values"
      (* The table in "A perceptual color space for image processing", given
         to 3 decimals; it pins the reference used below. *)
      val () = nearLab 6E~4 "XYZ (0.950, 1.000, 1.089) -> (1.000, 0.000, 0.000)"
                 (lab (1.0, 0.0, 0.0), xyzToOklab (0.950, 1.000, 1.089))
      val () = nearLab 6E~4 "XYZ (1, 0, 0) -> (0.450, 1.236, -0.019)"
                 (lab (0.450, 1.236, ~0.019), xyzToOklab (1.0, 0.0, 0.0))
      val () = nearLab 6E~4 "XYZ (0, 1, 0) -> (0.922, -0.671, 0.263)"
                 (lab (0.922, ~0.671, 0.263), xyzToOklab (0.0, 1.0, 0.0))
      val () = nearLab 6E~4 "XYZ (0, 0, 1) -> (0.153, -1.415, -0.449)"
                 (lab (0.153, ~1.415, ~0.449), xyzToOklab (0.0, 0.0, 1.0))

      val _ = Harness.section "toOklab against the XYZ reference"
      val () = List.app
        (fn c => nearLab 1E~4 "toOklab = M2 . cbrt . M1 . XYZ" (refOklab c, C.toOklab c))
        swatches

      val _ = Harness.section "Oklab of the sRGB primaries (CSS Color 4 values)"
      val () = nearLab 5E~4 "white -> (1, 0, 0)" (lab (1.0, 0.0, 0.0), C.toOklab (rgb (1.0, 1.0, 1.0)))
      val () = nearLab 1E~9 "black -> (0, 0, 0)" (lab (0.0, 0.0, 0.0), C.toOklab (rgb (0.0, 0.0, 0.0)))
      val () = nearLab 5E~4 "red -> (0.62796, 0.22486, 0.12585)"
                 (lab (0.62796, 0.22486, 0.12585), C.toOklab (rgb (1.0, 0.0, 0.0)))
      val () = nearLab 5E~4 "green -> (0.86644, -0.23389, 0.17950)"
                 (lab (0.86644, ~0.23389, 0.17950), C.toOklab (rgb (0.0, 1.0, 0.0)))
      val () = nearLab 5E~4 "blue -> (0.45201, -0.03246, -0.31153)"
                 (lab (0.45201, ~0.03246, ~0.31153), C.toOklab (rgb (0.0, 0.0, 1.0)))

      val _ = Harness.section "Oklab / Oklch round-trips"
      val () = List.app
        (fn c => Harness.check "rgb -> oklab -> rgb" (C.approxRgb 1E~5 (c, C.fromOklab (C.toOklab c))))
        swatches
      val () = List.app
        (fn c => Harness.check "rgb -> oklch -> rgb" (C.approxRgb 1E~5 (c, C.fromOklch (C.toOklch c))))
        swatches
      val wide = rgb (1.2, ~0.1, 0.5)
      val wideLab = C.toOklab wide
      val () = Harness.check "an out-of-range rgb gives finite Oklab (signed cube root)"
                 (Real.isFinite (#l wideLab) andalso Real.isFinite (#a wideLab)
                  andalso Real.isFinite (#b wideLab))
      val () = Harness.check "and round-trips: fromOklab does not clamp"
                 (C.approxRgb 1E~5 (wide, C.fromOklab wideLab))

      val _ = Harness.section "Oklch"
      val redLch = C.toOklch (rgb (1.0, 0.0, 0.0))
      val () = Harness.check "red -> (0.628, 0.2577, 29.23)"
                 (Real.abs (#l redLch - 0.628) <= 5E~4 andalso Real.abs (#c redLch - 0.2577) <= 5E~4
                  andalso Real.abs (#h redLch - 29.23) <= 0.05)
      val blueLch = C.toOklch (rgb (0.0, 0.0, 1.0))
      val () = Harness.check "blue -> (0.452, 0.3132, 264.05)"
                 (Real.abs (#l blueLch - 0.452) <= 5E~4 andalso Real.abs (#c blueLch - 0.3132) <= 5E~4
                  andalso Real.abs (#h blueLch - 264.05) <= 0.05)
      val () = List.app
        (fn v =>
           let val {c, h, ...} = C.toOklch (rgb (v, v, v))
           in Harness.check "gray: chroma ~ 0 and hue exactly 0" (c < 1E~6 andalso Real.== (h, 0.0)) end)
        [0.0, 0.001, 0.2, 0.5, 0.75, 1.0]
      val () = checkRgb "fromOklch with chroma 0 is a gray"
                 (rgb (#r (C.fromOklch { l = 0.6, c = 0.0, h = 123.0 }),
                       #r (C.fromOklch { l = 0.6, c = 0.0, h = 123.0 }),
                       #r (C.fromOklch { l = 0.6, c = 0.0, h = 123.0 })),
                  C.fromOklch { l = 0.6, c = 0.0, h = 123.0 })
      val () = Harness.check "L is monotone in gray level"
                 (#l (C.toOklab (rgb (0.2, 0.2, 0.2))) < #l (C.toOklab (rgb (0.5, 0.5, 0.5)))
                  andalso #l (C.toOklab (rgb (0.5, 0.5, 0.5))) < #l (C.toOklab (rgb (0.9, 0.9, 0.9))))

      val _ = Harness.section "deltaEOK"
      val () = checkClose "3-4-5 in a,b" (0.05, C.deltaEOK (lab (0.5, 0.0, 0.0), lab (0.5, 0.03, 0.04)))
      val () = checkClose "self = 0" (0.0, C.deltaEOK (C.toOklab (rgb (0.2, 0.4, 0.6)), C.toOklab (rgb (0.2, 0.4, 0.6))))
      val () = Harness.check "black / white ~ 1"
                 (Real.abs (C.deltaEOK (C.toOklab (rgb (0.0, 0.0, 0.0)), C.toOklab (rgb (1.0, 1.0, 1.0))) - 1.0) <= 5E~4)
      val () = checkClose "symmetric"
                 (C.deltaEOK (C.toOklab (rgb (1.0, 0.0, 0.0)), C.toOklab (rgb (0.0, 0.0, 1.0))),
                  C.deltaEOK (C.toOklab (rgb (0.0, 0.0, 1.0)), C.toOklab (rgb (1.0, 0.0, 0.0))))

      val _ = Harness.section "HWB"
      fun hwbIs name ((eh, ew, eb), { h, w, b } : C.hwb) =
        Harness.check name (close (eh, h) andalso close (ew, w) andalso close (eb, b))
      val () = hwbIs "red -> (0, 0, 0)" ((0.0, 0.0, 0.0), C.rgbToHwb (rgb (1.0, 0.0, 0.0)))
      val () = hwbIs "white -> (0, 1, 0)" ((0.0, 1.0, 0.0), C.rgbToHwb (rgb (1.0, 1.0, 1.0)))
      val () = hwbIs "black -> (0, 0, 1)" ((0.0, 0.0, 1.0), C.rgbToHwb (rgb (0.0, 0.0, 0.0)))
      val () = hwbIs "gray -> (0, 0.5, 0.5)" ((0.0, 0.5, 0.5), C.rgbToHwb (rgb (0.5, 0.5, 0.5)))
      val () = hwbIs "(0.2, 0.4, 0.6) -> (210, 0.2, 0.4)" ((210.0, 0.2, 0.4), C.rgbToHwb (rgb (0.2, 0.4, 0.6)))
      val () = checkRgb "hwb(120, 0, 0) = green" (rgb (0.0, 1.0, 0.0), C.hwbToRgb { h = 120.0, w = 0.0, b = 0.0 })
      val () = checkRgb "hwb(0, 0.5, 0) = pink" (rgb (1.0, 0.5, 0.5), C.hwbToRgb { h = 0.0, w = 0.5, b = 0.0 })
      val () = checkRgb "hwb(0, 0, 0.5) = dark red" (rgb (0.5, 0.0, 0.0), C.hwbToRgb { h = 0.0, w = 0.0, b = 0.5 })
      val () = checkRgb "hwb(210, 0.2, 0.4)" (rgb (0.2, 0.4, 0.6), C.hwbToRgb { h = 210.0, w = 0.2, b = 0.4 })
      val () = checkRgb "w + b = 1 is the gray w" (rgb (0.3, 0.3, 0.3), C.hwbToRgb { h = 90.0, w = 0.3, b = 0.7 })
      val () = checkRgb "w + b > 1 is normalized: gray w / (w + b)"
                 (rgb (0.5, 0.5, 0.5), C.hwbToRgb { h = 120.0, w = 0.6, b = 0.6 })
      val () = checkRgb "hwb(_, 1, 0) = white" (rgb (1.0, 1.0, 1.0), C.hwbToRgb { h = 33.0, w = 1.0, b = 0.0 })
      val () = checkRgb "hwb(_, 0, 1) = black" (rgb (0.0, 0.0, 0.0), C.hwbToRgb { h = 33.0, w = 0.0, b = 1.0 })
      val () = checkRgb "hue wraps: -240 = 120"
                 (C.hwbToRgb { h = 120.0, w = 0.1, b = 0.2 }, C.hwbToRgb { h = ~240.0, w = 0.1, b = 0.2 })
      val () = List.app
        (fn c => checkRgb "rgb -> hwb -> rgb" (c, C.hwbToRgb (C.rgbToHwb c)))
        swatches

      val _ = Harness.section "CMYK"
      fun cmykIs name ((ec, em, ey, ek), { c, m, y, k } : C.cmyk) =
        Harness.check name (close (ec, c) andalso close (em, m) andalso close (ey, y) andalso close (ek, k))
      val () = cmykIs "red -> (0, 1, 1, 0)" ((0.0, 1.0, 1.0, 0.0), C.rgbToCmyk (rgb (1.0, 0.0, 0.0)))
      val () = cmykIs "white -> (0, 0, 0, 0)" ((0.0, 0.0, 0.0, 0.0), C.rgbToCmyk (rgb (1.0, 1.0, 1.0)))
      val () = cmykIs "black -> (0, 0, 0, 1)" ((0.0, 0.0, 0.0, 1.0), C.rgbToCmyk (rgb (0.0, 0.0, 0.0)))
      val () = cmykIs "gray -> (0, 0, 0, 0.5)" ((0.0, 0.0, 0.0, 0.5), C.rgbToCmyk (rgb (0.5, 0.5, 0.5)))
      val () = cmykIs "(0.2, 0.4, 0.6) -> (2/3, 1/3, 0, 0.4)"
                 ((2.0 / 3.0, 1.0 / 3.0, 0.0, 0.4), C.rgbToCmyk (rgb (0.2, 0.4, 0.6)))
      val () = checkRgb "cmyk (0, 1, 1, 0) = red" (rgb (1.0, 0.0, 0.0), C.cmykToRgb { c = 0.0, m = 1.0, y = 1.0, k = 0.0 })
      val () = checkRgb "cmyk (1, 0, 0, 0) = cyan" (rgb (0.0, 1.0, 1.0), C.cmykToRgb { c = 1.0, m = 0.0, y = 0.0, k = 0.0 })
      val () = checkRgb "k = 1 is black whatever the inks"
                 (rgb (0.0, 0.0, 0.0), C.cmykToRgb { c = 0.3, m = 0.6, y = 0.9, k = 1.0 })
      val () = checkRgb "cmyk (0.5, 0, 0, 0.5)" (rgb (0.25, 0.5, 0.5), C.cmykToRgb { c = 0.5, m = 0.0, y = 0.0, k = 0.5 })
      val () = List.app
        (fn c => checkRgb "rgb -> cmyk -> rgb" (c, C.cmykToRgb (C.rgbToCmyk c)))
        swatches

      val _ = Harness.section "unclamped Lab conversions and inGamut"
      val out = { l = 50.0, a = 100.0, b = 0.0 } : C.lab
      val raw = C.fromLabUnclamped out
      val () = Harness.check "Lab (50, 100, 0) is outside sRGB" (not (C.inGamut raw))
      val () = checkRgb "fromLab = clampRgb o fromLabUnclamped" (C.fromLab out, C.clampRgb raw)
      val () = Harness.check "the unclamped value converts back to the same Lab"
                 (C.approxLab 1E~3 (out, C.toLab raw))
      val () = checkRgb "fromLchUnclamped = fromLabUnclamped o lchToLab"
                 (raw, C.fromLchUnclamped { l = 50.0, c = 100.0, h = 0.0 })
      val () = List.app
        (fn c => Harness.check "in-gamut colors: unclamped agrees with fromLab"
                   (C.approxRgb 1E~9 (C.fromLab (C.toLab c), C.clampRgb (C.fromLabUnclamped (C.toLab c)))
                    andalso C.approxRgb 1E~5 (c, C.fromLabUnclamped (C.toLab c))))
        swatches
      val nan = Real.posInf - Real.posInf
      val () = Harness.check "inGamut: corners and interior"
                 (C.inGamut (rgb (0.0, 0.0, 0.0)) andalso C.inGamut (rgb (1.0, 1.0, 1.0))
                  andalso C.inGamut (rgb (0.2, 0.4, 0.6)))
      val () = Harness.check "inGamut: just above 1" (not (C.inGamut (rgb (1.0000001, 0.5, 0.5))))
      val () = Harness.check "inGamut: just below 0" (not (C.inGamut (rgb (0.5, ~0.0000001, 0.5))))
      val () = Harness.check "inGamut: blue out" (not (C.inGamut (rgb (0.5, 0.5, 1.5))))
      val () = Harness.check "inGamut: NaN is out" (not (C.inGamut (rgb (nan, 0.5, 0.5))))
      val () = Harness.check "inGamut: infinity is out" (not (C.inGamut (rgb (0.5, Real.posInf, 0.5))))

      val _ = Harness.section "gamutMap (CSS Color 4 chroma reduction)"
      val () = List.app
        (fn c => Harness.check "an in-gamut color maps to itself"
                   (C.approxRgb 1E~4 (c, C.gamutMap (C.toLch c))))
        swatches
      val () = Harness.check "in-gamut input is returned unclamped, as fromLchUnclamped gives it"
                 (let val l = { l = 60.0, c = 30.0, h = 200.0 } : C.lch
                  in C.inGamut (C.fromLchUnclamped l)
                     andalso C.approxRgb 0.0 (C.fromLchUnclamped l, C.gamutMap l) end)
      (* out-of-gamut LCh colors at several hues *)
      val wild = List.map (fn h => { l = 50.0, c = 130.0, h = h } : C.lch)
                   [0.0, 40.0, 90.0, 140.0, 200.0, 260.0, 310.0]
               @ [ { l = 90.0, c = 100.0, h = 300.0 }, { l = 15.0, c = 90.0, h = 120.0 }
                 , { l = 75.0, c = 150.0, h = 30.0 } ]
      fun okOf (l : C.lch) = C.toOklch (C.fromLchUnclamped l)
      val () = List.app
        (fn l => Harness.check "source is really out of gamut" (not (C.inGamut (C.fromLchUnclamped l))))
        wild
      val () = List.app
        (fn l => Harness.check "result is in gamut" (C.inGamut (C.gamutMap l)))
        wild
      val () = List.app
        (fn l =>
           let val src = okOf l and dst = C.toOklch (C.gamutMap l)
           in Harness.check "Oklch lightness moves by less than 0.03"
                (Real.abs (#l src - #l dst) < 0.03)
           end)
        wild
      val () = List.app
        (fn l =>
           let val src = okOf l and dst = C.toOklch (C.gamutMap l)
           in Harness.check "Oklch hue moves by less than 6 degrees"
                (hueDist (#h src, #h dst) < 6.0)
           end)
        wild
      val () = List.app
        (fn l =>
           let val src = okOf l and dst = C.toOklch (C.gamutMap l)
           in Harness.check "chroma is reduced, not raised" (#c dst < #c src) end)
        wild
      (* the point of the exercise: the hard clamp shifts hue and lightness more *)
      val l0 = { l = 50.0, c = 100.0, h = 0.0 } : C.lch
      val src0 = okOf l0
      val mapped = C.toOklch (C.gamutMap l0)
      val clipped = C.toOklch (C.fromLch l0)
      val () = Harness.check "gamutMap keeps the hue better than fromLch's clamp"
                 (hueDist (#h src0, #h mapped) < hueDist (#h src0, #h clipped))
      val () = Harness.check "gamutMap keeps the lightness better than fromLch's clamp"
                 (Real.abs (#l src0 - #l mapped) < Real.abs (#l src0 - #l clipped))
      val () = checkRgb "lightness above the white point maps to white"
                 (rgb (1.0, 1.0, 1.0), C.gamutMap { l = 150.0, c = 20.0, h = 10.0 })
      val () = checkRgb "negative lightness maps to black"
                 (rgb (0.0, 0.0, 0.0), C.gamutMap { l = ~10.0, c = 20.0, h = 10.0 })
      val () = Harness.check "infinite chroma terminates in gamut"
                 (C.inGamut (C.gamutMap { l = 50.0, c = Real.posInf, h = 10.0 }))
      val () = Harness.check "huge chroma terminates in gamut"
                 (C.inGamut (C.gamutMap { l = 50.0, c = 1E300, h = 10.0 }))
      val () = Harness.check "NaN chroma terminates in gamut"
                 (C.inGamut (C.gamutMap { l = 50.0, c = nan, h = 10.0 }))
      val () = Harness.check "NaN lightness terminates in gamut"
                 (C.inGamut (C.gamutMap { l = nan, c = 20.0, h = 10.0 }))
    in
      ()
    end
end
