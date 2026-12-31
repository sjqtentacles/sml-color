(* test_reference.sml -- published reference vectors and exports that the
   other suites reach only indirectly *)

structure ReferenceTests =
struct
  structure C = Color
  open Support

  fun lab (l, a, b) : C.lab = { l = l, a = a, b = b }

  (* Sharma, Wu, Dalal, "The CIEDE2000 Color-Difference Formula", Color
     Research and Application 30(1), 2005, Table 1: (Lab 1, Lab 2, dE00). *)
  val sharma =
    [ ((50.0, 2.6772, ~79.7751), (50.0, 0.0, ~82.7485), 2.0425)
    , ((50.0, 3.1571, ~77.2803), (50.0, 0.0, ~82.7485), 2.8615)
    , ((50.0, 2.8361, ~74.0200), (50.0, 0.0, ~82.7485), 3.4412)
    , ((50.0, ~1.3802, ~84.2814), (50.0, 0.0, ~82.7485), 1.0000)
    , ((50.0, ~1.1848, ~84.8006), (50.0, 0.0, ~82.7485), 1.0000)
    , ((50.0, ~0.9009, ~85.5211), (50.0, 0.0, ~82.7485), 1.0000)
    , ((50.0, 0.0, 0.0), (50.0, ~1.0, 2.0), 2.3669)
    , ((50.0, ~1.0, 2.0), (50.0, 0.0, 0.0), 2.3669)
    , ((50.0, 2.4900, ~0.0010), (50.0, ~2.4900, 0.0009), 7.1792)
    , ((50.0, 2.4900, ~0.0010), (50.0, ~2.4900, 0.0010), 7.1792)
    , ((50.0, 2.4900, ~0.0010), (50.0, ~2.4900, 0.0011), 7.2195)
    , ((50.0, 2.4900, ~0.0010), (50.0, ~2.4900, 0.0012), 7.2195)
    , ((50.0, ~0.0010, 2.4900), (50.0, 0.0009, ~2.4900), 4.8045)
    , ((50.0, ~0.0010, 2.4900), (50.0, 0.0010, ~2.4900), 4.8045)
    , ((50.0, ~0.0010, 2.4900), (50.0, 0.0011, ~2.4900), 4.7461)
    , ((50.0, 2.5, 0.0), (50.0, 0.0, ~2.5), 4.3065)
    , ((50.0, 2.5, 0.0), (73.0, 25.0, ~18.0), 27.1492)
    , ((50.0, 2.5, 0.0), (61.0, ~5.0, 29.0), 22.8977)
    , ((50.0, 2.5, 0.0), (56.0, ~27.0, ~3.0), 31.9030)
    , ((50.0, 2.5, 0.0), (58.0, 24.0, 15.0), 19.4535)
    , ((50.0, 2.5, 0.0), (50.0, 3.1736, 0.5854), 1.0000)
    , ((50.0, 2.5, 0.0), (50.0, 3.2972, 0.0), 1.0000)
    , ((50.0, 2.5, 0.0), (50.0, 1.8634, 0.5757), 1.0000)
    , ((50.0, 2.5, 0.0), (50.0, 3.2592, 0.3350), 1.0000)
    , ((60.2574, ~34.0099, 36.2677), (60.4626, ~34.1751, 39.4387), 1.2644)
    , ((63.0109, ~31.0961, ~5.8663), (62.8187, ~29.7946, ~4.0864), 1.2630)
    , ((61.2901, 3.7196, ~5.3901), (61.4292, 2.2480, ~4.9620), 1.8731)
    , ((35.0831, ~44.1164, 3.7933), (35.0232, ~40.0716, 1.5901), 1.8645)
    , ((22.7233, 20.0904, ~46.6940), (23.0331, 14.9730, ~42.5619), 2.0373)
    , ((36.4612, 47.8580, 18.3852), (36.2715, 50.5065, 21.2231), 1.4146)
    , ((90.8027, ~2.0831, 1.4410), (91.1528, ~1.6435, 0.0447), 1.4441)
    , ((90.9257, ~0.5406, ~0.9208), (88.6381, ~0.8985, ~0.7239), 1.5381)
    , ((6.7747, ~0.2908, ~2.4247), (5.8714, ~0.0985, ~2.2286), 0.6377)
    , ((2.0776, 0.0795, ~1.1350), (0.9033, ~0.0636, ~0.5514), 0.9082) ]

  fun run () =
    let
      val _ = Harness.section "CIEDE2000: Sharma et al. Table 1, all 34 pairs"
      val () = Harness.checkInt "table has 34 pairs" (34, List.length sharma)
      fun pair (i, (p, q, expected)) =
        let
          val n = Int.toString (i + 1)
          (* the table is given to 4 decimals *)
          fun near (d, e) = Real.abs (d - e) <= 1E~4
          (* In pairs 10 and 14 the two hues are exactly 180 degrees apart,
             so the last bit of atan2 decides which way the mean hue goes.
             The table's value is the one a correctly rounded atan2 gives; a
             libm that is one ulp off gives the neighbouring row's value. *)
          fun ok d =
            near (d, expected)
            orelse (i = 9 andalso near (d, 7.2195))
            orelse (i = 13 andalso near (d, 4.7461))
        in
          Harness.check ("pair " ^ n) (ok (C.deltaE2000 (lab p, lab q)));
          Harness.check ("pair " ^ n ^ " reversed") (ok (C.deltaE2000 (lab q, lab p)))
        end
      val () = List.app pair
                 (ListPair.zip (List.tabulate (List.length sharma, fn i => i), sharma))

      val _ = Harness.section "deltaE76 non-zero"
      val () = checkClose "3-4-5 triangle in L,a" (5.0, C.deltaE76 (lab (50.0, 0.0, 0.0), lab (53.0, 4.0, 0.0)))
      val () = checkClose "2-3-6 box" (7.0, C.deltaE76 (lab (10.0, ~1.0, 2.0), lab (12.0, 2.0, ~4.0)))
      val () = checkClose "L only" (100.0, C.deltaE76 (lab (0.0, 0.0, 0.0), lab (100.0, 0.0, 0.0)))
      val () = checkClose "symmetric"
                 (C.deltaE76 (lab (53.0, 4.0, 0.0), lab (50.0, 0.0, 0.0)),
                  C.deltaE76 (lab (50.0, 0.0, 0.0), lab (53.0, 4.0, 0.0)))

      val _ = Harness.section "rgbToRgba / rgbaToRgb / approxLab"
      val c = rgb (0.2, 0.4, 0.6)
      val () = checkRgba "rgbToRgba supplies alpha" (rgba (0.2, 0.4, 0.6, 0.3), C.rgbToRgba 0.3 c)
      val () = checkRgb "rgbaToRgb drops alpha" (c, C.rgbaToRgb (rgba (0.2, 0.4, 0.6, 0.3)))
      val () = checkRgb "rgbaToRgb o rgbToRgba = id" (c, C.rgbaToRgb (C.rgbToRgba 0.0 c))
      val () = Harness.check "approxLab within eps"
                 (C.approxLab 0.01 (lab (50.0, 1.0, 2.0), lab (50.005, 0.995, 2.01)))
      val () = Harness.check "approxLab: L out of eps"
                 (not (C.approxLab 0.01 (lab (50.0, 1.0, 2.0), lab (50.02, 1.0, 2.0))))
      val () = Harness.check "approxLab: a out of eps"
                 (not (C.approxLab 0.01 (lab (50.0, 1.0, 2.0), lab (50.0, 1.02, 2.0))))
      val () = Harness.check "approxLab: b out of eps"
                 (not (C.approxLab 0.01 (lab (50.0, 1.0, 2.0), lab (50.0, 1.0, 1.98))))
      val () = Harness.check "approxLab eps 0 on equal values"
                 (C.approxLab 0.0 (lab (50.0, 1.0, 2.0), lab (50.0, 1.0, 2.0)))

      val _ = Harness.section "labToLch / lchToLab"
      val p = C.labToLch (lab (50.0, 3.0, 4.0))
      val () = checkClose "chroma of (3,4) = 5" (5.0, #c p)
      val () = checkClose "hue of (3,4) = atan2(4,3)" (53.13010235415598, #h p)
      val () = checkClose "L passes through" (50.0, #l p)
      val () = checkClose "hue of +a = 0" (0.0, #h (C.labToLch (lab (50.0, 2.0, 0.0))))
      val () = checkClose "hue of +b = 90" (90.0, #h (C.labToLch (lab (50.0, 0.0, 2.0))))
      val () = checkClose "hue of -a = 180" (180.0, #h (C.labToLch (lab (50.0, ~2.0, 0.0))))
      val () = checkClose "hue of -b = 270" (270.0, #h (C.labToLch (lab (50.0, 0.0, ~2.0))))
      val q = C.lchToLab { l = 40.0, c = 10.0, h = 90.0 }
      val () = Harness.check "lchToLab h=90 -> (0, c)"
                 (C.approxLab 1E~9 (lab (40.0, 0.0, 10.0), q))
      val () = Harness.check "lchToLab h=180 -> (-c, 0)"
                 (C.approxLab 1E~9 (lab (40.0, ~10.0, 0.0), C.lchToLab { l = 40.0, c = 10.0, h = 180.0 }))
      val () = List.app
        (fn x => Harness.check "lab -> lch -> lab"
                   (C.approxLab 1E~9 (x, C.lchToLab (C.labToLch x))))
        [lab (50.0, 3.0, 4.0), lab (20.0, ~30.0, 5.0), lab (80.0, ~7.0, ~60.0),
         lab (65.0, 40.0, ~0.5)]

      val _ = Harness.section "LCh of the sRGB primaries"
      fun nearLch name ((el, ec, eh), { l, c, h } : C.lch) =
        Harness.check name
          (Real.abs (el - l) <= 0.02 andalso Real.abs (ec - c) <= 0.02
           andalso Real.abs (eh - h) <= 0.02)
      val () = nearLch "red -> (53.24, 104.55, 40.00)"
                 ((53.24, 104.55, 40.00), C.toLch (rgb (1.0, 0.0, 0.0)))
      val () = nearLch "green -> (87.74, 119.78, 136.02)"
                 ((87.74, 119.78, 136.02), C.toLch (rgb (0.0, 1.0, 0.0)))
      val () = nearLch "blue -> (32.30, 133.81, 306.29)"
                 ((32.30, 133.81, 306.29), C.toLch (rgb (0.0, 0.0, 1.0)))

      val _ = Harness.section "HSV / HSL at the six sector boundaries"
      val sectors =
        [ (0.0, rgb (1.0, 0.0, 0.0), "red"), (60.0, rgb (1.0, 1.0, 0.0), "yellow")
        , (120.0, rgb (0.0, 1.0, 0.0), "green"), (180.0, rgb (0.0, 1.0, 1.0), "cyan")
        , (240.0, rgb (0.0, 0.0, 1.0), "blue"), (300.0, rgb (1.0, 0.0, 1.0), "magenta") ]
      val () = List.app
        (fn (h, c, name) =>
           ( checkRgb ("hsvToRgb " ^ name) (c, C.hsvToRgb { h = h, s = 1.0, v = 1.0 })
           ; checkRgb ("hslToRgb " ^ name) (c, C.hslToRgb { h = h, s = 1.0, l = 0.5 })
           ; checkClose ("rgbToHsv hue of " ^ name) (h, #h (C.rgbToHsv c))
           ; checkClose ("rgbToHsl hue of " ^ name) (h, #h (C.rgbToHsl c)) ))
        sectors
      val () = checkRgb "hslToRgb l=0 is black" (rgb (0.0, 0.0, 0.0), C.hslToRgb { h = 77.0, s = 1.0, l = 0.0 })
      val () = checkRgb "hslToRgb l=1 is white" (rgb (1.0, 1.0, 1.0), C.hslToRgb { h = 77.0, s = 1.0, l = 1.0 })
      val () = checkRgb "hslToRgb s=0 is gray" (rgb (0.3, 0.3, 0.3), C.hslToRgb { h = 77.0, s = 0.0, l = 0.3 })
      val () = checkRgb "hslToRgb (30, 1, 0.5) = orange" (rgb (1.0, 0.5, 0.0), C.hslToRgb { h = 30.0, s = 1.0, l = 0.5 })
      val () = checkRgb "hslToRgb (210, 0.5, 0.4)" (rgb (0.2, 0.4, 0.6), C.hslToRgb { h = 210.0, s = 0.5, l = 0.4 })
      val () = checkRgb "hsvToRgb (210, 2/3, 0.6)" (rgb (0.2, 0.4, 0.6), C.hsvToRgb { h = 210.0, s = 2.0 / 3.0, v = 0.6 })

      val _ = Harness.section "fromLab clamps an out-of-gamut Lab"
      val out = lab (50.0, 100.0, 0.0)
      val clamped = C.fromLab out
      val () = Harness.check "every channel within [0,1]"
                 (#r clamped >= 0.0 andalso #r clamped <= 1.0 andalso
                  #g clamped >= 0.0 andalso #g clamped <= 1.0 andalso
                  #b clamped >= 0.0 andalso #b clamped <= 1.0)
      val () = checkClose "red channel saturates at 1" (1.0, #r clamped)
      val () = checkClose "green channel saturates at 0" (0.0, #g clamped)
      val () = Harness.check "the clamp moves the color: its Lab is (54.76, 84.19, 6.82)"
                 (C.deltaE76 (out, C.toLab clamped) > 10.0
                  andalso C.approxLab 0.01 (lab (54.76, 84.19, 6.82), C.toLab clamped))
      val () = checkRgb "fromLch clamps the same way"
                 (clamped, C.fromLch { l = 50.0, c = 100.0, h = 0.0 })

      val _ = Harness.section "fromHex rejections"
      fun rejects s = Harness.check ("\"" ^ s ^ "\" = NONE") (not (Option.isSome (C.fromHex s)))
      val () = List.app rejects
                 ["#", "##fff", " #fff", "#ff00 ", "#123456789", "123456789",
                  "#f", "#ff", "ff#fff", "#fff#", "#-ff", "0xff0000", "#ff 00 00"]

      val _ = Harness.section "toHex of out-of-range channels"
      val () = Harness.checkString "toHex clamps above 1 and below 0"
                 ("#ff0080ff", C.toHex (rgba (1.5, ~0.5, 0.5, 2.0)))
      val () = Harness.checkString "toHexRgb clamps"
                 ("#00ff00", C.toHexRgb (rgb (~3.0, 7.0, ~0.0)))
      val () = Harness.checkString "toHex infinities"
                 ("#ff00ff00", C.toHex (rgba (Real.posInf, Real.negInf, Real.posInf, Real.negInf)))
    in
      ()
    end
end
