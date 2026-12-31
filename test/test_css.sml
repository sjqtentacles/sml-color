(* test_css.sml -- CSS named colors, parseCss and toCss *)

structure CssTests =
struct
  structure C = Color
  open Support

  fun names () = Vector.foldr (fn ((n, _), acc) => n :: acc) [] C.namedColors
  fun samePacked (a, b) = C.pack a = C.pack b

  fun run () =
    let
      val _ = Harness.section "named color table"
      val all = names ()
      val () = Harness.checkInt "148 named colors plus transparent" (149, Vector.length C.namedColors)
      fun ascending (a :: (rest as b :: _)) = String.compare (a, b) = LESS andalso ascending rest
        | ascending _ = true
      val () = Harness.check "sorted by name, no duplicates" (ascending all)
      val () = Harness.check "names are lowercase ASCII letters"
                 (List.all (fn n => n <> "" andalso List.all Char.isLower (String.explode n)) all)
      (* spot values typed independently of the table *)
      fun hexOf name = Option.map C.toHex (C.fromName name)
      fun spot (name, hex) = Harness.checkString name (hex, Option.getOpt (hexOf name, "NONE"))
      val () = List.app spot
        [ ("red", "#ff0000ff"), ("lime", "#00ff00ff"), ("green", "#008000ff")
        , ("blue", "#0000ffff"), ("white", "#ffffffff"), ("black", "#000000ff")
        , ("rebeccapurple", "#663399ff"), ("cornflowerblue", "#6495edff")
        , ("tomato", "#ff6347ff"), ("chocolate", "#d2691eff")
        , ("lightgoldenrodyellow", "#fafad2ff"), ("darkslategrey", "#2f4f4fff")
        , ("aliceblue", "#f0f8ffff"), ("yellowgreen", "#9acd32ff")
        , ("orange", "#ffa500ff"), ("hotpink", "#ff69b4ff"), ("navy", "#000080ff")
        , ("teal", "#008080ff"), ("silver", "#c0c0c0ff"), ("gold", "#ffd700ff")
        , ("indigo", "#4b0082ff"), ("salmon", "#fa8072ff"), ("papayawhip", "#ffefd5ff")
        , ("transparent", "#00000000") ]

      val _ = Harness.section "named color table, entry by entry"
      (* The whole CSS table again, taken from a second source (Pillow's
         ImageColor.colormap, plus transparent), so a wrong digit in the
         library's table cannot pass by agreeing with itself. *)
      val reference =
        [ ("aliceblue", "#f0f8ffff"), ("antiquewhite", "#faebd7ff"), ("aqua", "#00ffffff")
        , ("aquamarine", "#7fffd4ff"), ("azure", "#f0ffffff"), ("beige", "#f5f5dcff")
        , ("bisque", "#ffe4c4ff"), ("black", "#000000ff"), ("blanchedalmond", "#ffebcdff")
        , ("blue", "#0000ffff"), ("blueviolet", "#8a2be2ff"), ("brown", "#a52a2aff")
        , ("burlywood", "#deb887ff"), ("cadetblue", "#5f9ea0ff"), ("chartreuse", "#7fff00ff")
        , ("chocolate", "#d2691eff"), ("coral", "#ff7f50ff"), ("cornflowerblue", "#6495edff")
        , ("cornsilk", "#fff8dcff"), ("crimson", "#dc143cff"), ("cyan", "#00ffffff")
        , ("darkblue", "#00008bff"), ("darkcyan", "#008b8bff"), ("darkgoldenrod", "#b8860bff")
        , ("darkgray", "#a9a9a9ff"), ("darkgreen", "#006400ff"), ("darkgrey", "#a9a9a9ff")
        , ("darkkhaki", "#bdb76bff"), ("darkmagenta", "#8b008bff"), ("darkolivegreen", "#556b2fff")
        , ("darkorange", "#ff8c00ff"), ("darkorchid", "#9932ccff"), ("darkred", "#8b0000ff")
        , ("darksalmon", "#e9967aff"), ("darkseagreen", "#8fbc8fff"), ("darkslateblue", "#483d8bff")
        , ("darkslategray", "#2f4f4fff"), ("darkslategrey", "#2f4f4fff"), ("darkturquoise", "#00ced1ff")
        , ("darkviolet", "#9400d3ff"), ("deeppink", "#ff1493ff"), ("deepskyblue", "#00bfffff")
        , ("dimgray", "#696969ff"), ("dimgrey", "#696969ff"), ("dodgerblue", "#1e90ffff")
        , ("firebrick", "#b22222ff"), ("floralwhite", "#fffaf0ff"), ("forestgreen", "#228b22ff")
        , ("fuchsia", "#ff00ffff"), ("gainsboro", "#dcdcdcff"), ("ghostwhite", "#f8f8ffff")
        , ("gold", "#ffd700ff"), ("goldenrod", "#daa520ff"), ("gray", "#808080ff")
        , ("green", "#008000ff"), ("greenyellow", "#adff2fff"), ("grey", "#808080ff")
        , ("honeydew", "#f0fff0ff"), ("hotpink", "#ff69b4ff"), ("indianred", "#cd5c5cff")
        , ("indigo", "#4b0082ff"), ("ivory", "#fffff0ff"), ("khaki", "#f0e68cff")
        , ("lavender", "#e6e6faff"), ("lavenderblush", "#fff0f5ff"), ("lawngreen", "#7cfc00ff")
        , ("lemonchiffon", "#fffacdff"), ("lightblue", "#add8e6ff"), ("lightcoral", "#f08080ff")
        , ("lightcyan", "#e0ffffff"), ("lightgoldenrodyellow", "#fafad2ff"), ("lightgray", "#d3d3d3ff")
        , ("lightgreen", "#90ee90ff"), ("lightgrey", "#d3d3d3ff"), ("lightpink", "#ffb6c1ff")
        , ("lightsalmon", "#ffa07aff"), ("lightseagreen", "#20b2aaff"), ("lightskyblue", "#87cefaff")
        , ("lightslategray", "#778899ff"), ("lightslategrey", "#778899ff"), ("lightsteelblue", "#b0c4deff")
        , ("lightyellow", "#ffffe0ff"), ("lime", "#00ff00ff"), ("limegreen", "#32cd32ff")
        , ("linen", "#faf0e6ff"), ("magenta", "#ff00ffff"), ("maroon", "#800000ff")
        , ("mediumaquamarine", "#66cdaaff"), ("mediumblue", "#0000cdff"), ("mediumorchid", "#ba55d3ff")
        , ("mediumpurple", "#9370dbff"), ("mediumseagreen", "#3cb371ff"), ("mediumslateblue", "#7b68eeff")
        , ("mediumspringgreen", "#00fa9aff"), ("mediumturquoise", "#48d1ccff"), ("mediumvioletred", "#c71585ff")
        , ("midnightblue", "#191970ff"), ("mintcream", "#f5fffaff"), ("mistyrose", "#ffe4e1ff")
        , ("moccasin", "#ffe4b5ff"), ("navajowhite", "#ffdeadff"), ("navy", "#000080ff")
        , ("oldlace", "#fdf5e6ff"), ("olive", "#808000ff"), ("olivedrab", "#6b8e23ff")
        , ("orange", "#ffa500ff"), ("orangered", "#ff4500ff"), ("orchid", "#da70d6ff")
        , ("palegoldenrod", "#eee8aaff"), ("palegreen", "#98fb98ff"), ("paleturquoise", "#afeeeeff")
        , ("palevioletred", "#db7093ff"), ("papayawhip", "#ffefd5ff"), ("peachpuff", "#ffdab9ff")
        , ("peru", "#cd853fff"), ("pink", "#ffc0cbff"), ("plum", "#dda0ddff")
        , ("powderblue", "#b0e0e6ff"), ("purple", "#800080ff"), ("rebeccapurple", "#663399ff")
        , ("red", "#ff0000ff"), ("rosybrown", "#bc8f8fff"), ("royalblue", "#4169e1ff")
        , ("saddlebrown", "#8b4513ff"), ("salmon", "#fa8072ff"), ("sandybrown", "#f4a460ff")
        , ("seagreen", "#2e8b57ff"), ("seashell", "#fff5eeff"), ("sienna", "#a0522dff")
        , ("silver", "#c0c0c0ff"), ("skyblue", "#87ceebff"), ("slateblue", "#6a5acdff")
        , ("slategray", "#708090ff"), ("slategrey", "#708090ff"), ("snow", "#fffafaff")
        , ("springgreen", "#00ff7fff"), ("steelblue", "#4682b4ff"), ("tan", "#d2b48cff")
        , ("teal", "#008080ff"), ("thistle", "#d8bfd8ff"), ("tomato", "#ff6347ff")
        , ("transparent", "#00000000"), ("turquoise", "#40e0d0ff"), ("violet", "#ee82eeff")
        , ("wheat", "#f5deb3ff"), ("white", "#ffffffff"), ("whitesmoke", "#f5f5f5ff")
        , ("yellow", "#ffff00ff"), ("yellowgreen", "#9acd32ff") ]
      val () = Harness.checkInt "reference has 149 entries" (149, List.length reference)
      val () = Harness.checkStringList "same names, same order" (List.map #1 reference, all)
      val wrong = List.filter (fn (name, hex) => hexOf name <> SOME hex) reference
      val () = Harness.checkStringList "every entry has the reference value" ([], List.map #1 wrong)

      val _ = Harness.section "fromName"
      val () = Harness.check "every table entry is found, with the table's color"
                 (Vector.all (fn (n, c) => case C.fromName n of SOME c' => samePacked (c, c') | NONE => false)
                    C.namedColors)
      val () = Harness.check "every name round-trips through toHex / fromHex"
                 (List.all
                    (fn n => case C.fromName n of
                                 SOME c => (case C.fromHex (C.toHex c) of
                                                SOME c' => samePacked (c, c') andalso C.approx 0.0 (c, c')
                                              | NONE => false)
                               | NONE => false)
                    all)
      val () = Harness.check "every name is found in upper case too"
                 (List.all (fn n => Option.isSome (C.fromName (String.map Char.toUpper n))) all)
      val () = spot ("ReD", "#ff0000ff")
      val () = spot ("RebeccaPurple", "#663399ff")
      val () = List.app
        (fn s => Harness.check ("\"" ^ s ^ "\" = NONE") (not (Option.isSome (C.fromName s))))
        ["", "notacolor", " red", "red ", "re", "redd", "#ff0000", "a", "zzz", "yellowgreen2", "grey50"]

      val _ = Harness.section "toName"
      fun nameOf c = Option.getOpt (C.toName c, "NONE")
      val () = Harness.checkString "red" ("red", nameOf (rgba (1.0, 0.0, 0.0, 1.0)))
      val () = Harness.checkString "white" ("white", nameOf (rgba (1.0, 1.0, 1.0, 1.0)))
      val () = Harness.checkString "transparent" ("transparent", nameOf (rgba (0.0, 0.0, 0.0, 0.0)))
      val () = Harness.checkString "matching is on 8-bit channels"
                 ("red", nameOf (rgba (0.999, 0.001, 0.0, 0.999)))
      val () = Harness.checkString "one step off red has no name" ("NONE", nameOf (C.unpack 0wxFF0001FF))
      val () = Harness.checkString "half-transparent red has no name" ("NONE", nameOf (rgba (1.0, 0.0, 0.0, 0.5)))
      val () = Harness.checkString "transparent red is not \"transparent\"" ("NONE", nameOf (rgba (1.0, 0.0, 0.0, 0.0)))
      val aliases =
        [ ("cyan", "aqua"), ("magenta", "fuchsia"), ("grey", "gray"), ("darkgrey", "darkgray")
        , ("darkslategrey", "darkslategray"), ("dimgrey", "dimgray"), ("lightgrey", "lightgray")
        , ("lightslategrey", "lightslategray"), ("slategrey", "slategray") ]
      val () = List.app
        (fn (alias, canon) =>
           Harness.checkString (alias ^ " reads back as " ^ canon)
             (canon, nameOf (valOf (C.fromName alias))))
        aliases
      val () = Harness.check "every other name reads back as itself"
                 (List.all
                    (fn n => List.exists (fn (a, _) => a = n) aliases
                             orelse C.toName (valOf (C.fromName n)) = SOME n)
                    all)

      val _ = Harness.section "parseCss: accepted forms"
      val red = rgba (1.0, 0.0, 0.0, 1.0)
      val halfRed = rgba (1.0, 0.0, 0.0, 0.5)
      fun parses (s, expected) =
        Harness.check s (case C.parseCss s of SOME c => C.approx 1E~9 (expected, c) | NONE => false)
      val () = List.app parses
        [ ("#f00", red), ("#FF0000", red), ("#ff0000ff", red), ("#f00f", red)
        , ("red", red), ("  red  ", red), ("RED", red), ("\tRed\n", red)
        , ("rgb(255, 0, 0)", red), ("rgb(255,0,0)", red), ("RGB( 255 , 0 , 0 )", red)
        , ("  rgb(255, 0, 0)  ", red)
        , ("rgba(255, 0, 0, 0.5)", halfRed), ("rgba(255, 0, 0, .5)", halfRed)
        , ("rgba(255, 0, 0, 50%)", halfRed), ("rgb(255, 0, 0, 0.5)", halfRed)
        , ("rgba(255, 0, 0)", red), ("rgba(255, 0, 0, 1)", red)
        , ("rgb(100%, 0%, 0%)", red), ("rgba(100%, 0%, 0%, 50%)", halfRed)
        , ("rgb(50%, 25%, 12.5%)", rgba (0.5, 0.25, 0.125, 1.0))
        , ("rgb(51, 102, 153)", rgba (0.2, 0.4, 0.6, 1.0))
        , ("rgb(+255, 0, 0)", red), ("rgb(2.55e2, 0, 0)", red), ("rgb(2550E-1, 0e0, 0)", red)
        , ("rgb(127.5, 0, 0)", rgba (0.5, 0.0, 0.0, 1.0))
        , ("hsl(0, 100%, 50%)", red), ("hsl(120, 100%, 50%)", rgba (0.0, 1.0, 0.0, 1.0))
        , ("hsla(240, 100%, 50%, .25)", rgba (0.0, 0.0, 1.0, 0.25))
        , ("hsl(240, 100%, 50%, 25%)", rgba (0.0, 0.0, 1.0, 0.25))
        , ("HSL(210, 50%, 40%)", rgba (0.2, 0.4, 0.6, 1.0))
        , ("hsl(-120, 100%, 50%)", rgba (0.0, 0.0, 1.0, 1.0))
        , ("hsl(480, 100%, 50%)", rgba (0.0, 1.0, 0.0, 1.0))
        , ("hsl(0, 0%, 50%)", rgba (0.5, 0.5, 0.5, 1.0))
        , ("hsl(30.5, 0%, 100%)", rgba (1.0, 1.0, 1.0, 1.0))
        , ("transparent", rgba (0.0, 0.0, 0.0, 0.0)), ("Transparent", rgba (0.0, 0.0, 0.0, 0.0))
        , ("rebeccapurple", rgba (0.4, 0.2, 0.6, 1.0)) ]

      val _ = Harness.section "parseCss: clamping"
      val () = List.app parses
        [ ("rgb(300, -20, 127.5)", rgba (1.0, 0.0, 0.5, 1.0))
        , ("rgb(150%, -5%, 50%)", rgba (1.0, 0.0, 0.5, 1.0))
        , ("rgba(0, 0, 0, 7)", rgba (0.0, 0.0, 0.0, 1.0))
        , ("rgba(0, 0, 0, -1)", rgba (0.0, 0.0, 0.0, 0.0))
        , ("rgba(0, 0, 0, 250%)", rgba (0.0, 0.0, 0.0, 1.0))
        , ("hsl(0, 250%, 50%)", red), ("hsl(0, 100%, 150%)", rgba (1.0, 1.0, 1.0, 1.0))
        , ("hsl(0, -50%, 50%)", rgba (0.5, 0.5, 0.5, 1.0))
        , ("rgb(1e999999999999999999999, 0, 0)", red)
        , ("rgb(1e-999999999999999999999, 0, 0)", rgba (0.0, 0.0, 0.0, 1.0)) ]

      val _ = Harness.section "parseCss: rejections"
      val () = List.app
        (fn s => Harness.check ("\"" ^ s ^ "\" = NONE") (not (Option.isSome (C.parseCss s))))
        [ "", "   ", "f00", "ff0000", "#ff", "#ggg", "# f00", "notacolor"
        , "rgb(255, 0)", "rgb(255, 0, 0, 1, 1)", "rgb()", "rgb(,,)", "rgb(255,,0)"
        , "rgb(255 0 0)", "rgb (255, 0, 0)", "rgb(255, 0, 0", "rgb 255, 0, 0)", "rgb(255, 0, 0)x", "rgb((255, 0, 0))"
        , "rgb(255, 0, 0))", "rgb(100%, 0, 0)", "rgb(255, 0%, 0)"
        , "rgb(a, 0, 0)", "rgb(1., 0, 0)", "rgb(., 0, 0)", "rgb(1e, 0, 0)", "rgb(1e+, 0, 0)"
        , "rgb(--1, 0, 0)", "rgb(~1, 0, 0)", "rgb(1 %, 0%, 0%)", "rgb(0x10, 0, 0)"
        , "rgb(255, 0, 0, a)", "rgb(255, 0, 0, )", "rgb(1 2, 0, 0)"
        , "hsl(120, 100, 50)", "hsl(50%, 100%, 50%)", "hsl(120, 100%)", "hsl(120deg, 100%, 50%)"
        , "foo(1, 2, 3)", "(1, 2, 3)", "hwb(0, 0%, 0%)", "red()", "red blue" ]

      val _ = Harness.section "toCss"
      val () = Harness.checkString "opaque" ("rgb(255, 0, 0)", C.toCss red)
      val () = Harness.checkString "opaque (51, 102, 153)" ("rgb(51, 102, 153)", C.toCss (rgba (0.2, 0.4, 0.6, 1.0)))
      val () = Harness.checkString "alpha 0.5 (byte 128)" ("rgba(255, 0, 0, 0.5)", C.toCss halfRed)
      val () = Harness.checkString "transparent" ("rgba(0, 0, 0, 0)", C.toCss (rgba (0.0, 0.0, 0.0, 0.0)))
      val () = Harness.checkString "alpha byte 0x33 = 0.2" ("rgba(0, 0, 0, 0.2)", C.toCss (C.unpack 0wx00000033))
      val () = Harness.checkString "alpha byte 0xCC = 0.8" ("rgba(0, 0, 0, 0.8)", C.toCss (C.unpack 0wx000000CC))
      val () = Harness.checkString "alpha byte 0x40 = 0.25" ("rgba(0, 0, 0, 0.25)", C.toCss (C.unpack 0wx00000040))
      val () = Harness.checkString "alpha byte 1 needs three decimals" ("rgba(0, 0, 0, 0.004)", C.toCss (C.unpack 0wx00000001))
      val () = Harness.checkString "alpha byte 254 needs three decimals" ("rgba(0, 0, 0, 0.996)", C.toCss (C.unpack 0wx000000FE))
      val () = Harness.checkString "alpha byte 0x80 on #12345680" ("rgba(18, 52, 86, 0.5)", C.toCss (C.unpack 0wx12345680))
      val () = Harness.checkString "out-of-range channels are clamped"
                 ("rgb(255, 0, 128)", C.toCss (rgba (2.0, ~1.0, 0.5, 9.0)))
      val nan = Real.posInf - Real.posInf
      val () = Harness.checkString "NaN channels count as 0"
                 ("rgba(0, 255, 0, 0)", C.toCss (rgba (nan, 1.0, nan, nan)) handle _ => "raised")
      val () = Harness.check "no SML tilde ever appears"
                 (not (List.exists (fn c => c = #"~") (String.explode (C.toCss (rgba (~1.0, ~0.5, ~0.0, ~1.0))))))

      val _ = Harness.section "toCss alpha next to the ties 0.3 * 255 and 0.7 * 255"
      fun alphaCss a = C.toCss (C.fromInts (0, 0, 0, a))
      val () = Harness.checkString "byte 76 is not printed as 0.3" ("rgba(0, 0, 0, 0.298)", alphaCss 76)
      val () = Harness.checkString "byte 77" ("rgba(0, 0, 0, 0.302)", alphaCss 77)
      val () = Harness.checkString "byte 178 is not printed as 0.7" ("rgba(0, 0, 0, 0.698)", alphaCss 178)
      val () = Harness.checkString "byte 179" ("rgba(0, 0, 0, 0.702)", alphaCss 179)
      val () = Harness.checkString "byte 51 still takes one decimal" ("rgba(0, 0, 0, 0.2)", alphaCss 51)
      val () = Harness.checkString "byte 153 still takes one decimal" ("rgba(0, 0, 0, 0.6)", alphaCss 153)
      (* An independent reader: the printed alpha as an exact fraction k/den,
         converted to a byte with integer arithmetic, rounding a tie up (as
         browsers do) and to even (as parseCss does). Both must give the byte
         back. *)
      fun alphaBytes a =
        let
          val s = alphaCss a
          val body = String.substring (s, 5, String.size s - 6)          (* inside rgba( ) *)
          val text = List.last (String.tokens (fn c => c = #"," orelse c = #" ") body)
          val (whole, frac) =
            case String.fields (fn c => c = #".") text of
                [w] => (w, "")
              | [w, f] => (w, f)
              | _ => ("9", "9")
          val den = List.foldl (fn (_, d) => d * 10) 1 (String.explode frac)
          val k = valOf (Int.fromString whole) * den + (if frac = "" then 0 else valOf (Int.fromString frac))
          val up = (2 * k * 255 + den) div (2 * den)
          val q = (k * 255) div den
          val r2 = 2 * ((k * 255) mod den)
          val even = if r2 > den orelse (r2 = den andalso q mod 2 = 1) then q + 1 else q
        in
          (up, even, String.size frac)
        end
      val allBytes = List.tabulate (255, fn i => i)                       (* 255 prints rgb() *)
      val () = Harness.checkIntList "every alpha byte reads back, ties rounded up"
                 (allBytes, List.map (#1 o alphaBytes) allBytes)
      val () = Harness.checkIntList "every alpha byte reads back, ties rounded to even"
                 (allBytes, List.map (#2 o alphaBytes) allBytes)
      val () = Harness.check "never more than three decimals"
                 (List.all (fn a => #3 (alphaBytes a) <= 3) allBytes)
      val () = Harness.checkIntList "the bytes that take one decimal"
                 ([0, 26, 51, 102, 128, 153, 204, 230],
                  List.filter (fn a => #3 (alphaBytes a) <= 1) allBytes)

      val _ = Harness.section "parseCss: very long numbers"
      fun rep (n, c) = CharVector.tabulate (n, fn _ => c)
      val () = List.app parses
        [ ("hsl(120." ^ rep (320, #"0") ^ ", 100%, 50%)", rgba (0.0, 1.0, 0.0, 1.0))
        , ("rgba(255, 0, 0, 0.5" ^ rep (320, #"0") ^ ")", halfRed)
        , ("rgb(0." ^ rep (320, #"9") ^ ", 0, 0)", rgba (1.0 / 255.0, 0.0, 0.0, 1.0))
        , ("rgb(" ^ rep (320, #"0") ^ "255, 0, 0)", red)
        , ("rgb(255" ^ rep (320, #"0") ^ "e-320, 0, 0)", red)
        , ("rgb(0." ^ rep (320, #"0") ^ "255e323, 0, 0)", red)
        , ("rgb(255." ^ rep (2000, #"4") ^ ", 0, 0)", red)
        , ("rgb(1" ^ rep (400, #"0") ^ ", 0, 0)", red)
        , ("rgba(0, 0, 0, 0." ^ rep (400, #"0") ^ "1)", rgba (0.0, 0.0, 0.0, 0.0))
        , ("hsl(12345678901234567890123e-20, 100%, 50%)",
           C.rgbToRgba 1.0 (C.hslToRgb { h = 123.45678901234568, s = 1.0, l = 0.5 })) ]

      val _ = Harness.section "toCss / parseCss round-trip"
      val () = Harness.check "every named color"
                 (Vector.all (fn (_, c) => case C.parseCss (C.toCss c) of
                                               SOME c' => samePacked (c, c')
                                             | NONE => false)
                    C.namedColors)
      val () = Harness.check "all 256 alpha bytes survive"
                 (List.all
                    (fn a =>
                       let val c = C.fromInts (18, 52, 86, a)
                       in case C.parseCss (C.toCss c) of
                              SOME c' => samePacked (c, c')
                            | NONE => false
                       end)
                    (List.tabulate (256, fn i => i)))
      val () = Harness.check "all 256 values of each color channel survive"
                 (List.all
                    (fn v =>
                       let val c = C.fromInts (v, 255 - v, (v * 7) mod 256, 255)
                       in case C.parseCss (C.toCss c) of
                              SOME c' => samePacked (c, c')
                            | NONE => false
                       end)
                    (List.tabulate (256, fn i => i)))
    in
      ()
    end
end
