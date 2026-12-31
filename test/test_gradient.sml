(* test_gradient.sml -- mixIn, gradient and samples *)

structure GradientTests =
struct
  structure C = Color
  open Support

  val red   = rgba (1.0, 0.0, 0.0, 1.0)
  val green = rgba (0.0, 1.0, 0.0, 1.0)
  val blue  = rgba (0.0, 0.0, 1.0, 1.0)
  val white = rgba (1.0, 1.0, 1.0, 1.0)
  val black = rgba (0.0, 0.0, 0.0, 1.0)
  val clear = rgba (0.0, 0.0, 0.0, 0.0)
  val spaces =
    [ (C.Srgb, "Srgb"), (C.LinearSrgb, "LinearSrgb"), (C.Hsl, "Hsl"), (C.Hsv, "Hsv")
    , (C.Lab, "Lab"), (C.Lch, "Lch"), (C.Oklab, "Oklab"), (C.Oklch, "Oklch") ]
  val arcs = [C.Shorter, C.Longer, C.Increasing, C.Decreasing]
  fun same (a : C.rgba, b : C.rgba) =
    Real.== (#r a, #r b) andalso Real.== (#g a, #g b)
    andalso Real.== (#b a, #b b) andalso Real.== (#a a, #a b)
  fun hsl (h, s, l) = C.rgbToRgba 1.0 (C.hslToRgb { h = h, s = s, l = l })
  fun hueDist (a, b) =
    let val d = Real.abs (a - b) in if d > 180.0 then 360.0 - d else d end

  fun run () =
    let
      val _ = Harness.section "mixIn: rectangular spaces"
      val () = checkRgba "Srgb midpoint of black and white" (rgba (0.5, 0.5, 0.5, 1.0), C.mixIn C.Srgb C.Shorter (black, white, 0.5))
      val () = checkRgba "Srgb agrees with mix on opaque colors"
                 (C.mix (red, blue, 0.3), C.mixIn C.Srgb C.Shorter (red, blue, 0.3))
      val lin = C.linearToSrgb 0.5
      val () = checkRgba "LinearSrgb midpoint of black and white is linear 0.5"
                 (rgba (lin, lin, lin, 1.0), C.mixIn C.LinearSrgb C.Shorter (black, white, 0.5))
      val labMid = C.toLab (C.rgbaToRgb (C.mixIn C.Lab C.Shorter (black, white, 0.5)))
      val () = Harness.check "Lab midpoint of black and white has L* = 50"
                 (Real.abs (#l labMid - 50.0) < 1E~3 andalso Real.abs (#a labMid) < 1E~3
                  andalso Real.abs (#b labMid) < 1E~3)
      val okMid = C.toOklab (C.rgbaToRgb (C.mixIn C.Oklab C.Shorter (red, blue, 0.5)))
      val okR = C.toOklab (rgb (1.0, 0.0, 0.0)) and okB = C.toOklab (rgb (0.0, 0.0, 1.0))
      val () = Harness.check "Oklab midpoint of red and blue is the Oklab average"
                 (C.approxLab 1E~6
                    ({ l = (#l okR + #l okB) / 2.0, a = (#a okR + #a okB) / 2.0,
                       b = (#b okR + #b okB) / 2.0 }, okMid))
      val () = List.app
        (fn arc => checkRgba "the arc is ignored in a rectangular space"
                     (C.mixIn C.Oklab C.Shorter (red, blue, 0.3), C.mixIn C.Oklab arc (red, blue, 0.3)))
        arcs

      val _ = Harness.section "mixIn: endpoints, clamping, identity"
      val p = rgba (0.123, 0.456, 0.789, 0.6)
      val q = rgba (0.9, 0.1, 0.3, 0.2)
      val nan = Real.posInf - Real.posInf
      val () = List.app
        (fn (sp, name) =>
           ( Harness.check (name ^ ": t = 0 returns the first color as is") (same (p, C.mixIn sp C.Shorter (p, q, 0.0)))
           ; Harness.check (name ^ ": t = 1 returns the second color as is") (same (q, C.mixIn sp C.Shorter (p, q, 1.0)))
           ; Harness.check (name ^ ": t is clamped")
               (same (p, C.mixIn sp C.Shorter (p, q, ~2.0)) andalso same (q, C.mixIn sp C.Shorter (p, q, 2.0))
                andalso same (p, C.mixIn sp C.Shorter (p, q, nan)))
           ; Harness.check (name ^ ": a color mixed with itself is itself")
               (C.approx 1E~5 (p, C.mixIn sp C.Shorter (p, p, 0.37)))
           ; checkClose (name ^ ": alpha is interpolated linearly") (0.5, #a (C.mixIn sp C.Shorter (p, q, 0.25))) ))
        spaces

      val _ = Harness.section "mixIn: premultiplied alpha"
      val () = List.app
        (fn (sp, name) =>
           Harness.check (name ^ ": red to transparent black at 0.5 is half-alpha red")
             (C.approx 1E~5 (rgba (1.0, 0.0, 0.0, 0.5), C.mixIn sp C.Shorter (red, clear, 0.5))))
        spaces
      val () = List.app
        (fn (sp, name) =>
           checkRgba (name ^ ": two transparent colors give transparent black")
             (clear, C.mixIn sp C.Shorter (rgba (1.0, 0.0, 0.0, 0.0), rgba (0.0, 1.0, 0.0, 0.0), 0.5)))
        spaces
      val () = checkRgba "Srgb: color is weighted by alpha"
                 (rgba (0.25, 0.0, 0.75, 0.4),
                  C.mixIn C.Srgb C.Shorter (rgba (1.0, 0.0, 0.0, 0.2), rgba (0.0, 0.0, 1.0, 0.6), 0.5))
      val () = checkRgba "Srgb agrees with mixPremul"
                 (C.mixPremul (p, q, 0.3), C.mixIn C.Srgb C.Shorter (p, q, 0.3))

      val _ = Harness.section "mixIn: hue arcs (HSL hues 30 and 330)"
      val h30 = hsl (30.0, 1.0, 0.5) and h330 = hsl (330.0, 1.0, 0.5)
      val cyan = rgba (0.0, 1.0, 1.0, 1.0)
      val () = checkRgba "shorter passes through 0 (red)" (red, C.mixIn C.Hsl C.Shorter (h30, h330, 0.5))
      val () = checkRgba "longer passes through 180 (cyan)" (cyan, C.mixIn C.Hsl C.Longer (h30, h330, 0.5))
      val () = checkRgba "increasing 30 -> 330 passes through 180" (cyan, C.mixIn C.Hsl C.Increasing (h30, h330, 0.5))
      val () = checkRgba "decreasing 30 -> 330 passes through 0" (red, C.mixIn C.Hsl C.Decreasing (h30, h330, 0.5))
      val () = checkRgba "increasing 330 -> 30 passes through 0" (red, C.mixIn C.Hsl C.Increasing (h330, h30, 0.5))
      val () = checkRgba "decreasing 330 -> 30 passes through 180" (cyan, C.mixIn C.Hsl C.Decreasing (h330, h30, 0.5))
      val () = checkRgba "shorter 330 -> 30 passes through 0" (red, C.mixIn C.Hsl C.Shorter (h330, h30, 0.5))
      val () = checkRgba "shorter at a quarter: hue 15"
                 (hsl (15.0, 1.0, 0.5), C.mixIn C.Hsl C.Shorter (h30, h330, 0.25))
      val () = checkRgba "longer at a quarter: hue 105"
                 (hsl (105.0, 1.0, 0.5), C.mixIn C.Hsl C.Longer (h30, h330, 0.25))
      (* hues less than 180 apart, where longer has to go the other way round *)
      val h90 = hsl (90.0, 1.0, 0.5)
      val () = checkRgba "longer 30 -> 90 at a quarter: hue 315, going down through 0"
                 (hsl (315.0, 1.0, 0.5), C.mixIn C.Hsl C.Longer (h30, h90, 0.25))
      val () = checkRgba "longer 30 -> 90 at a half: hue 240"
                 (hsl (240.0, 1.0, 0.5), C.mixIn C.Hsl C.Longer (h30, h90, 0.5))
      val () = checkRgba "longer 90 -> 30 at a quarter: hue 165, going up through 180"
                 (hsl (165.0, 1.0, 0.5), C.mixIn C.Hsl C.Longer (h90, h30, 0.25))
      val () = checkRgba "shorter 30 -> 90 at a quarter: hue 45"
                 (hsl (45.0, 1.0, 0.5), C.mixIn C.Hsl C.Shorter (h30, h90, 0.25))
      val () = checkRgba "longer between equal hues is a full turn (CSS Color 4): halfway is opposite"
                 (hsl (210.0, 1.0, 0.5), C.mixIn C.Hsl C.Longer (h30, h30, 0.5))
      val () = checkRgba "longer between equal hues at a quarter: hue 120"
                 (hsl (120.0, 1.0, 0.5), C.mixIn C.Hsl C.Longer (h30, h30, 0.25))
      val () = List.app
        (fn arc => checkRgba "the other arcs keep equal hues where they are"
                     (h30, C.mixIn C.Hsl arc (h30, h30, 0.5)))
        [C.Shorter, C.Increasing, C.Decreasing]
      val () = checkRgba "increasing 90 -> 30 at a quarter: hue 165"
                 (hsl (165.0, 1.0, 0.5), C.mixIn C.Hsl C.Increasing (h90, h30, 0.25))
      val () = checkRgba "decreasing 30 -> 90 at a quarter: hue 315"
                 (hsl (315.0, 1.0, 0.5), C.mixIn C.Hsl C.Decreasing (h30, h90, 0.25))
      val () = checkRgba "hues exactly 180 apart: shorter goes up (0 -> 180 through 90)"
                 (hsl (90.0, 1.0, 0.5), C.mixIn C.Hsl C.Shorter (red, cyan, 0.5))
      val () = checkRgba "the same arcs work in Hsv"
                 (cyan, C.mixIn C.Hsv C.Longer (h30, h330, 0.5))
      val () = checkRgba "red -> green in Hsl goes through yellow, not olive"
                 (rgba (1.0, 1.0, 0.0, 1.0), C.mixIn C.Hsl C.Shorter (red, green, 0.5))
      val () = checkRgba "whereas Srgb gives olive"
                 (rgba (0.5, 0.5, 0.0, 1.0), C.mixIn C.Srgb C.Shorter (red, green, 0.5))
      (* Oklch red (h ~29) to blue (h ~264): shorter goes down through 0 *)
      val hr = #h (C.toOklch (rgb (1.0, 0.0, 0.0))) and hb = #h (C.toOklch (rgb (0.0, 0.0, 1.0)))
      fun okHue arc = #h (C.toOklch (C.rgbaToRgb (C.mixIn C.Oklch arc (red, blue, 0.5))))
      val () = Harness.check "Oklch shorter red -> blue: hue (hr + 360 + hb) / 2"
                 (hueDist ((hr + 360.0 + hb) / 2.0, okHue C.Shorter) < 1E~3)
      val () = Harness.check "Oklch longer red -> blue: hue (hr + hb) / 2"
                 (hueDist ((hr + hb) / 2.0, okHue C.Longer) < 1E~3)
      val () = Harness.check "Oklch increasing red -> blue = longer here"
                 (hueDist (okHue C.Longer, okHue C.Increasing) < 1E~9)
      val () = Harness.check "Oklch decreasing red -> blue = shorter here"
                 (hueDist (okHue C.Shorter, okHue C.Decreasing) < 1E~9)

      val _ = Harness.section "mixIn: an achromatic endpoint takes the other's hue"
      val () = checkRgba "Hsl red -> white keeps hue 0"
                 (rgba (0.875, 0.625, 0.625, 1.0), C.mixIn C.Hsl C.Shorter (red, white, 0.5))
      val () = checkRgba "Hsl blue -> white keeps hue 240 (no detour through hue 120)"
                 (rgba (0.625, 0.625, 0.875, 1.0), C.mixIn C.Hsl C.Shorter (blue, white, 0.5))
      val () = checkRgba "Hsl white -> blue likewise"
                 (rgba (0.625, 0.625, 0.875, 1.0), C.mixIn C.Hsl C.Shorter (white, blue, 0.5))
      val () = checkRgba "Hsv black -> blue keeps hue 240"
                 (rgba (0.25, 0.25, 0.5, 1.0), C.mixIn C.Hsv C.Shorter (black, blue, 0.5))
      val () = List.app
        (fn arc => checkRgba "the arc does not spin a powerless hue"
                     (rgba (0.625, 0.625, 0.875, 1.0), C.mixIn C.Hsl arc (blue, white, 0.5)))
        arcs
      val () = List.app
        (fn (sp, name) =>
           Harness.check (name ^ ": gray to gray stays gray")
             (let val m = C.mixIn sp C.Longer (rgba (0.2, 0.2, 0.2, 1.0), rgba (0.8, 0.8, 0.8, 1.0), 0.5)
              in Real.abs (#r m - #g m) < 1E~5 andalso Real.abs (#g m - #b m) < 1E~5
                 andalso #r m > 0.2 andalso #r m < 0.8 end))
        spaces
      val grayToRed = C.toLch (C.rgbaToRgb (C.mixIn C.Lch C.Shorter (rgba (0.5, 0.5, 0.5, 1.0), red, 0.5)))
      val redLch = C.toLch (rgb (1.0, 0.0, 0.0))
      val () = Harness.check "Lch gray -> red keeps red's hue and halves its chroma"
                 (hueDist (#h redLch, #h grayToRed) < 1E~3
                  andalso Real.abs (#c grayToRed - #c redLch / 2.0) < 1E~2)
      val grayToBlue = C.toOklch (C.rgbaToRgb (C.mixIn C.Oklch C.Shorter (blue, rgba (0.5, 0.5, 0.5, 1.0), 0.5)))
      val () = Harness.check "Oklch blue -> gray keeps blue's hue and halves its chroma"
                 (hueDist (hb, #h grayToBlue) < 1E~3
                  andalso Real.abs (#c grayToBlue - #c (C.toOklch (rgb (0.0, 0.0, 1.0))) / 2.0) < 1E~4)

      val _ = Harness.section "gradient"
      val () = Harness.checkRaises "an empty stop list raises" (fn () => C.gradient C.Srgb [] 0.5)
      val () = Harness.check "and the exception is EmptyGradient"
                 ((ignore (C.gradient C.Oklab [] 0.0); false) handle C.EmptyGradient => true)
      val one = C.gradient C.Srgb [(0.3, red)]
      val () = Harness.check "one stop is constant"
                 (same (red, one 0.0) andalso same (red, one 0.3) andalso same (red, one 1.0))
      val two = C.gradient C.Srgb [(0.0, black), (1.0, white)]
      val () = checkRgba "two stops: midpoint" (rgba (0.5, 0.5, 0.5, 1.0), two 0.5)
      val () = checkRgba "two stops: quarter" (rgba (0.25, 0.25, 0.25, 1.0), two 0.25)
      val () = Harness.check "before the first stop: first color" (same (black, two (~1.0)))
      val () = Harness.check "at the first stop: first color" (same (black, two 0.0))
      val () = Harness.check "at the last stop: last color" (same (white, two 1.0))
      val () = Harness.check "after the last stop: last color" (same (white, two 2.0))
      val () = Harness.check "NaN reads as the first stop" (same (black, two nan))
      val () = Harness.check "infinities clamp to the ends"
                 (same (black, two Real.negInf) andalso same (white, two Real.posInf))
      val three = C.gradient C.Srgb [(0.0, red), (0.5, green), (1.0, blue)]
      val () = checkRgba "three stops: first segment" (rgba (0.5, 0.5, 0.0, 1.0), three 0.25)
      val () = Harness.check "three stops: exactly on the middle stop" (same (green, three 0.5))
      val () = checkRgba "three stops: second segment" (rgba (0.0, 0.5, 0.5, 1.0), three 0.75)
      val inset = C.gradient C.Srgb [(0.2, black), (0.8, white)]
      val () = checkRgba "stops need not start at 0 or end at 1" (rgba (0.5, 0.5, 0.5, 1.0), inset 0.5)
      val () = Harness.check "and clamp outside their range" (same (black, inset 0.1) andalso same (white, inset 0.9))
      val uneven = C.gradient C.Srgb [(0.0, black), (0.1, white), (1.0, black)]
      val () = checkRgba "uneven spacing" (rgba (0.5, 0.5, 0.5, 1.0), uneven 0.55)
      val hard = C.gradient C.Srgb [(0.0, red), (0.5, red), (0.5, blue), (1.0, blue)]
      val () = Harness.check "hard stop: the earlier color up to and at the position"
                 (same (red, hard 0.25) andalso same (red, hard 0.5))
      val () = Harness.check "hard stop: the later color just after it" (same (blue, hard 0.5000001))
      val () = checkRgba "the space is honored: Hsl red -> green passes through yellow"
                 (rgba (1.0, 1.0, 0.0, 1.0), C.gradient C.Hsl [(0.0, red), (1.0, green)] 0.5)
      val () = checkRgba "alpha is premultiplied along the way"
                 (rgba (1.0, 0.0, 0.0, 0.5), C.gradient C.Srgb [(0.0, red), (1.0, clear)] 0.5)

      val _ = Harness.section "samples"
      val () = Harness.checkInt "n = 0 gives nothing" (0, List.length (C.samples 0 two))
      val () = Harness.checkInt "negative n gives nothing" (0, List.length (C.samples (~3) two))
      val ident = fn (t : real) => t
      val () = Harness.check "n = 1 samples at 0" (case C.samples 1 ident of [t] => Real.== (t, 0.0) | _ => false)
      val () = Harness.check "n = 2 samples both ends"
                 (case C.samples 2 ident of [a, b] => Real.== (a, 0.0) andalso Real.== (b, 1.0) | _ => false)
      val () = Harness.check "n = 5 is 0, 1/4, 1/2, 3/4, 1 exactly"
                 (ListPair.allEq Real.== ([0.0, 0.25, 0.5, 0.75, 1.0], C.samples 5 ident))
      val () = Harness.check "n = 11: last point is exactly 1"
                 (Real.== (1.0, List.last (C.samples 11 ident)) andalso List.length (C.samples 11 ident) = 11)
      val ramp = C.samples 3 two
      val () = Harness.check "samples of a gradient: ends and middle"
                 (case ramp of
                      [a, b, c] => same (black, a) andalso C.approx eps (rgba (0.5, 0.5, 0.5, 1.0), b)
                                   andalso same (white, c)
                    | _ => false)
      val () = Harness.checkStringList "samples is generic in the result type"
                 (["0", "1", "2"], C.samples 3 (fn t => Int.toString (Real.round (t * 2.0))))
    in
      ()
    end
end
