module FSharp.Math.Tests.ScaleTests

open System
open FSharp.Math
open FsCheck
open FSharp.Math.Tests.Generators

let private test name f =
    try Check.One(fsCheckConfig, f); printfn "  PASS  %s" name
    with e -> printfn "  FAIL  %s\n         %s" name e.Message

let private warps = [ Warp.Linear; Warp.Log; Warp.Symlog 2.0; Warp.Power 0.5 ]

/// A value of the domain 1..1000 from any two bytes.
let private value (n: uint16) : float = 1.0 + float n % 999.0

let run () =
    printfn "-- Scale properties --"

    test "a value goes to its pixel and back on every warp, on a range that runs either way" (fun (n: uint16) ->
        let v = value n
        warps |> List.forall (fun w ->
            [ Scale.create w 1.0 1000.0 10.0f 810.0f; Scale.create w 1.0 1000.0 600.0f 0.0f ]
            |> List.forall (fun s -> abs (Scale.invert s (Scale.map s v) - v) < 1.0e-3 * v + 1.0e-3)))

    test "every warp keeps the order of values" (fun (a: uint16, b: uint16) ->
        let lo, hi = min (value a) (value b), max (value a) (value b)
        warps |> List.forall (fun w -> let s = Scale.create w 1.0 1000.0 0.0f 500.0f in Scale.map s lo <= Scale.map s hi))

    test "the ends of the domain are the ends of the range" (fun () ->
        warps |> List.forall (fun w ->
            let s = Scale.create w 1.0 1000.0 20.0f 320.0f
            abs (Scale.map s 1.0 - 20.0f) < 1.0e-3f && abs (Scale.map s 1000.0 - 320.0f) < 1.0e-3f))

    test "a span is where a box starts and how long it is, whichever end is named first" (fun (a: uint16, b: uint16) ->
        let s = Scale.create Warp.Log 1.0 1000.0 300.0f 0.0f
        let struct (at, len) = Scale.span s (value a) (value b)
        let struct (at', len') = Scale.span s (value b) (value a)
        at = at' && len = len' && len >= 0.0f && at = min (Scale.map s (value a)) (Scale.map s (value b)))

    test "a log scale has no place for what is not above zero; symlog has" (fun () ->
        let log = Scale.create Warp.Log 1.0 100.0 0.0f 100.0f
        let sym = Scale.create (Warp.Symlog 1.0) -100.0 100.0 0.0f 100.0f
        Single.IsNaN(Scale.map log 0.0) && Scale.map sym 0.0 = 50.0f && abs (Scale.invert sym (Scale.map sym -40.0) + 40.0) < 1.0e-3)

    // limits far enough out that they are not met
    let open' = (Double.NegativeInfinity, Double.PositiveInfinity)
    let views = [ for w in warps do yield Scale.create w 10.0 500.0 10.0f 810.0f; yield Scale.create w 10.0 500.0 600.0f 0.0f ]
    test "zoom keeps the anchor at its pixel on every warp" (fun (n: uint16, up: bool) ->
        let v = value n
        let k = if up then 1.25 else 0.8
        views |> List.forall (fun s ->
            let p = Scale.map s v
            // outside what is shown a power warp may have no window about the anchor
            p < min s.R0 s.R1 || p > max s.R0 s.R1 || abs (Scale.map (Scale.zoom open' 0.0 k v s) v - p) < 0.01f))

    test "pan moves what is shown by the pixels asked, along the range" (fun (n: int8) ->
        let by = float32 n
        views |> List.forall (fun s -> let shown = Scale.pan open' by s in abs (Scale.map shown 100.0 - (Scale.map s 100.0 + by)) < 0.01f))

    test "zoom and pan stay inside the limits" (fun (n: int16, m: uint8) ->
        let lo, hi = 1.0, 1000.0
        views |> List.forall (fun s ->
            [ Scale.pan (lo, hi) (float32 n) s; Scale.zoom (lo, hi) 0.0 (0.1 + float m / 16.0) 100.0 s ]
            |> List.forall (fun z -> z.D0 >= lo - 1.0e-9 && z.D1 <= hi + 1.0e-6 && z.D0 < z.D1)))

    test "a domain or a length of no extent gives numbers, not NaN" (fun () ->
        Scale.map (Scale.create Warp.Linear 5.0 5.0 0.0f 10.0f) 7.0 = 5.0f
        && Scale.invert (Scale.create Warp.Log 2.0 8.0 4.0f 4.0f) 4.0f = 2.0
        && Scale.perPixel (Scale.create Warp.Linear 0.0 1.0 4.0f 4.0f) = 0.0)
