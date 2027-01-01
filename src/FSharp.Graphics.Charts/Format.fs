namespace FSharp.Graphics.Charts

open System

/// The text of a number, for the ticks of an axis and for whatever else writes it.
module Format =
    let private pow10 (n: int) : float =
        let mutable r = 1.0
        for _ in 1 .. n do r <- r * 10.0
        r

    /// `v` with exactly `decimals` digits after the point.
    let fixedPoint (decimals: int) (v: float) : string =
        if Double.IsNaN v then "NaN"
        elif Double.IsInfinity v then (if v > 0.0 then "∞" else "-∞")
        else
            let d = max 0 (min 9 decimals)
            let scale = pow10 d
            let r = Math.Floor(abs v * scale + 0.5)
            let ip = Math.Floor(r / scale)
            let fp = int64 (r - ip * scale)
            let frac = if d = 0 then "" else (let s = string fp in "." + String.replicate (d - s.Length) "0" + s)
            (if v < 0.0 && r > 0.0 then "-" else "") + string (int64 ip) + frac

    /// How many digits a step needs after the point to tell its multiples apart (0.25 needs two).
    let decimalsFor (step: float) : int =
        if step <= 0.0 || Double.IsNaN step then 0
        else
            let mutable d = 0
            let mutable s = step
            while d < 9 && abs (s - Math.Round s) > 1.0e-9 * max 1.0 s do
                s <- s * 10.0
                d <- d + 1
            d

    /// An integer with its thousands separated by a thin space: 10 000 000.
    let grouped (v: float) : string =
        let s = string (int64 (Math.Floor(abs v + 0.5)))
        let mutable out = ""
        for i in 0 .. s.Length - 1 do
            out <- out + (if i > 0 && (s.Length - i) % 3 = 0 then "\u2009" else "") + string s.[i]
        (if v < 0.0 then "-" else "") + out

    /// A tick of a sequence with this step, abbreviated by its own size: 0, 500k, 1.0M, 1.5M.
    let tick (step: float) (v: float) : string =
        let a = abs v
        let (unitOf, suffix) = if a >= 1.0e9 then (1.0e9, "G") elif a >= 1.0e6 then (1.0e6, "M") elif a >= 1.0e3 then (1.0e3, "k") else (1.0, "")
        if a = 0.0 then "0" else fixedPoint (decimalsFor (step / unitOf)) (v / unitOf) + suffix
