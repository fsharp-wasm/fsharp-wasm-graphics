namespace FSharp.Graphics.Charts

open System
open FSharp.Math
open FSharp.Wasm.Data

/// "Nice" tick positions of a linear axis.  How a position is written is `Format`'s.
module Ticks =
    /// The step of a sequence of ticks (1, 2 or 5 times a power of ten) that gives about `count` of them over [lo, hi].
    let step (lo: float) (hi: float) (count: int) : float =
        let raw = (hi - lo) / float (max 1 count)
        if raw <= 0.0 || Double.IsNaN raw || Double.IsInfinity raw then 1.0
        else
            let mag = Math.Pow(10.0, Math.Floor(Math.Log10 raw))
            let f = raw / mag
            let nice = if f < 1.5 then 1.0 elif f < 3.0 then 2.0 elif f < 7.0 then 5.0 else 10.0
            nice * mag

    /// The multiples of `step` inside [lo, hi].
    let values (lo: float) (hi: float) (step: float) : float[] =
        if step <= 0.0 || hi < lo then [||]
        else
            let first = Math.Ceiling(lo / step - 1.0e-9)
            let last = Math.Floor(hi / step + 1.0e-9)
            let n = int (last - first) + 1
            if n <= 0 || n > 2000 then [||] else Array.init n (fun i -> (first + float i) * step)

/// A logarithmic scale of FSharp.Math and the ticks of it.  A value that is not above zero has no place on it: `map` gives NaN.
module Log =
    let create (d0: float) (d1: float) (r0: float32) (r1: float32) : Scale = Scale.create Warp.Log d0 d1 r0 r1
    let map (s: Scale) (d: float) : float32 = Scale.map s d
    let invert (s: Scale) (px: float32) : float = Scale.invert s px

    /// The ticks of [lo, hi] (above zero): every power of ten is a major tick; when the range covers fewer than three decades the 2 and 5 times a power are minor ones.
    let ticks (lo: float) (hi: float) : (float * bool)[] =
        if not (lo > 0.0) || not (hi > lo) then [||]
        else
            let first = int (Math.Floor(Math.Log10 lo))
            let last = int (Math.Ceiling(Math.Log10 hi))
            let minor = Math.Log10 hi - Math.Log10 lo < 3.0
            let out = ResizeArray<float * bool>()
            for e in first .. last do
                let p = Math.Pow(10.0, float e)
                for k in [ 1.0; 2.0; 5.0 ] do
                    let v = p * k
                    if v >= lo * (1.0 - 1.0e-9) && v <= hi * (1.0 + 1.0e-9) && (k = 1.0 || minor) then out.Add((v, (k = 1.0)))
            out.ToArray()

    /// A tick as text: 0.001, 0.1, 1, 10, 100, 1k, 10k, 1M, and 1e-5 for the very small.
    let label (v: float) : string =
        if not (v > 0.0) then ""
        elif v >= 1.0 then Format.tick v v                      // the step is the value itself: no decimals that the value does not have
        elif v >= 1.0e-4 then Format.fixedPoint (int (Math.Ceiling(-Math.Log10 v - 1.0e-9))) v
        else "1e" + string (int (Math.Round(Math.Log10 v)))

/// What a time axis steps by: so many of a calendar unit.
[<RequireQualifiedAccess>]
type TimeUnit =
    | Second
    | Minute
    | Hour
    | Day
    | Week
    | Month
    | Year

[<Struct>]
type TimeStep = { Unit: TimeUnit; Count: int }

/// A time axis: values are seconds since 1970-01-01 00:00:00 UTC (a float, so a second of a century is exact to the microsecond).  Weeks, months and years are those of the calendar.
module Time =
    let private day = 86400.0

    /// The length of a step in seconds; of months and years the average.
    let seconds (s: TimeStep) : float =
        float s.Count
        * (match s.Unit with
           | TimeUnit.Second -> 1.0
           | TimeUnit.Minute -> 60.0
           | TimeUnit.Hour -> 3600.0
           | TimeUnit.Day -> day
           | TimeUnit.Week -> 7.0 * day
           | TimeUnit.Month -> 2629746.0
           | TimeUnit.Year -> 31556952.0)

    let private steps : TimeStep[] =
        [ TimeUnit.Second, [ 1; 2; 5; 10; 15; 30 ]
          TimeUnit.Minute, [ 1; 2; 5; 10; 15; 30 ]
          TimeUnit.Hour, [ 1; 2; 3; 6; 12 ]
          TimeUnit.Day, [ 1; 2 ]
          TimeUnit.Week, [ 1; 2 ]
          TimeUnit.Month, [ 1; 2; 3; 6 ] ]
        |> List.collect (fun (unit, counts) -> counts |> List.map (fun n -> { Unit = unit; Count = n }))
        |> Array.ofList

    /// The finest step that gives no more than `count` ticks over [lo, hi]; above half a year 1, 2 or 5 times a power of ten years.
    let step (lo: float) (hi: float) (count: int) : TimeStep =
        // a hundredth less than an even share: leap days must not turn 5 years into 10, or a month into a quarter
        let raw = 0.99 * (hi - lo) / float (max 1 count)
        match steps |> Array.tryFind (fun s -> seconds s >= raw) with
        | Some s -> s
        | None ->
            let years = raw / seconds { Unit = TimeUnit.Year; Count = 1 }
            let mutable mag = 1
            while float (mag * 10) < years && mag < 100000 do mag <- mag * 10
            let nice = if float mag >= years then 1 elif float (2 * mag) >= years then 2 elif float (5 * mag) >= years then 5 else 10
            { Unit = TimeUnit.Year; Count = nice * mag }

    let private dayOf (t: float) : int = int (Math.Floor(t / day))
    let private secondOfDay (t: float) : int = int (Math.Floor(t - float (dayOf t) * day))

    /// Months since January of year 0.
    let private monthOf (t: float) : int =
        let y, m, _ = Dates.civil (dayOf t)
        y * 12 + (m - 1)

    let private startOfMonth (months: int) : float =
        let y = if months >= 0 then months / 12 else (months - 11) / 12
        float (Dates.days (y, months - y * 12 + 1, 1)) * day

    /// The ticks of [lo, hi]: every `step` on the calendar (a week begins on Monday, a month on its first day, a step of years in a year that is its multiple).
    let values (lo: float) (hi: float) (step: TimeStep) : float[] =
        if step.Count <= 0 || not (hi >= lo) then [||]
        else
            // the number of the step a time is in, and the time at which a step of that number begins
            let index, time =
                match step.Unit with
                | TimeUnit.Month
                | TimeUnit.Year ->
                    let n = (if step.Unit = TimeUnit.Year then 12 else 1) * step.Count
                    (fun (t: float) -> Math.Floor(float (monthOf t) / float n)), (fun (i: float) -> startOfMonth (int i * n))
                | _ ->
                    let s = seconds step
                    // 1969-12-29, three days before the epoch, was a Monday
                    let origin = if step.Unit = TimeUnit.Week then -3.0 * day else 0.0
                    (fun (t: float) -> Math.Floor((t - origin) / s)), (fun (i: float) -> origin + i * s)
            let at = index lo
            let first = if time at < lo - 1.0e-6 then at + 1.0 else at
            let n = index hi - first + 1.0
            if n < 1.0 || n > 2000.0 then [||] else Array.init (int n) (fun k -> time (first + float k))

    let private two (n: int) : string = if n < 10 then "0" + string n else string n
    let private clock (seconds: bool) (t: float) : string =
        let s = secondOfDay t
        two (s / 3600) + ":" + two ((s / 60) % 60) + (if seconds then ":" + two (s % 60) else "")

    /// `YYYY-MM-DD HH:MM:SS` (UTC).
    let format (t: float) : string = Dates.iso (dayOf t) + " " + clock true t

    let private beginsYear (t: float) : bool =
        let _, m, d = Dates.civil (dayOf t)
        m = 1 && d = 1 && secondOfDay t = 0

    let private withinDay (step: TimeStep) : bool = step.Unit = TimeUnit.Second || step.Unit = TimeUnit.Minute || step.Unit = TimeUnit.Hour

    /// A tick as text: the coarsest thing that begins there: the year ("2027"), the month ("Mar"), the day ("5 Mar"), or else the time of day.
    let label (step: TimeStep) (t: float) : string =
        if withinDay step && secondOfDay t <> 0 then clock (step.Unit = TimeUnit.Second) t
        else
            let y, m, d = Dates.civil (dayOf t)
            if d = 1 && m = 1 then string y
            elif d = 1 then Dates.monthNames.[m - 1]
            else Dates.short (dayOf t)

    /// The labels of a run of ticks.  Where none of them says which day (for times of day) or which year they are of, the first one does.
    let labels (step: TimeStep) (values: float[]) : string[] =
        let texts = values |> Array.map (label step)
        if texts.Length > 0 && step.Unit <> TimeUnit.Year then
            let first = values.[0]
            if withinDay step then
                if values |> Array.forall (fun t -> secondOfDay t <> 0) then texts.[0] <- Dates.short (dayOf first) + " " + texts.[0]
            elif not (values |> Array.exists beginsYear) then
                let y, _, _ = Dates.civil (dayOf first)
                texts.[0] <- texts.[0] + " " + string y
        texts
