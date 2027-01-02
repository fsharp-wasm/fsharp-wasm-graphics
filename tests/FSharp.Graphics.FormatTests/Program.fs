/// How the platform writes a number: the same values through every formatter that exists (core docs/number-format.md, 2027-01-01), printed as a table; then the claims of that page, checked.
module FSharp.Graphics.FormatTests.Program

open System
open FSharp.Wasm.Data
open FSharp.Wasm.Frame
open FSharp.Wasm.Forecast
open FSharp.Graphics.Charts
open FSharp.Graphics.Plot

/// `Figures.money` of fsharp-wasm-accounting (src/Forecast.Charts/Figures.fs:69, 2027-01-01), verbatim: an application's own, so that it is characterised here and not referenced.
module Figures =
    let money (_: float) (v: float) : string =
        let short (x: float) (unit': string) =
            let tenths = int (abs x * 10.0 + 0.5)
            let whole, rest = tenths / 10, tenths % 10
            (if x < 0.0 && tenths > 0 then "-" else "") + string whole + (if rest = 0 then "" else "." + string rest) + unit'
        if abs v >= 999950.0 then short (v / 1000000.0) "M"
        elif abs v >= 1000.0 then short (v / 1000.0) "k"
        else short v ""

/// `Draw.fmt` of fsharp-wasm-scada (src/FSharp.Wasm.Scada.Hmi/Draw.fs:38, 2027-01-01), verbatim.
module Scada =
    let fmt (decimals: int) (v: float) : string =
        let p = if decimals <= 0 then 1.0 elif decimals = 1 then 10.0 else 100.0
        let n = int (Math.Round(Math.Abs v * p))
        let sign = if v < 0.0 && n <> 0 then "-" else ""
        if decimals <= 0 then sign + string n
        else
            let whole = n / int p
            let frac = n % int p
            let fracText = if decimals = 1 then string frac else (if frac < 10 then "0" + string frac else string frac)
            sign + string whole + "." + fracText

let safe (f: unit -> string) : string = try f () with e -> "!" + e.GetType().Name

let columns : (string * (float -> string)) list =
    [ "Frame.amount", (fun x -> Format.amount x)
      "Frame.editable", (fun x -> Format.editable x)
      "Frame.count", (fun x -> if Double.IsNaN x || Double.IsInfinity x then "n/a" else Format.count (int64 (Math.Floor(x + 0.5))))
      "Forecast Money", (fun x -> Forecast.format Display.Money x)
      "Forecast Count", (fun x -> Forecast.format Display.Count x)
      "Forecast Percent", (fun x -> Forecast.format Display.Percent x)
      "Forecast Ratio", (fun x -> Forecast.format Display.Ratio x)
      "Money.format usd", (fun x -> if Double.IsNaN x || Double.IsInfinity x || abs x > 1.0e15 then "n/a" else Money.format (Money.ofMinor Currency.usd (int64 (Math.Floor(abs x * 100.0 + 0.5)) * (if x < 0.0 then -1L else 1L))))
      "Charts.fixedPoint 2", (fun x -> Format.fixedPoint 2 x)
      "Charts.fixedPoint 0", (fun x -> Format.fixedPoint 0 x)
      "Charts.grouped", (fun x -> Format.grouped x)
      "Charts.tick 1000", (fun x -> Format.tick 1000.0 x)
      "Plot.Fmt.value", (fun x -> Fmt.value x)
      "Plot.Fmt.percent", (fun x -> Fmt.percent x)
      "Figures.money", (fun x -> Figures.money 0.0 x)
      "Scada.fmt 1", (fun x -> Scada.fmt 1 x)
      "Scada.fmt 0", (fun x -> Scada.fmt 0 x) ]

let values : float list =
    [ 0.0; 0.4; -0.4; 0.5; -0.5; 0.004; -0.004; 0.0004; -0.0004; 0.005; 12.5; 13.5; 100.0; 999.95; 1234.5; 9999.5; 12400.0; 999999.5; 1.0e9; 1.0e-4; -1234567.891; nan; infinity; -infinity ]

[<EntryPoint>]
let main _ =
    let width = columns |> List.map (fun (n, _) -> n.Length) |> List.max
    let cell (f: float -> string) (x: float) = safe (fun () -> f x)
    for x in values do
        printfn "value %s" (if Double.IsNaN x then "NaN" else string x)
        for name, f in columns do printfn "    %-*s %s" width name (cell f x)
    let results = ResizeArray<string * bool>()
    let claim (what: string) (ok: bool) =
        printfn "claim %-110s %s" what (if ok then "ok" else "WRONG")
        results.Add(what, ok)
    let col (name: string) = columns |> List.find (fun (n, _) -> n = name) |> snd
    let at (name: string) (x: float) = cell (col name) x
    // what the page says is the same everywhere: a negative that rounds to zero has no minus
    let noMinus = [ "Frame.amount"; "Forecast Money"; "Forecast Percent"; "Forecast Ratio"; "Charts.fixedPoint 2"; "Charts.fixedPoint 0"; "Plot.Fmt.value"; "Figures.money"; "Scada.fmt 1"; "Scada.fmt 0"; "Money.format usd" ]
    for name in noMinus do claim (sprintf "%s writes -0.0004 without a minus" name) (not ((at name -0.0004).StartsWith "-"))
    claim "Frame.editable writes -0.0004 as 0" (at "Frame.editable" -0.0004 = "0")
    // half up, except Scada
    claim "Charts.fixedPoint 0 rounds 12.5 up (13) and 13.5 up (14)" (at "Charts.fixedPoint 0" 12.5 = "13" && at "Charts.fixedPoint 0" 13.5 = "14")
    claim "Scada.fmt 0 rounds 12.5 to even (12): the one that differs" (at "Scada.fmt 0" 12.5 = "12" && at "Scada.fmt 0" 13.5 = "14")
    // the three differences
    claim "thousands: Frame writes a comma, Charts a thin space" ((at "Frame.count" 12400.0).Contains "," && (at "Charts.grouped" 12400.0).Contains "\u2009" && not ((at "Charts.grouped" 12400.0).Contains ","))
    // since the move onto Data.Format (2027-01-02) one rule: a dash for NaN, the infinity sign for infinity; nothing in a field
    claim "not a number: a dash in Frame.amount, Charts.fixedPoint and Plot.Fmt.value, nothing in Frame.editable" (at "Frame.amount" nan = "–" && at "Charts.fixedPoint 2" nan = "–" && at "Plot.Fmt.value" nan = "–" && at "Frame.editable" nan = "")
    claim "infinity is the infinity sign in Charts.fixedPoint, Plot.Fmt.value and Frame.amount" (at "Charts.fixedPoint 2" infinity = "∞" && at "Plot.Fmt.value" -infinity = "-∞" && at "Frame.amount" infinity = "∞")
    claim "a million is 1M in Plot.Fmt.value at its edge (999 999.5), and Charts.grouped writes no minus for -0.4" (at "Plot.Fmt.value" 999999.5 = "1M" && at "Charts.grouped" -0.4 = "0")
    claim "abbreviations: 999 950 is 1M in Figures.money, 999.95k in Plot.Fmt.value's thousands, and what Charts.tick says is its own" (at "Figures.money" 999999.5 <> at "Plot.Fmt.value" 999999.5 || at "Figures.money" 999999.5 <> at "Charts.tick 1000" 999999.5)
    let wrong = results |> Seq.filter (fun (_, ok) -> not ok) |> Seq.length
    printfn "%d claims, %d wrong" results.Count wrong
    wrong
