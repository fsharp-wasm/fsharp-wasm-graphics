namespace FSharp.Graphics.Plot.Live

open System
open FSharp.Math
open FSharp.Wasm.Graph
open FSharp.Wasm.Info
open FSharp.Graphics.Charts
open FSharp.Graphics.Charts.Live
open FSharp.Graphics.Plot

/// What a reference of a chart (`x="#data!A2:A13"`) holds, in order; None for one that leads nowhere.  The application's own: the cells of a sheet through its formulas, a column of a table or
/// of a document.  It is called inside a calc, so what it reads of a `Doc` is what redraws the chart.
type ChartData = string -> Atom[] option

/// A chart as data in a document (an `FSharp.Wasm.Info.Element`; docs/document-model.md of fsharp-wasm-core), read into a `Spec` of Plot:
///
///     chart    of="plot" title subtitle stacking="grouped|stacked|percent" horizontal legend="none|top|bottom|right" hole start sweep
///       series title kind x y size totals curve="straight|smooth|stepped" group secondary labels color
///       axis   which="x|y|y2" title scale="linear|log|time" min max format="number|fixed:0..9|percent|si|date" grid zero
///       note   kind="hline|vline|band" value hi label color
///
/// `x`, `y`, `size` and `totals` (non-zero: this bar of a waterfall is a total) are references, resolved by `ChartData`.  `x` are the names of the categories, except where the chart has a scale
/// for its x axis or the series is a scatter or a bubble: there they are numbers.  `percent` shows a fraction (0.25) as 25 %.  Style, motion and the colours of the theme are the host's.
module ChartElement =

    /// An annotation that names no colour: a quiet grey that reads on a light and on a dark ground.
    let private quiet : Color = Color.rgb 148uy 163uy 184uy

    let private kinds =
        [ "line", LineChart; "area", AreaChart; "bar", BarChart; "scatter", ScatterChart; "bubble", BubbleChart; "waterfall", WaterfallChart
          "pie", PieChart; "donut", DonutChart; "polar", PolarChart; "radar", RadarChart; "gauge", GaugeChart; "funnel", FunnelChart; "treemap", TreemapChart ]

    // ---- reading properties: a value of the wrong sort is reported and left out ----------------------------------------------------------

    let private typed (report: string -> unit) (e: Element) (name: string) (read: Atom -> 'a option) : 'a option =
        match Element.prop name e with
        | Nil -> None
        | atom ->
            let value = read atom
            if value.IsNone then report (e.Kind + ": " + name + "=\"" + Atom.toText atom + "\" is not understood")
            value

    let private number (report: string -> unit) (e: Element) (name: string) : float option =
        typed report e name (function Num v -> Some v | _ -> None)

    let private boolean (report: string -> unit) (e: Element) (name: string) : bool option =
        typed report e name (function Bool v -> Some v | _ -> None)

    let private choice (report: string -> unit) (e: Element) (name: string) (table: (string * 'a) list) : 'a option =
        typed report e name (fun atom -> table |> List.tryPick (fun (key, v) -> if key = Atom.toText atom then Some v else None))

    let private color (report: string -> unit) (e: Element) : Color option =
        typed report e "color" (fun atom -> match Color.tryHex (Atom.toText atom) with ValueSome c -> Some c | ValueNone -> None)

    let private format (report: string -> unit) (e: Element) : (float -> float -> string) option =
        match Element.str "format" e with
        | "" | "si" -> None
        | "number" -> Some(fun step v -> match Format.decimalsFor step with 0 -> Format.grouped v | d -> Format.fixedPoint d v)
        | "percent" -> Some(fun step v -> Format.fixedPoint (Format.decimalsFor (step * 100.0)) (v * 100.0) + " %")
        | "date" -> Some(fun _ t -> (Time.format t).Substring(0, 10))
        | f when f.Length = 7 && f.StartsWith "fixed:" && Char.IsDigit f.[6] -> Some(fun _ v -> Format.fixedPoint (int f.[6] - int '0') v)
        | f ->
            report ("axis: format=\"" + f + "\" is not understood")
            None

    // ---- the parts ------------------------------------------------------------------------------------------------------------------------

    let private axis (report: string -> unit) (e: Element) (a: AxisSpec) : AxisSpec =
        { a with
            Title = Element.str "title" e
            Scale = defaultArg (choice report e "scale" [ "linear", LinearScale; "log", LogScale; "time", TimeScale ]) a.Scale
            Min = number report e "min"
            Max = number report e "max"
            Format = format report e
            Grid = defaultArg (boolean report e "grid") a.Grid
            IncludeZero = Element.flag "zero" e }

    let private note (report: string -> unit) (e: Element) : Annotation option =
        let shade = defaultArg (color report e) quiet
        match Element.str "kind" e, number report e "value", number report e "hi" with
        | "hline", Some v, _ -> Some(HLine(v, Element.str "label" e, shade))
        | "vline", Some v, _ -> Some(VLine(v, Element.str "label" e, shade))
        | "band", Some lo, Some hi -> Some(YBand(lo, hi, shade))
        | kind, _, _ ->
            report ("note: kind=\"" + kind + "\" without its values")
            None

    let private referred (report: string -> unit) (data: ChartData) (e: Element) (name: string) : Atom[] option =
        match Element.str name e with
        | "" -> None
        | reference ->
            let found = data reference
            if found.IsNone then report (e.Kind + ": " + name + "=\"" + reference + "\" leads nowhere")
            found

    /// Numbers of a reference; an empty cell is a gap, anything else that is no number is a gap and is reported.
    let private numbers (report: string -> unit) (what: string) (atoms: Atom[]) : float[] =
        if atoms |> Array.exists (fun a -> match a with Num _ | Nil -> false | _ -> true) then report (what + " holds values that are no numbers")
        atoms |> Array.map (fun a -> match a with Num v -> v | _ -> nan)

    let private cut (n: int) (v: 'a[]) : 'a[] = if v.Length > n then Array.sub v 0 n else v

    /// The series through the builders of Plot, so that what a kind brings with it (the labels of a pie, the sweep of a gauge) is said in one place.
    let private add (report: string -> unit) (kind: ChartKind) (name: string) (xs: float[] option) (ys: float[]) (sizes: float[]) (totals: int list) (spec: Spec) : Spec =
        let x = defaultArg xs [||]
        match kind with
        | LineChart -> if xs.IsSome then Plot.lineXY name x ys spec else Plot.line name ys spec
        | AreaChart -> if xs.IsSome then Plot.areaXY name x ys spec else Plot.area name ys spec
        | BarChart -> Plot.bars name ys spec
        | ScatterChart -> Plot.scatter name x ys spec
        | BubbleChart -> Plot.bubble name x ys sizes spec
        | WaterfallChart -> Plot.waterfall name ys totals spec
        | PieChart -> Plot.pie name ys spec
        | DonutChart -> Plot.donut name ys spec
        | PolarChart -> Plot.polar name ys spec
        | RadarChart -> Plot.radar name ys spec
        | FunnelChart -> Plot.funnel name ys spec
        | TreemapChart -> Plot.treemap name ys spec
        | GaugeChart ->
            if ys.Length = 0 then
                report ("series " + name + ": a gauge needs a value")
                spec
            else Plot.gauge name ys.[0] (defaultArg spec.Y.Min 0.0) (defaultArg spec.Y.Max 100.0) spec

    let private series (report: string -> unit) (data: ChartData) (scaledX: bool) (spec: Spec) (e: Element) : Spec =
        let name = Element.str "title" e
        let what = "series " + name
        let kind = defaultArg (choice report e "kind" kinds) LineChart
        match referred report data e "y" with
        | None ->
            if Element.str "y" e = "" then report (what + " has no y")
            spec
        | Some values ->
            let x = referred report data e "x"
            let n =
                match x with
                | Some x when x.Length <> values.Length ->
                    report (what + ": x has " + string x.Length + " values and y has " + string values.Length)
                    min x.Length values.Length
                | _ -> values.Length
            let ys = numbers report (what + ": y") (cut n values)
            let numericX = scaledX || kind = ScatterChart || kind = BubbleChart
            let xs = if numericX then x |> Option.map (cut n >> numbers report (what + ": x")) else None
            let spec =
                match x with
                | Some x when not numericX ->
                    let names = cut n x |> Array.map Atom.toText
                    if spec.Categories.Length = 0 then { spec with Categories = names }
                    else
                        if names <> spec.Categories then report (what + ": its categories are not those of the series before it")
                        spec
                | _ -> spec
            let sizes = referred report data e "size" |> Option.map (cut n >> numbers report (what + ": size"))
            let totals =
                match referred report data e "totals" with
                | Some t -> [ for i in 0 .. min n t.Length - 1 do if (match t.[i] with Num v -> v <> 0.0 | Bool b -> b | _ -> false) then i ]
                | None -> []
            let curve = choice report e "curve" [ "straight", Straight; "smooth", Smooth; "stepped", Stepped ]
            let shade = color report e
            let labels = boolean report e "labels"
            let before = spec.Series.Length
            let added = add report kind name xs ys (defaultArg sizes [||]) totals spec
            if added.Series.Length = before then added
            else
                added
                |> Plot.tweak (fun s ->
                    { s with
                        Curve = defaultArg curve s.Curve
                        Group = Element.str "group" e
                        OnSecondary = Element.flag "secondary" e
                        Labels = defaultArg labels s.Labels
                        Color = shade })

    // ---- the chart --------------------------------------------------------------------------------------------------------------------------

    /// The spec of a chart, and what is wrong with it: what can be drawn is, and nothing is left out without a word.
    let spec (data: ChartData) (chart: Element) : Spec * string list =
        let problems = ResizeArray<string>()
        let report (problem: string) = problems.Add problem
        match Element.str "of" chart with
        | "" | "plot" ->
            let parts (kind: string) = chart.Kids |> List.filter (fun k -> k.Kind = kind)
            for k in chart.Kids do
                if k.Kind <> Kind.Series && k.Kind <> Kind.Axis && k.Kind <> Kind.Note then report ("chart: a " + k.Kind + " is no part of a chart")
            let titled = Plot.create |> Plot.title (Element.str "title" chart) |> Plot.subtitle (Element.str "subtitle" chart)
            let framed =
                parts Kind.Axis
                |> List.fold (fun (s: Spec) (e: Element) ->
                    match Element.str "which" e with
                    | "x" -> Plot.xAxis (axis report e) s
                    | "y" -> Plot.yAxis (axis report e) s
                    | "y2" -> Plot.y2Axis (axis report e) s
                    | which ->
                        report ("axis: which=\"" + which + "\" is not x, y or y2")
                        s) titled
            let scaledX = parts Kind.Axis |> List.exists (fun e -> Element.str "which" e = "x" && Element.str "scale" e <> "")
            let filled = parts Kind.Series |> List.fold (series report data scaledX) framed
            let noted = parts Kind.Note |> List.choose (note report) |> List.fold (fun s a -> Plot.annotate a s) filled
            // after the series: what the chart says stands over what a kind brought with it
            let result =
                { noted with
                    Stacking = defaultArg (choice report chart "stacking" [ "grouped", Grouped; "stacked", Stacked; "percent", Percent ]) noted.Stacking
                    Horizontal = Element.flag "horizontal" chart
                    Legend = defaultArg (choice report chart "legend" [ "none", NoLegend; "top", LegendTop; "bottom", LegendBottom; "right", LegendRight ]) noted.Legend
                    Hole = (match number report chart "hole" with Some v -> float32 v | None -> noted.Hole)
                    Start = (match number report chart "start" with Some v -> float32 v | None -> noted.Start)
                    Sweep = (match number report chart "sweep" with Some v -> float32 v | None -> noted.Sweep) }
            result, List.ofSeq problems
        | other -> Spec.empty, [ "a chart of \"" + other + "\" is not drawn yet" ]

    /// The chart element at `node` of a document as a calc: it is read again when the element or what its references read changed.
    let read (doc: Doc) (node: int) (data: ChartData) : Calc<Spec * string list> =
        Live.derived doc (Spec.empty, []) (fun () -> spec data (Info.read doc node))

    /// That chart, animated (`PlotLive.chart`), and what is wrong with it for whoever writes it.
    let chart (doc: Doc) (node: int) (data: ChartData) (theme: Theme) (width: float32) (height: float32) (now: float32) : LivePlot * Calc<string list> =
        let element = read doc node data
        PlotLive.chart doc (PlotLive.spec doc (fun () -> fst element.Value)) theme width height now, Live.derived doc [] (fun () -> snd element.Value)

    /// A chart on paper, for `PdfWrite.renderDrawn (ChartElement.draw PdfWrite.advances theme data)`: laid out as on a screen (96 to the inch) and set in points, as a picture is.  `theme` is one for
    /// a light ground.  None for what is no chart; what is wrong with one is what `spec` says.
    let draw (advances: Paper.Metrics) (theme: Theme) (data: ChartData) (element: Element) (width: float) (height: float) : Flow.Box[] voption =
        if element.Kind <> Kind.Chart then ValueNone
        else
            let view = View.make (float32 (width / 0.75)) (float32 (height / 0.75)) theme
            let plan = Plot.plan view (fst (spec data element))
            ValueSome(Paper.boxes advances theme.Background 0.75f (Plot.scene plan plan.Target None))
