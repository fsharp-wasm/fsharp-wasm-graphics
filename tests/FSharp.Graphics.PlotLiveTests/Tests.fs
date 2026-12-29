/// The tests of PlotLive: a chart whose spec reads the columns of a document, and what an edit, a frame of the animation, the pointer and the legend do to it.
module FSharp.Graphics.PlotLiveTests.Tests

open System
open FSharp.Math
open FSharp.Wasm.Graph
open FSharp.Wasm.Info
open FSharp.Wasm.Documents
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.Charts
open FSharp.Graphics.Plot
open FSharp.Graphics.Plot.Live

let mutable private failures = 0
let mutable private count = 0
/// the number of the first check that failed (0: none): the name is printed by the .NET run, and a WebAssembly host cannot read it, so it is given this number
let mutable private firstFailure = 0

let private check (name: string) (ok: bool) =
    count <- count + 1
    if not ok then
        failures <- failures + 1
        if firstFailure = 0 then firstFailure <- count
        printfn "  FAIL  %s" name

let private near (tol: float32) (a: float32) (b: float32) = abs (a - b) <= tol

/// One theme for every chart of the suite (the layout compares it by reference).
let private theme = Theme.dark (FontId 0UL)

let rec private shapes (s: Scene) : int =
    match s with
    | Shape _ -> 1
    | Group cs -> cs |> List.sumBy shapes
    | Clip(_, c) | Transform(_, c) | Opacity(_, c) | Semantic(_, c) | Reactive(_, c) -> shapes c
    | _ -> 0

/// The height of every bar of a keyframe added up: the chart grows while it is coming in.
let private barHeight (k: Keyframe) : float32 =
    k.Marks |> Array.filter (fun m -> m.Kind = RectMark) |> Array.sumBy (fun m -> m.Geo.[3])

let private bars (k: Keyframe) : int = k.Marks |> Array.filter (fun m -> m.Kind = RectMark) |> Array.length

/// A document with one node `sales` that has a column `y`.
let private sales (ys: float[]) : Doc * int =
    let d = Doc(1)
    let node = ref 0
    d.Edit("make", fun tx -> node.Value <- tx.Create "sales") |> ignore
    d.Edit("fill", fun tx -> tx.Append(node.Value, "y", ys)) |> ignore
    (d, node.Value)

let private append (d: Doc) (node: int) (ys: float[]) : Flushed = (d.Edit("append", fun tx -> tx.Append(node, "y", ys))).Flushed

let private names (v: float[]) : string list = [ for i in 0 .. v.Length - 1 -> "C" + string i ]

/// The chart of the column; `runs` counts how often the spec was worked out.
let private salesSpec (d: Doc) (node: int) (runs: int ref) : Calc<Spec> =
    let ys = PlotLive.values d node "y"
    PlotLive.spec d (fun () ->
        runs.Value <- runs.Value + 1
        let v = ys.Value
        Plot.create |> Plot.categories (names v) |> Plot.bars "Sales" v)

/// The same data laid out in one piece, without the graph.
let private direct (v: float[]) : Plan = Plot.plan (View.make 640.0f 400.0f theme) (Plot.create |> Plot.categories (names v) |> Plot.bars "Sales" v)

/// Frames of the animation until it has arrived (or `limit` frames): the time it ended at.
let private run (c: LivePlot) (from: float32) (limit: int) : float32 =
    let mutable t = from
    let mutable n = 0
    while c.Advance t && n < limit do
        t <- t + 16.0f
        n <- n + 1
    t

let private valuesTests () =
    let (d, node) = sales [| 3.0; 5.0 |]
    let v = PlotLive.values d node "y"
    check "values: the numbers of the column, exactly" (v.Peek = [| 3.0; 5.0 |])
    append d node [| 2.0 |] |> ignore
    check "values: an append is another array, as long as the column" (v.Peek = [| 3.0; 5.0; 2.0 |])
    // a node id belongs to its document: the empty column is one of a document of its own
    let (d2, node2) = sales [||]
    check "values: a column with nothing in it is empty" ((PlotLive.values d2 node2 "y").Peek.Length = 0)

let private entranceTests () =
    let (d, node) = sales [| 3.0; 5.0; 4.0 |]
    let runs = ref 0
    let c = PlotLive.chart d (salesSpec d node runs) theme 640.0f 400.0f 1000.0f
    check "entrance: before the first frame it wants one" c.Animating
    check "entrance: the spec was worked out once" (runs.Value = 1)
    check "entrance: the first frame says that more are to come" (c.Advance 1000.0f)
    let start = barHeight (c.Plotter.Shown 1000.0f)
    let mid = (c.Advance 1300.0f |> ignore; barHeight (c.Plotter.Shown 1300.0f))
    let target = barHeight (direct [| 3.0; 5.0; 4.0 |]).Target
    check "entrance: the bars start with no height" (start < 0.5f)
    check "entrance: they grow" (mid > start && mid < target)
    let ended = run c 1316.0f 1000
    let final = c.Plotter.Shown ended
    check "entrance: it arrives" (not c.Animating && not (c.Advance (ended + 16.0f)))
    check "entrance: at the layout of the same data made in one piece" (near 0.01f (barHeight final) target && bars final = 3)
    check "entrance: the scene has the chart in it" (shapes c.Scene.Peek > 3)
    check "entrance: no frame worked the spec out again" (runs.Value = 1)

let private idleTests () =
    let (d, node) = sales [| 3.0; 5.0; 4.0 |]
    let c = PlotLive.chart d (salesSpec d node (ref 0)) theme 640.0f 400.0f 0.0f
    let ended = run c 0.0f 1000
    let clock = c.Clock.Peek
    let before = c.Scene.Peek
    for i in 1 .. 50 do c.Advance(ended + 16.0f * float32 i) |> ignore
    check "idle: a chart that has arrived does not move the clock" (c.Clock.Peek = clock)
    check "idle: and keeps the scene it has" (obj.ReferenceEquals(c.Scene.Peek, before))

let private editTests () =
    let (d, node) = sales [| 3.0; 5.0; 4.0 |]
    let runs = ref 0
    let c = PlotLive.chart d (salesSpec d node runs) theme 640.0f 400.0f 0.0f
    let ended = run c 0.0f 1000
    let before = c.Plotter.Shown ended
    let spec1 = runs.Value
    let f = append d node [| 6.0 |]
    check "edit: it ran the spec" (runs.Value = spec1 + 1)
    check "edit: and the scene after it, no more than the two calcs of the chart and the ones that read the column" (f.Ran >= 3 && f.Ran <= 6)
    check "edit: the chart is moving again" c.Animating
    let right = c.Plotter.Shown ended
    check "edit: it starts from what was shown (no jump)" (near 0.5f (barHeight right) (barHeight before) || barHeight right < barHeight before + 0.5f)
    let frames = runs.Value
    let ended2 = run c (ended + 16.0f) 1000
    check "edit: a frame does not work the spec out" (runs.Value = frames)
    let final = c.Plotter.Shown ended2
    check "edit: it arrives at the layout of the new data" (bars final = 4 && near 0.01f (barHeight final) (barHeight (direct [| 3.0; 5.0; 4.0; 6.0 |]).Target))
    check "edit: the old bars did not come in again" (bars (c.Plotter.Shown (ended + 16.0f)) >= 3)
    // an edit between two frames of an animation is taken from where the chart is
    append d node [| 1.0 |] |> ignore
    c.Advance(ended2 + 100.0f) |> ignore
    append d node [| 9.0 |] |> ignore
    let ended3 = run c (ended2 + 116.0f) 1000
    check "edit: interrupted twice it still arrives at the data" (bars (c.Plotter.Shown ended3) = 6 && near 0.01f (barHeight (c.Plotter.Shown ended3)) (barHeight (direct [| 3.0; 5.0; 4.0; 6.0; 1.0; 9.0 |]).Target))

let private pointerTests () =
    let (d, node) = sales [| 3.0; 5.0; 4.0 |]
    let c = PlotLive.chart d (salesSpec d node (ref 0)) theme 640.0f 400.0f 0.0f
    let ended = run c 0.0f 1000
    let plain = shapes c.Scene.Peek
    let m = (c.Plotter.Shown ended).Marks |> Array.find (fun m -> m.Kind = RectMark)
    let over = Vec2.create (m.Geo.[0] + m.Geo.[2] * 0.5f) (m.Geo.[1] + m.Geo.[3] * 0.5f)
    let f = c.Hover(Some over)
    check "pointer: over a bar the card is in the scene" (shapes c.Scene.Peek > plain)
    check "pointer: it ran the scene, not the spec" (f.Ran >= 1 && f.Ran <= 3)
    c.Hover None |> ignore
    check "pointer: away from it the card is gone" (shapes c.Scene.Peek = plain)
    // through the handler of the scene, as the host routes it
    match c.Scene.Peek with
    | Reactive(handler, _) ->
        handler (PointerMove over) |> ignore
        check "pointer: the handler of the scene moves it and the scene follows" (c.Pointer.Peek = Some over && shapes c.Scene.Peek > plain)
        handler (PointerLeave over) |> ignore
        check "pointer: and leaving takes it away" (c.Pointer.Peek = None && shapes c.Scene.Peek = plain)
    | _ -> check "pointer: the scene has a handler" false

let private legendTests () =
    let (d, node) = sales [| 3.0; 5.0; 4.0 |]
    let runs = ref 0
    let ys = PlotLive.values d node "y"
    let spec = PlotLive.spec d (fun () -> runs.Value <- runs.Value + 1; (let v = ys.Value in Plot.create |> Plot.categories (names v) |> Plot.bars "A" v |> Plot.line "B" v))
    let c = PlotLive.chart d spec theme 640.0f 400.0f 0.0f
    let ended = run c 0.0f 1000
    let before = c.Plotter.Shown ended
    let on = before.Marks.Length
    c.Toggle "B" |> ignore
    check "legend: a series switched off is a view, not a new spec" (runs.Value = 1 && c.View.Peek.Hidden = [| "B" |])
    let ended2 = run c (ended + 16.0f) 1000
    check "legend: its marks go" ((c.Plotter.Shown ended2).Marks.Length < on)
    c.Toggle "B" |> ignore
    let ended3 = run c (ended2 + 16.0f) 1000
    check "legend: and come back" ((c.Plotter.Shown ended3).Marks.Length = on && c.View.Peek.Hidden.Length = 0)
    // what arrives is what a layout of that view gives, exactly: a chart that went away and came back is the chart that was there, not one that is a pixel off
    let same (a: Keyframe) (b: Keyframe) =
        a.Domains = b.Domains && a.Marks.Length = b.Marks.Length
        && Array.forall2 (fun (x: Mark) (y: Mark) -> x.Key = y.Key && x.Geo = y.Geo && x.Alpha = y.Alpha && x.Fill = y.Fill && x.Size = y.Size) a.Marks b.Marks
    check "legend: and it is exactly the chart that was there before" (same before (c.Plotter.Shown ended3))
    // a click on an item of the legend, through the handler
    match c.Scene.Peek, c.Plotter.Plan with
    | Reactive(handler, _), ValueSome p when p.Legend.Length > 0 ->
        let b = p.Legend.[0].Box
        let click = Vec2.create (b.X + b.W * 0.5f) (b.Y + b.H * 0.5f)
        check "legend: a click on an item is taken" (handler (PointerDown(click, 0)))
        check "legend: and switches it off" (c.View.Peek.Hidden = [| p.Legend.[0].Name |])
    | _ -> check "legend: the scene has a handler and a legend" false

let private resizeTests () =
    let (d, node) = sales [| 3.0; 5.0; 4.0 |]
    let c = PlotLive.chart d (salesSpec d node (ref 0)) theme 640.0f 400.0f 0.0f
    let ended = run c 0.0f 1000
    c.Resize(320.0f, 200.0f) |> ignore
    check "resize: it moves at once, not as an animation" (not (c.Plotter.IsAnimating (ended + 16.0f)))
    check "resize: a frame is owed for it, once" (c.Advance(ended + 16.0f) && not c.Animating && not (c.Advance(ended + 32.0f)))
    match c.Plotter.Plan with
    | ValueSome p -> check "resize: the layout is of the new size" (near 0.01f p.View.Size.X 320.0f && near 0.01f p.View.Size.Y 200.0f && p.Plot.W < 320.0f)
    | ValueNone -> check "resize: there is a plan" false
    check "resize: the bars are where the layout of the new size has them" (near 0.01f (barHeight (c.Plotter.Shown ended)) (barHeight (Plot.plan (View.make 320.0f 200.0f theme) (Plot.create |> Plot.categories (names [| 3.0; 5.0; 4.0 |]) |> Plot.bars "Sales" [| 3.0; 5.0; 4.0 |])).Target))

let private kindsTests () =
    // every kind of chart on the graph arrives at the layout of the same data in one piece
    let (d, node) = sales [| 4.0; 3.0; 2.0; 1.0 |]
    let ys = PlotLive.values d node "y"
    let kinds : (string * (float[] -> Spec)) list =
        [ "pie", (fun v -> Plot.create |> Plot.categories (names v) |> Plot.pie "Share" v)
          "donut", (fun v -> Plot.create |> Plot.categories (names v) |> Plot.donut "Share" v)
          "line", (fun v -> Plot.create |> Plot.categories (names v) |> Plot.line "Trend" v |> Plot.smooth)
          "area", (fun v -> Plot.create |> Plot.categories (names v) |> Plot.area "Trend" v)
          "radar", (fun v -> Plot.create |> Plot.categories (names v) |> Plot.radar "Skills" v)
          "treemap", (fun v -> Plot.create |> Plot.categories (names v) |> Plot.treemap "Size" v) ]
    for (name, make) in kinds do
        let c = PlotLive.chart d (PlotLive.spec d (fun () -> make ys.Value)) theme 640.0f 400.0f 0.0f
        let ended = run c 0.0f 1000
        let want = (Plot.plan (View.make 640.0f 400.0f theme) (make [| 4.0; 3.0; 2.0; 1.0 |])).Target
        let got = c.Plotter.Shown ended
        check (name + ": it arrives at the layout of the data in one piece") (got.Marks.Length = want.Marks.Length && not c.Animating)
        append d node [| 5.0 |] |> ignore
        let ended2 = run c (ended + 16.0f) 1000
        check (name + ": and again after an edit") ((c.Plotter.Shown ended2).Marks.Length = (Plot.plan (View.make 640.0f 400.0f theme) (make [| 4.0; 3.0; 2.0; 1.0; 5.0 |])).Target.Marks.Length)
        d.Edit("shrink", fun tx -> tx.Truncate(node, "y", 4)) |> ignore

// ---- a chart that is part of a document ----------------------------------------------------------------------------------------------------

let private el (kind: string) (props: (string * Atom) list) (kids: Element list) = Element.node kind props kids
let private series (props: (string * Atom) list) = el Kind.Series props []

/// The references of the tests: fixed columns.
let private fixedData : ChartData =
    fun reference ->
        match reference with
        | "#q" -> Some [| Atom.Text "Q1"; Atom.Text "Q2"; Atom.Text "Q3" |]
        | "#a" -> Some [| Num 4.0; Num 6.0; Num 5.0 |]
        | "#b" -> Some [| Num 5.0; Nil; Num 7.0 |]
        | "#short" -> Some [| Num 1.0 |]
        | "#words" -> Some [| Num 1.0; Atom.Text "two"; Num 3.0 |]
        | "#flags" -> Some [| Num 0.0; Num 0.0; Num 1.0 |]
        | _ -> None

let private chartElementTests () =
    let chart (props: (string * Atom) list) (kids: Element list) = ChartElement.spec fixedData (el Kind.Chart props kids)
    let built, problems =
        chart [ "title", Atom.Text "Revenue"; "stacking", Atom.Text "stacked"; "legend", Atom.Text "top" ]
            [ series [ "title", Atom.Text "2025"; "kind", Atom.Text "bar"; "x", Atom.Text "#q"; "y", Atom.Text "#a"; "color", Atom.Text "#ff8000" ]
              series [ "title", Atom.Text "Target"; "x", Atom.Text "#q"; "y", Atom.Text "#b"; "curve", Atom.Text "smooth"; "secondary", Bool true ]
              el Kind.Axis [ "which", Atom.Text "y"; "title", Atom.Text "EUR"; "min", Num 0.0; "format", Atom.Text "fixed:1"; "grid", Bool false ] []
              el Kind.Note [ "kind", Atom.Text "hline"; "value", Num 5.0; "label", Atom.Text "plan" ] [] ]
    check "element: a sound chart has no problems" problems.IsEmpty
    check "element: title, stacking and legend" (built.Title = "Revenue" && built.Stacking = Stacked && built.Legend = LegendTop)
    check "element: the categories are the names of x" (built.Categories = [| "Q1"; "Q2"; "Q3" |])
    check "element: two series, their kinds" (built.Series.Length = 2 && built.Series.[0].Kind = BarChart && built.Series.[1].Kind = LineChart)
    check "element: an authored colour, none for the palette" (built.Series.[0].Color = Some(Color.rgb 255uy 128uy 0uy) && built.Series.[1].Color = None)
    check "element: curve and second axis" (built.Series.[1].Curve = Smooth && built.Series.[1].OnSecondary)
    check "element: an empty cell is a gap" (Double.IsNaN built.Series.[1].Ys.[1] && built.Series.[1].Ys.[2] = 7.0)
    check "element: the axis" (built.Y.Title = "EUR" && built.Y.Min = Some 0.0 && not built.Y.Grid)
    check "element: the named format" (match built.Y.Format with Some f -> f 1.0 2.0 = "2.0" | None -> false)
    check "element: the note" (built.Annotations.Length = 1)
    let pie, _ = chart [] [ series [ "kind", Atom.Text "pie"; "x", Atom.Text "#q"; "y", Atom.Text "#a" ] ]
    check "element: a kind brings what its builder gives" (pie.Series.[0].Labels && pie.Series.[0].Kind = PieChart)
    let dial, _ = chart [] [ el Kind.Axis [ "which", Atom.Text "y"; "max", Num 8.0 ] []; series [ "kind", Atom.Text "gauge"; "y", Atom.Text "#a" ] ]
    check "element: a gauge takes its range from the axis" (dial.Sweep = 270.0f && dial.Y.Max = Some 8.0 && dial.Series.[0].Ys = [| 4.0 |])
    let fall, _ = chart [] [ series [ "kind", Atom.Text "waterfall"; "x", Atom.Text "#q"; "y", Atom.Text "#a"; "totals", Atom.Text "#flags" ] ]
    check "element: the totals of a waterfall" (fall.Series.[0].Totals = [| false; false; true |])
    let points, _ = chart [] [ series [ "kind", Atom.Text "scatter"; "x", Atom.Text "#a"; "y", Atom.Text "#a" ] ]
    check "element: a scatter reads x as numbers" (points.Series.[0].Xs = [| 4.0; 6.0; 5.0 |] && points.Categories.Length = 0)
    let part, wrong =
        chart [ "stacking", Atom.Text "sideways" ]
            [ series [ "title", Atom.Text "lost"; "y", Atom.Text "#nowhere" ]
              series [ "title", Atom.Text "short"; "x", Atom.Text "#q"; "y", Atom.Text "#short" ]
              series [ "title", Atom.Text "words"; "y", Atom.Text "#words"; "color", Atom.Text "red" ]
              el "para" [] [] ]
    check "element: what can be drawn is" (part.Series.Length = 2 && part.Series.[0].Ys.Length = 1)
    check "element: every fault is said once" (wrong.Length = 6)
    let other, why = chart [ "of", Atom.Text "sankey" ] []
    check "element: another kind of chart is not guessed at" (other.Series.Length = 0 && why.Length = 1)

/// The chart of an element in a document follows its data and the element itself.
let private liveElementTests () =
    let doc, node = sales [| 3.0; 1.0 |]
    let element =
        el Kind.Chart [] [ series [ "title", Atom.Text "Sales"; "kind", Atom.Text "bar"; "y", Atom.Text "#data!y" ] ]
    let placed, _ = Info.create doc element
    let data : ChartData =
        fun reference ->
            if reference = "#data!y" then
                let n = doc.Count(node, "y")
                Some(Array.init n (fun i -> Num (doc.Data(node, "y")).[i]))
            else None
    let plot, problems = ChartElement.chart doc placed.Id data theme 640.0f 400.0f 0.0f
    doc.Engine.Flush() |> ignore
    let settled = run plot 0.0f 200
    let count () = match plot.Plotter.Plan with ValueSome p -> bars p.Target | ValueNone -> 0
    check "element live: two bars" (count () = 2 && problems.Value.IsEmpty)
    append doc node [| 5.0 |] |> ignore
    let settled = run plot settled 200
    check "element live: an appended value is a third bar" (count () = 3)
    Info.update doc placed.Id (el Kind.Chart [ "title", Atom.Text "New" ] element.Kids) |> ignore
    run plot settled 200 |> ignore
    check "element live: an edit of the element is drawn" (match plot.Plotter.Plan with ValueSome p -> p.Head.Title = "New" | ValueNone -> false)

/// The widths the tests give the paper's fonts: half a size a character.
let private halves : Paper.Metrics = fun _ size s -> Array.init (s.Length + 1) (fun i -> float i * size * 0.5)

let private paperTests () =
    let runs (boxes: Flow.Box[]) = boxes |> Array.choose (function Flow.Box.Run r -> Some r | _ -> None)
    let shapes (boxes: Flow.Box[]) = boxes |> Array.choose (function Flow.Shape(segments, paint) -> Some(segments, paint) | _ -> None)
    let points (segments: Flow.Segment[]) =
        [| for s in segments do
               match s with
               | Flow.MoveTo p | Flow.LineTo p -> yield p
               | Flow.CurveTo(a, b, c) -> yield! [ a; b; c ]
               | Flow.Close -> () |]
    let square = Shape(Shapes.roundedRect (FSharp.Math.Rect.create 10.0f 20.0f 40.0f 40.0f) (CornerRadius.all 0.0f) (Solid(Color.rgb 0uy 0uy 0uy)))
    let plain = Paper.boxes halves Color.White 0.5f square
    check "paper: a rectangle, at the scale of the paper" (match shapes plain with [| segments, paint |] -> (points segments |> Array.map (fun p -> p.X) |> Array.max) = 25.0 && paint.Fill = ValueSome(Flow.Ink.Rgb 0) | _ -> false)
    let faded = Paper.boxes halves Color.White 1.0f (Scene.Opacity(0.5f, square))
    check "paper: a translucent colour is mixed with the ground" (match shapes faded with [| _, paint |] -> paint.Fill = ValueSome(Flow.Ink.Rgb 0x808080) | _ -> false)
    let clipped = Paper.boxes halves Color.White 1.0f (Scene.Clip(FSharp.Math.Rect.create 0.0f 0.0f 30.0f 30.0f, square))
    check "paper: what a clip hides is not drawn"
        (match shapes clipped with
         | [| segments, _ |] -> points segments |> Array.forall (fun p -> p.X <= 30.01 && p.Y <= 30.01 && p.X >= 9.99 && p.Y >= 19.99)
         | _ -> false)
    let style = { TextStyle.defaultStyle (FontId 0UL) with SizePx = 10.0f; Align = TextAlign.Right }
    let right = Paper.boxes halves Color.White 1.0f (Scene.Clip(FSharp.Math.Rect.create 0.0f 0.0f 100.0f 16.0f, Scene.Text("abcd", style)))
    check "paper: text is aligned with the widths of the paper" (match runs right with [| r |] -> abs (r.X - 80.0) < 0.01 && r.Size = 10.0 | _ -> false)
    let corners = [| Vec2.create 0.0f 0.0f; Vec2.create 10.0f 0.0f; Vec2.create 10.0f 10.0f; Vec2.create 0.0f 10.0f |]
    let poly = Paper.boxes halves Color.White 1.0f (Shape(PrimitiveShape.Path(PolygonSdf corners, Solid(Color.rgb 0uy 0uy 0uy), None, None)))
    check "paper: a polygon is one outline, closed at its end"
        (match shapes poly with
         | [| segments, _ |] -> segments.Length = 5 && segments.[4] = Flow.Close && (segments |> Array.filter (fun s -> s = Flow.Close)).Length = 1
         | _ -> false)
    let upright = Paper.boxes halves Color.White 1.0f (Scene.Transform(FSharp.Math.Mat3x2.rotation (-System.MathF.PI * 0.5f), Scene.Transform(FSharp.Math.Mat3x2.translation -50.0f 0.0f, Scene.Text("abcd", { style with Align = TextAlign.Left }))))
    check "paper: turned text keeps its angle and starts where it starts"
        (match runs upright with
         | [| r |] -> abs (r.Angle + System.Math.PI * 0.5) < 0.001 && abs (r.X - 9.5) < 0.01 && abs (r.Y + r.H * 0.5 + r.Size * 0.35 - 50.0) < 0.01
         | _ -> false)
    let light = Theme.light (FontId 0UL)
    let chart =
        el Kind.Chart [ "title", Atom.Text "Revenue" ]
            [ series [ "title", Atom.Text "2025"; "kind", Atom.Text "bar"; "x", Atom.Text "#q"; "y", Atom.Text "#a" ] ]
    check "paper: what is no chart is left to others" (ChartElement.draw halves light fixedData (el "para" [] []) 300.0 200.0 = ValueNone)
    match ChartElement.draw halves light fixedData chart 300.0 200.0 with
    | ValueSome boxes ->
        let texts = runs boxes |> Array.map (fun r -> r.Text)
        check "paper: the title and the categories are text" (Array.contains "Revenue" texts && Array.contains "Q1" texts && Array.contains "Q3" texts)
        check "paper: the bars are shapes" ((shapes boxes).Length >= 3)
        check "paper: all of it inside its place"
            (shapes boxes |> Array.forall (fun (segments, _) -> points segments |> Array.forall (fun p -> p.X >= -1.0 && p.X <= 301.0 && p.Y >= -1.0 && p.Y <= 201.0)))
    | ValueNone -> check "paper: a chart is drawn" false
    let page = el Kind.Doc [] [ chart ]
    let file = PdfWrite.renderDrawn (ChartElement.draw PdfWrite.advances light fixedData) "Chart" Flow.Setting.a4 (fun _ -> ValueNone) page
    let content = String(file |> Array.map char)
    check "paper: the chart reaches the PDF, its text and its outlines" (content.Contains "(Revenue) Tj" && content.Contains "(Q2) Tj" && content.Contains " c\n")

let run' () : int =
    failures <- 0
    count <- 0
    firstFailure <- 0
    valuesTests ()
    entranceTests ()
    idleTests ()
    editTests ()
    pointerTests ()
    legendTests ()
    resizeTests ()
    kindsTests ()
    chartElementTests ()
    liveElementTests ()
    paperTests ()
    printfn "%d checks, %d failed" count failures
    failures

#if FABLE_COMPILER
let plotlive_run () : int = run' ()
/// how many checks the last run made (the host checks that it is not zero)
let plotlive_checks () : int = count
/// the number of the first check that failed, in the order the .NET run prints them (0: none)
let plotlive_first_failure () : int = firstFailure
#else
[<EntryPoint>]
let main _ = if run' () = 0 then 0 else 1
#endif
