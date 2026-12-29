/// The tests of FSharp.Graphics.Figures: the layouts of graphs, flows, hierarchies, layered charts and the figures of tables, and what all figures share.
module FSharp.Graphics.FiguresTests.Tests

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.Charts
open FSharp.Graphics.Plot
open FSharp.Graphics.Figures
open FSharp.Wasm.Frame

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
let private finite (v: float32) = v - v = 0.0f

let private theme = Theme.dark (FontId 0UL)
let private view = View.make 640.0f 400.0f theme

let private layout (figure: Figure) : Plan = figure.Layout view
let private marks (p: Plan) = p.Target.Marks
let private starting (prefix: string) (p: Plan) : Mark[] = marks p |> Array.filter (fun m -> m.Key.StartsWith prefix)
let private mark (key: string) (p: Plan) : Mark = marks p |> Array.find (fun m -> m.Key = key)
let private has (key: string) (p: Plan) : bool = marks p |> Array.exists (fun m -> m.Key = key)
let private unique (p: Plan) = (marks p |> Array.map (fun m -> m.Key) |> Array.distinct |> Array.length) = (marks p).Length
let private sound (p: Plan) =
    (marks p).Length > 0 && unique p
    && marks p |> Array.forall (fun m -> Array.forall finite m.Geo && (m.Origin.Length = 0 || m.Origin.Length = m.Geo.Length))
let private inRoom (p: Plan) =
    marks p
    |> Array.forall (fun m ->
        match m.Kind with
        | DotMark | LabelMark -> m.Geo.[0] >= 0.0f && m.Geo.[0] <= 640.0f && m.Geo.[1] >= 0.0f && m.Geo.[1] <= 400.0f
        | RectMark -> m.Geo.[0] >= -0.5f && m.Geo.[1] >= -0.5f && m.Geo.[0] + m.Geo.[2] <= 640.5f && m.Geo.[1] + m.Geo.[3] <= 400.5f
        | _ -> true)

/// What is under the middle of a mark.
let private over (p: Plan) (m: Mark) : Hover option = Plot.hover p p.Target (Mark.anchor m)

let private net =
    Network.make [] [ "a", "b", 4.0; "a", "c", 2.0; "b", "d", 3.0; "c", "d", 1.0; "d", "e", 5.0; "f", "g", 1.0 ]

// ---- graphs -----------------------------------------------------------------------------------------------------------------------

let private layouts =
    [ "force", Layouts.force; "circular", Layouts.circular; "grid", Layouts.grid; "tree", Layouts.tree; "radial", Layouts.radial
      "layered", Layouts.layered; "across", Layouts.layeredAcross; "arc", Layouts.arc ]

let layoutTests () =
    for name, l in layouts do
        let at = l.Place net
        check ("layout " + name + ": a finite place for every node") (at.Length = 7 && at |> Array.forall (fun p -> finite p.X && finite p.Y))
        check ("layout " + name + ": no two at one place") (at |> Array.forall (fun p -> at |> Array.filter (fun q -> Vec2.distance p q < 0.001f) |> Array.length = 1))
        check ("layout " + name + ": the same again") (l.Place net = at)
        check ("layout " + name + ": no nodes, no places") (l.Place Network.empty |> Array.isEmpty)
    let at = Layouts.tree.Place net
    check "layout tree: a child is a level below its parent" (at.[1].Y > at.[0].Y && at.[3].Y > at.[1].Y && at.[4].Y > at.[3].Y)
    let down = Layouts.layered.Place net
    check "layout layered: every link runs down" (Array.init (Network.edges net) id |> Array.forall (fun e -> down.[net.To.[e]].Y > down.[net.From.[e]].Y))
    let ring = Layouts.circular.Place net
    check "layout circular: all on one circle" (ring |> Array.forall (fun p -> near 0.001f (MathF.Sqrt(p.X * p.X + p.Y * p.Y)) 1.0f))
    let many = Network.make [] [ for i in 1 .. 1999 -> "n" + string (i / 2), "n" + string i, 1.0 ]
    check "layout force: two thousand nodes are all placed" (Layouts.force.Place many |> Array.forall (fun p -> finite p.X && finite p.Y))

let graphTests () =
    let p = Graph.create net |> Graph.title "G" |> Graph.figure |> layout
    check "graph: sound" (sound p && inRoom p)
    check "graph: a dot and a name for every node, a line for every link" ((starting "node/" p).Length = 7 && (starting "name/" p).Length = 7 && (starting "edge/" p).Length = 6)
    check "graph: a link is tied to both its ends" ((mark "edge/a>b#0" p).Ties = [| "a"; "b" |])
    check "graph: it says what it is" (p.Head.Says = "Graph of 7 nodes and 6 links")
    let grouped = Graph.create net |> Graph.groups Graph.components |> Graph.sizes Graph.degree
    let q = Graph.figure grouped |> layout
    check "graph: the groups are the legend" (q.Legend |> Array.map (fun it -> it.Name) = [| "part 1"; "part 2" |])
    check "graph: the more links, the bigger" ((mark "node/d" q).Geo.[2] > (mark "node/e" q).Geo.[2])
    let off = (Graph.figure grouped).Layout(View.toggle view "part 2")
    check "graph: a group switched off takes its nodes and links with it" ((starting "node/" off).Length = 5 && (starting "edge/" off).Length = 5)
    let directed = Graph.create net |> Graph.arrows |> Graph.layout Layouts.layered |> Graph.figure |> layout
    check "graph: an arrow for every link" ((starting "edge/" directed |> Array.filter (fun m -> m.Key.EndsWith "/head")).Length = 6 && sound directed)
    let arcs = Graph.create net |> Graph.layout Layouts.arc |> Graph.figure |> layout
    check "graph: arcs stay inside the chart" (starting "edge/" arcs |> Array.forall (fun m -> m.Geo |> Array.forall (fun v -> v >= 0.0f && v <= 640.0f)))
    let loop = Graph.create (Network.make [] [ "x", "x", 1.0 ]) |> Graph.figure |> layout
    check "graph: a link to itself is not drawn" ((starting "edge/" loop).Length = 0 && (starting "node/" loop).Length = 1)
    let nothing = Graph.create Network.empty |> Graph.figure |> layout
    check "graph: no nodes, no marks" ((marks nothing).Length = 0)

// ---- what every figure shares -----------------------------------------------------------------------------------------------------

let sharedTests () =
    let p = Graph.create net |> Graph.layout Layouts.circular |> Graph.figure |> layout
    let h = over p (mark "node/a" p)
    check "hover: the node under the pointer" (match h with Some h -> h.Key = "node/a" && h.Ties = [| "a" |] | None -> false)
    let dimmed (s: Scene) =
        let rec count (s: Scene) =
            match s with
            | Group items -> items |> List.sumBy count
            | Semantic(_, child) -> count child
            | _ -> 1
        count s
    check "selection: the scene is drawn with and without it" (dimmed (Plot.sceneWith [| "a" |] p p.Target None) = dimmed (Plot.sceneWith [||] p p.Target None))
    check "selection: flipping a name twice leaves none" ((View.select (View.select view "a") "a").Selected.Length = 0)
    check "selection: it does not change the layout" (View.same view (View.select view "a"))
    let two = Figure.grid "both" 2 [ Graph.create net |> Graph.title "one" |> Graph.figure; Flow.chord "two" net ]
    let g = two.Layout view
    check "grid: the marks of every part, under their own keys" (sound g && has "p0/node/a" g && has "p1/node/a" g)
    check "grid: a part stays in its cell" (starting "p0/node/" g |> Array.forall (fun m -> m.Geo.[0] <= 320.0f) && starting "p1/node/" g |> Array.forall (fun m -> m.Geo.[0] >= 320.0f))
    check "grid: it says both" (g.Head.Says.StartsWith "one: " && g.Head.Says.Contains ". two: ")
    check "grid: the pointer picks in its part"
        (match over g (mark "p0/node/a" g) with Some h -> h.Key = "p0/node/a" | None -> false)
    check "grid: the same name ties across the parts" ((mark "p0/node/a" g).Ties = (mark "p1/node/a" g).Ties)
    let nested = Figure.grid "" 1 [ two; Flow.matrix "m" net ]
    check "grid: of grids" (sound (nested.Layout view) && has "p0/p1/node/a" (nested.Layout view))
    let plot = Figure.ofSpec (Plot.create |> Plot.categories [ "x"; "y" ] |> Plot.bars "s" [ 1.0; 2.0 ])
    let mixed = (Figure.grid "" 2 [ plot; Chart.create "" |> Chart.add (Layer.trend "t" [| 1.0; 2.0 |]) |> Chart.figure ]).Layout view
    check "grid: the axes of every part keep their own domains" (mixed.Target.Domains.Length >= 12)
    let plotter = Plotter()
    let figure = Graph.create net |> Graph.figure
    plotter.Update(0.0f, view, figure)
    check "plotter: a figure grows in" (plotter.IsAnimating 1.0f && not (plotter.IsAnimating 100000.0f))
    let first = plotter.Plan
    plotter.Update(5.0f, view, figure)
    check "plotter: the same figure again is not laid out again" (obj.ReferenceEquals(first.Value, plotter.Plan.Value))
    plotter.Update(100000.0f, view, Graph.create net |> Graph.layout Layouts.tree |> Graph.figure)
    let halfway = (plotter.Shown 100350.0f).Marks |> Array.find (fun m -> m.Key = "node/a")
    let target = plotter.Plan.Value.Target.Marks |> Array.find (fun m -> m.Key = "node/a")
    check "plotter: the same node moves to its place in the new layout" (not (near 0.01f halfway.Geo.[0] target.Geo.[0]) || not (near 0.01f halfway.Geo.[1] target.Geo.[1]))
    let svg = Svg.document 640.0f 400.0f "sans-serif" (Plot.scene p p.Target None)
    check "svg: a document with shapes, names and a description" (svg.StartsWith "<svg" && svg.EndsWith "</svg>" && svg.Contains "<polygon" && svg.Contains "<circle" && svg.Contains ">a</text>" && svg.Contains "aria-label=")
    check "svg: every number is one" (not (svg.Contains "NaN") && not (svg.Contains "Infinity"))
    let odd = Network.make [ "<a & \"b\">" ] []
    let q = Graph.create odd |> Graph.figure |> layout
    check "svg: a name is escaped" ((Svg.document 640.0f 400.0f "sans-serif" (Plot.scene q q.Target None)).Contains "&lt;a &amp; ")

// ---- flows ------------------------------------------------------------------------------------------------------------------------

let flowTests () =
    let s = Flow.sankey "s" net |> layout
    check "sankey: sound" (sound s && inRoom s)
    check "sankey: a box for every node and a band for every flow" ((starting "node/" s).Length = 7 && (starting "flow/" s).Length = 6)
    let high name = (mark ("node/" + name) s).Geo.[3]
    check "sankey: as high as what passes through" (near 0.5f (high "a") (high "d" * 6.0f / 5.0f))
    check "sankey: a flow runs forward" ((mark "node/a" s).Geo.[0] < (mark "node/b" s).Geo.[0] && (mark "node/b" s).Geo.[0] < (mark "node/d" s).Geo.[0])
    let cyclic = Flow.sankey "c" (Network.make [] [ "a", "b", 1.0; "b", "a", 1.0 ]) |> layout
    check "sankey: a flow that closes a cycle is left out and said" ((starting "flow/" cyclic).Length = 1 && cyclic.Head.Says.Contains "1 that close a cycle")
    let c = Flow.chord "c" net |> layout
    check "chord: sound" (sound c)
    let arcs = starting "node/" c
    let turned = arcs |> Array.sumBy (fun m -> m.Geo.[5] - m.Geo.[4])
    check "chord: the arcs and their gaps make the circle" (near 0.001f (turned + 0.03f * float32 arcs.Length) (MathF.PI * 2.0f))
    check "chord: a ribbon for every flow" ((starting "ribbon/" c).Length = 6)
    let m = Flow.matrix "m" net |> layout
    check "matrix: a cell for every pair that is linked" (sound m && (starting "cell/" m).Length = 6)
    check "matrix: the heavier, the stronger" ((mark "cell/d>e" m).Fill <> (mark "cell/c>d" m).Fill)
    check "flows: nothing flows, nothing breaks" ([ Flow.sankey "" Network.empty; Flow.chord "" Network.empty; Flow.matrix "" Network.empty ] |> List.forall (fun f -> (marks (layout f)).Length = 0))

// ---- hierarchies ------------------------------------------------------------------------------------------------------------------

let private tree = Hierarchy.ofPaths [| [| "eu"; "de" |]; [| "eu"; "fr" |]; [| "us"; "ca" |]; [| "us"; "ny" |]; [| "asia" |] |]
let private leafValues = [| 30.0; 10.0; 40.0; 15.0; 5.0 |]

let treeTests () =
    let sun = Tree.sunburst "s" tree leafValues |> layout
    check "sunburst: sound" (sound sun)
    let angle key = let m = mark key sun in m.Geo.[5] - m.Geo.[4]
    check "sunburst: the first ring is the whole circle" (near 0.01f (angle "h/eu" + angle "h/us" + angle "h/asia") (MathF.PI * 2.0f))
    check "sunburst: angles are the shares" (near 0.01f (angle "h/eu") (MathF.PI * 2.0f * 0.4f))
    check "tree: a part is tied to the path down to it" ((mark "h/eu / de" sun).Ties = [| "eu"; "eu / de" |])
    let ice = Tree.icicle "i" tree leafValues |> layout
    check "icicle: sound, and widths are the shares" (sound ice && near 1.5f ((mark "h/us" ice).Geo.[2] / (mark "h/eu" ice).Geo.[2]) (55.0f / 40.0f) && inRoom ice)
    let map = Tree.treemap "t" tree leafValues |> layout
    let area key = let m = mark key map in m.Geo.[2] * m.Geo.[3]
    check "treemap: sound" (sound map && inRoom map)
    check "treemap: the bigger branch covers more" (area "h/us" > area "h/eu" && area "h/eu" > area "h/asia")
    let inside (inner: string) (outer: string) =
        let a = (mark inner map).Geo
        let b = (mark outer map).Geo
        a.[0] >= b.[0] && a.[1] >= b.[1] && a.[0] + a.[2] <= b.[0] + b.[2] + 0.5f && a.[1] + a.[3] <= b.[1] + b.[3] + 0.5f
    check "treemap: a part lies in its whole" (inside "h/eu / de" "h/eu" && inside "h/us / ny" "h/us")
    // the theme of the tests is dark: the darker colour is the one with the less light
    let light key = let c = (mark key map).Fill in int c.R + int c.G + int c.B
    check "treemap: a block is darker than the parts in it" (light "h/eu" < light "h/eu / de" && light "h/us" < light "h/us / ny")
    let packed = Tree.circles "c" tree leafValues |> layout
    check "circles: sound" (sound packed)
    let circle key = let g = (mark key packed).Geo in Vec2.create g.[0] g.[1], g.[2]
    let apart a b = let (p, r), (q, s) = circle a, circle b in Vec2.distance p q >= r + s - 0.5f
    let within a b = let (p, r), (q, s) = circle a, circle b in Vec2.distance p q + r <= s + 0.5f
    check "circles: siblings do not overlap" (apart "h/eu" "h/us" && apart "h/eu" "h/asia" && apart "h/us" "h/asia" && apart "h/eu / de" "h/eu / fr")
    check "circles: a part lies in its whole" (within "h/eu / de" "h/eu" && within "h/us / ca" "h/us")
    let none = Hierarchy.ofPaths [||]
    check "trees: of nothing" ([ Tree.sunburst "" none [||]; Tree.icicle "" none [||]; Tree.treemap "" none [||]; Tree.circles "" none [||] ] |> List.forall (fun f -> (marks (layout f)).Length = 0))

// ---- layers -----------------------------------------------------------------------------------------------------------------------

let private samples = [| [| 1.0; 2.0; 3.0; 4.0; 100.0 |]; [| 5.0; 5.0; 6.0; 7.0; 8.0; 8.0 |] |]

let layerTests () =
    let chart (layers: Layer list) = Chart.create "c" |> Chart.categories [ "a"; "b" ] |> Chart.addAll layers |> Chart.figure |> layout
    let values = Array.init 500 (fun i -> float (i % 37) + float (i % 11))
    let hist = Chart.create "h" |> Chart.add (Layer.histogram "h" 12 values) |> Chart.figure |> layout
    let counted = starting "bin/" hist |> Array.sumBy (fun m -> Int32.Parse m.Tip.Value)
    check "histogram: sound, and every value in a bin" (sound hist && (starting "bin/" hist).Length = 12 && counted = 500)
    let both = Chart.create "d" |> Chart.add (Layer.histogram "h" 12 values) |> Chart.add (Layer.density "kde" (500.0 * 46.0 / 12.0) values) |> Chart.figure |> layout
    check "histogram and density: two layers, one frame, a legend" (sound both && both.Legend.Length = 2 && has "density/kde" both)
    let top = (mark "density/kde" both).Geo |> Array.indexed |> Array.filter (fun (i, _) -> i % 2 = 1) |> Array.map snd |> Array.min
    check "density: it stays in the plot" (top >= both.Plot.Y - 0.5f)
    let boxes = chart [ Layer.boxes "b" samples ]
    check "boxes: sound, a box each and the far value apart" (sound boxes && (starting "box/b/" boxes).Length = 2 && (starting "out0/b/" boxes).Length = 1)
    check "boxes: the card says the median and the category" ((mark "box/b/0" boxes).Tip.Value.StartsWith "median 3" && (mark "box/b/1" boxes).Tip.Title = "b")
    let violin = chart [ Layer.violins "v" samples ]
    check "violins: sound, a shape and a median each" (sound violin && (starting "violin/" violin).Length = 2 && (starting "median/" violin).Length = 2)
    let swarm = chart [ Layer.swarm "s" [| Array.create 20 1.0; [| 1.0; 2.0 |] |] ]
    let dots = starting "sw0/" swarm
    check "swarm: equal values stand side by side"
        (dots.Length = 20 && dots |> Array.forall (fun a -> dots |> Array.forall (fun b -> a.Key = b.Key || abs (a.Geo.[0] - b.Geo.[0]) >= 5.0f)))
    let ohlc = chart [ Layer.candles "o" [| 10.0; 14.0 |] [| 15.0; 16.0 |] [| 9.0; 8.0 |] [| 14.0; 9.0 |]; Layer.movingAverage "ma" 2 [| 14.0; 9.0 |] ]
    check "candles: up and down in their colours" (sound ohlc && (mark "candle/o/0" ohlc).Fill = theme.Up && (mark "candle/o/1" ohlc).Fill = theme.Down)
    let mean = (mark "line/ma" ohlc).Geo
    check "moving average: under the candles, over the same categories" (mean.Length = 4 && mean.[0] < mean.[2] && mean.[1] < mean.[3])
    let fitted = Chart.create "r" |> Chart.add (Layer.points "p" [| 1.0; 2.0; 3.0 |] [| 2.0; 4.0; 6.0 |]) |> Chart.add (Layer.regression "fit" [| 1.0; 2.0; 3.0 |] [| 2.0; 4.0; 6.0 |]) |> Chart.figure |> layout
    check "regression: the line of the points, and how good" (sound fitted && (mark "fit/fit" fitted).Tip.Title = "r² = 1.000" && (mark "fit/fit" fitted).Tip.Value = "y = 2 x + 0")
    let band = chart [ Layer.band "range" [| 0.5; 1.5 |] [| 1.0; 2.0 |] [| 3.0; 4.0 |]; Layer.rule "target" 2.5; Layer.dumbbells "d" [| 1.0; 2.0 |] [| 3.0; 1.0 |] ]
    check "band, rule and dumbbells: sound" (sound band && has "band/range" band && has "rule/target" band && (starting "to/" band).Length = 2)
    let river = Chart.create "s" |> Chart.categories [ "a"; "b"; "c" ] |> Chart.addAll (Layer.stream [| "x"; "y" |] [| [| 1.0; 2.0; 1.0 |]; [| 3.0; 1.0; 2.0 |] |]) |> Chart.figure |> layout
    let x = (mark "stream/x" river).Geo
    let y = (mark "stream/y" river).Geo
    check "stream: each series on the one before" (sound river && near 0.5f y.[2 * 6 - 1] x.[1])
    let toggled = (Chart.create "t" |> Chart.add (Layer.trend "u" [| 1.0; 2.0 |]) |> Chart.add (Layer.trend "big" [| 100.0; 200.0 |]) |> Chart.figure).Layout(View.toggle view "big")
    check "layers: one switched off is gone and the axis follows" (not (has "line/big" toggled) && toggled.Target.Domains.[3] < 10.0)
    let empty = chart [ Layer.histogram "h" 0 [||]; Layer.boxes "b" [||]; Layer.violins "v" [| [||] |]; Layer.line "l" [||] [||]; Layer.regression "r" [||] [||] ]
    check "layers: nothing to show, nothing broken" (Array.forall (fun (m: Mark) -> Array.forall finite m.Geo) (marks empty))

// ---- grids and tables -------------------------------------------------------------------------------------------------------------

let private table () =
    Table.make
        [ "region", Texts [| "eu"; "eu"; "us"; "us"; "eu" |]
          "quarter", Texts [| "q1"; "q2"; "q1"; "q2"; "q1" |]
          "sales", Floats [| 1.0; 2.0; 3.0; 4.0; 5.0 |]
          "units", Ints [| 1L; 1L; 2L; 2L; 3L |] ]

let gridTests () =
    let heat = Grid.heatmap "h" [| "r1"; "r2" |] [| "c1"; "c2" |] [| [| 1.0; 2.0 |]; [| nan; 4.0 |] |] |> layout
    check "heatmap: a cell for every value there is" (sound heat && (starting "cell/" heat).Length = 3 && inRoom heat)
    // 1970-01-05 was a Monday
    let cal = Grid.calendar "c" [| 4; 5; 11; 370 |] [| 1.0; 2.0; 3.0; 4.0 |] |> layout
    let day key = (mark key cal).Geo
    check "calendar: a column a week, a row a weekday" (sound cal && near 0.01f (day "day/1970-01-05").[0] ((day "day/1970-01-12").[0] - ((day "day/1970-01-12").[0] - (day "day/1970-01-05").[0])))
    check "calendar: the next day is below, the next week beside"
        ((day "day/1970-01-06").[1] > (day "day/1970-01-05").[1] && near 0.01f (day "day/1970-01-06").[0] (day "day/1970-01-05").[0]
         && (day "day/1970-01-12").[0] > (day "day/1970-01-05").[0] && near 0.01f (day "day/1970-01-12").[1] (day "day/1970-01-05").[1])
    check "calendar: a band a year" (has "year/1970" cal && has "year/1971" cal && (day "day/1971-01-06").[1] > (day "day/1970-01-06").[1])
    let par = Grid.parallel' "p" [| "a"; "b"; "c" |] [| "x"; "y" |] [| "g"; "h" |] [| [| 1.0; 2.0; 3.0 |]; [| 3.0; 1.0; 2.0 |] |] |> layout
    check "parallel: a line an item, tied to it and its group" (sound par && (starting "item/" par).Length = 2 && (mark "item/x" par).Ties = [| "x"; "g" |] && par.Legend.Length = 2)

let tableTests () =
    match table () with
    | Error e -> check ("table: " + e) false
    | Ok t ->
        match Tables.pivot "region" "quarter" "sales" t with
        | Ok(rows, cols, cells) ->
            check "pivot: sums by both, in the order of appearance" (rows = [| "eu"; "us" |] && cols = [| "q1"; "q2" |] && cells.[0].[0] = 6.0 && cells.[1].[1] = 4.0)
        | Error e -> check ("pivot: " + e) false
        match Tables.series BarChart "quarter" "region" "sales" t with
        | Ok spec -> check "series: one for every value of the column" (spec.Categories = [| "q1"; "q2" |] && spec.Series.Length = 2 && spec.Series.[0].Ys = [| 6.0; 2.0 |])
        | Error e -> check ("series: " + e) false
        match Tables.columns LineChart "region" [ "sales"; "units" ] t with
        | Ok spec -> check "columns: one for every column" (spec.Categories = [| "eu"; "us" |] && spec.Series.[0].Ys = [| 8.0; 7.0 |] && spec.Series.[1].Ys = [| 5.0; 4.0 |])
        | Error e -> check ("columns: " + e) false
        match Tables.samples "region" "sales" t with
        | Ok(groups, found) -> check "samples: the values of every group" (groups = [| "eu"; "us" |] && found.[0] = [| 1.0; 2.0; 5.0 |])
        | Error e -> check ("samples: " + e) false
        match Tables.facet "f" 2 "region" (fun name part -> Chart.create name |> Chart.add (Layer.trend "sales" (Table.floats "sales" part)) |> Chart.figure) t with
        | Ok f -> check "facet: a chart for every value" (let p = layout f in has "p0/line/sales" p && has "p1/line/sales" p)
        | Error e -> check ("facet: " + e) false
        check "tables: a column that is not there is an error" (match Tables.pivot "nope" "quarter" "sales" t with Error e -> e.Contains "nope" | Ok _ -> false)
        check "tables: a text is not a number" (match Tables.samples "region" "quarter" t with Error e -> e.Contains "not a number" | Ok _ -> false)
        match Table.hierarchy [ "region"; "quarter" ] (Some "sales") t with
        | Ok(h, v) -> check "tables: a hierarchy of the table is a figure" (has "h/eu / q1" (Tree.treemap "t" h v |> layout))
        | Error e -> check ("hierarchy: " + e) false
        match Network.ofTable "region" "quarter" (Some "sales") t with
        | Ok n -> check "tables: a network of the table is a figure" ((starting "flow/" (Flow.sankey "s" n |> layout)).Length > 0)
        | Error e -> check ("network: " + e) false

// ── maps ─────────────────────────────────────────────────────────────────────────────────────────────────

/// Two squares: one with a hole, and one apart; named the two ways GeoJSON names things.
let private squares =
    """{"type":"FeatureCollection","features":[
      {"type":"Feature","properties":{"name":"West"},"geometry":{"type":"Polygon","coordinates":[[[0,0],[40,0],[40,40],[0,40],[0,0]],[[10,10],[10,30],[30,30],[30,10],[10,10]]]}},
      {"type":"Feature","id":"East","geometry":{"type":"MultiPolygon","coordinates":[[[[60,0],[100,0],[100,40],[60,40],[60,0]]],[[[110,0],[120,0],[120,10],[110,0]]]]}},
      {"type":"Feature","properties":{"name":"A point"},"geometry":{"type":"Point","coordinates":[1,2]}}]}"""

/// The same border once: two unit squares side by side, the second goes along the shared arc backwards.
let private topology =
    """{"type":"Topology","transform":{"scale":[2,2],"translate":[10,20]},
        "arcs":[[[1,0],[0,1]],[[1,1],[-1,0],[0,-1],[1,0]],[[1,0],[1,0],[0,1],[-1,0]]],
        "objects":{"cells":{"type":"GeometryCollection","geometries":[
          {"type":"Polygon","arcs":[[0,1]],"properties":{"name":"left"}},
          {"type":"Polygon","arcs":[[2,-1]],"id":7}]}}}"""

let private regionsOf (text: string) : Region[] =
    match Geo.read "" text with
    | Ok r -> r
    | Error _ -> [||]

let private geoTests () =
    let regions = regionsOf squares
    check "geojson: what has an area is a region" (regions.Length = 2 && regions.[0].Name = "West" && regions.[1].Name = "East")
    check "geojson: holes and parts are kept" (regions.[0].Polygons.Length = 1 && regions.[0].Polygons.[0].Length = 2 && regions.[1].Polygons.Length = 2)
    let cells = regionsOf topology
    check "topojson: names and ids" (cells.Length = 2 && cells.[0].Name = "left" && cells.[1].Name = "7")
    let ring = if cells.Length = 2 then cells.[1].Polygons.[0].[0] else [||]
    check "topojson: steps on a grid, an arc backwards, the joint once"
        (ring.Length = 5 && ring.[0] = Geo.at 12.0f 20.0f && ring.[1] = Geo.at 14.0f 20.0f && ring.[2] = Geo.at 14.0f 22.0f && ring.[3] = Geo.at 12.0f 22.0f && ring.[4] = ring.[0])
    let across =
        regionsOf """{"type":"Polygon","coordinates":[[[170,0],[-170,0],[-170,10],[170,10],[170,0]]]}"""
    let lons (ring: LonLat[]) = ring |> Array.map (fun p -> p.Lon)
    check "an area across the 180th meridian is its two halves"
        (across.Length = 1 && across.[0].Polygons.Length = 2
         && across.[0].Polygons |> Array.forall (fun p -> let l = lons p.[0] in Array.max l - Array.min l = 10.0f && Array.max (Array.map abs l) = 180.0f))
    let cap = regionsOf """{"type":"Polygon","coordinates":[[[-180,-80],[-60,-70],[60,-75],[180,-80],[-180,-80]]]}"""
    let around = regionsOf """{"type":"Polygon","coordinates":[[[0,-70],[120,-70],[-120,-70],[0,-70]]]}"""
    check "a ring around a pole is closed over it"
        (cap.[0].Polygons.Length = 1 && around.[0].Polygons |> Array.forall (fun p -> p.[0] |> Array.forall (fun q -> abs q.Lon <= 180.0f)))
    check "a layer that is not there is an error" (match Geo.read "roads" topology with Error _ -> true | Ok _ -> false)
    check "what is no geometry is an error" (match Geo.read "" "[1,2]", Geo.read "" "{" with Error _, Error _ -> true | _ -> false)
    let size (p: Projection) (lat: float32) =
        let a = p.Place(Geo.at 0.0f lat)
        let b = p.Place(Geo.at 10.0f lat)
        let c = p.Place(Geo.at 0.0f (lat + 1.0f))
        (b.X - a.X) * (a.Y - c.Y)
    check "equal earth keeps the areas" (abs (size Projection.equalEarth 60.0f / size Projection.equalEarth 0.0f - 0.495f) < 0.03f)
    check "mercator stretches them" (size Projection.mercator 60.0f / size Projection.mercator 0.0f > 1.9f)
    check "mercator stays finite at the poles" (finite (Projection.mercator.Place(Geo.at 0.0f 90.0f)).Y)
    check "north is up" (Projection.all |> Array.forall (fun p -> (p.Place(Geo.at 5.0f 50.0f)).Y < (p.Place(Geo.at 5.0f 40.0f)).Y))

let private atlas =
    Atlas.create "Sales" (regionsOf squares)
    |> Atlas.projection Projection.equirectangular
    |> Atlas.values [ "West", 10.0; "East", 30.0; "Nowhere", 5.0 ]
    |> Atlas.places [ { Name = "Alpha"; At = Geo.at 5.0f 5.0f; Value = 4.0 }; { Name = "Beta"; At = Geo.at 80.0f 20.0f; Value = 16.0 } ]
    |> Atlas.flows [ { From = "Alpha"; To = "Beta"; Value = 9.0 }; { From = "Alpha"; To = "Gamma"; Value = 1.0 } ]

let private atlasTests () =
    let p = layout (Atlas.figure atlas)
    check "a map is sound" (sound p)
    let west = mark "area/West/0" p
    let east = mark "area/East/0" p
    check "the values colour the areas" (west.Fill <> east.Fill && west.Tip.Value = "10" && east.Tip.Value = "30")
    check "the key runs from the lowest to the highest" (has "key/0" p && (mark "key/lo" p).Text = "10" && (mark "key/hi" p).Text = "30")
    check "the description counts what has no place" ((p.Head.Says.Contains "1 value for no area") && (p.Head.Says.Contains "1 flow without both places"))
    check "every point of an area is in the room"
        (marks p |> Array.forall (fun m -> m.Kind <> PolyMark || (m.Geo |> Array.forall (fun v -> v >= -0.5f && v <= 640.5f))))
    // the corners of West on the screen, from its border
    let border = (mark "area/West/0/border/0" p).Geo
    let at (fx: float32) (fy: float32) =
        let xs = Array.init (border.Length / 2) (fun i -> border.[2 * i])
        let ys = Array.init (border.Length / 2) (fun i -> border.[2 * i + 1])
        Vec2.create (Array.min xs + (Array.max xs - Array.min xs) * fx) (Array.min ys + (Array.max ys - Array.min ys) * fy)
    let under (q: Vec2) = match Plot.hover p p.Target q with Some h -> h.Ties | None -> [||]
    check "the pointer finds the area" (under (at 0.1f 0.5f) = [| "West" |])
    check "the hole of an area is not the area" (under (at 0.5f 0.5f) = [||])
    let lane = mark "flow/Alpha/Beta" p
    check "a flow ties its ends and needs both" (lane.Ties = [| "Alpha"; "Beta" |] && not (has "flow/Alpha/Gamma" p))
    let a = mark "place/Alpha" p
    let b = mark "place/Beta" p
    check "a place is as large as its value" (abs (b.Geo.[2] / a.Geo.[2] - 2.0f) < 0.05f)
    check "places are named" (has "place/Beta/label" p)
    check "a place says its value beside its name" ((mark "place/Beta/label" p).Text.StartsWith "Beta  16")
    // a label that does not fit with its value still names
    let long = Kit.label "long" (Vec2.create 0.0f 20.0f) 12.0f theme.Text "Product sales  97.39M"
    let narrow = Kit.declutter (Rect.create 0.0f 0.0f 100.0f 40.0f) [] [] [| [ { At = Vec2.create 2.0f 20.0f; Align = TextAlign.Left } ], [ long; { long with Text = "Product sales" } ] |]
    check "a label takes the shorter text where the longer has no room" (narrow.Length = 1 && narrow.[0].Text = "Product sales")
    check "the legend has the kinds" ((p.Legend |> Array.map (fun i -> i.Name)) = [| "areas"; "places"; "flows" |])
    let without (kind: string) = (Atlas.figure atlas).Layout { view with Hidden = [| kind |] }
    check "a kind can be switched off" (not (has "flow/Alpha/Beta" (without "flows")) && not (has "place/Alpha" (without "places")) && not (has "key/0" (without "areas")))
    let signed = layout (Atlas.figure (atlas |> Atlas.values [ "West", -5.0; "East", 5.0 ]))
    check "both sides of zero are two hues" ((mark "area/West/0" signed).Fill.R > (mark "area/West/0" signed).Fill.G && (mark "area/East/0" signed).Fill.G > (mark "area/East/0" signed).Fill.R)
    let bare = layout (Atlas.figure (Atlas.create "Bare" (regionsOf squares)))
    check "a map without values has no key and no legend" (sound bare && bare.Legend.Length = 0 && not (has "key/0" bare))
    check "an empty map is a plan" ((marks (layout (Atlas.figure (Atlas.create "Nothing" [||])))).Length = 0)

/// Labels keep clear of links, on fixed layouts: the same ones with and without the links given to `declutter`.
let private clutterTests () =
    let room = Rect.create 0.0f 0.0f 640.0f 400.0f
    let size = 12.0f
    let name (text: string) = { Kit.label text Vec2.zero size theme.Text text with Ties = [| text |] }
    let line (key: string) (points: (float32 * float32) list) = Kit.line key [| for x, y in points -> Vec2.create x y |] 1.0f theme.Muted
    let spot (x: float32) (y: float32) : Kit.Spot = { At = Vec2.create x y; Align = TextAlign.Left }
    let at (m: Mark) = m.Geo.[0], m.Geo.[1]
    let one (links: Mark list) (spots: Kit.Spot list) = Kit.declutter room [] links [| spots, [ name "alpha" ] |] |> Array.map at
    let across = line "across" [ 0.0f, 100.0f; 200.0f, 100.0f ]
    let second = line "second" [ 0.0f, 140.0f; 200.0f, 140.0f ]
    check "clutter: a label takes the spot that is clear of the link" (one [ across ] [ spot 10.0f 100.0f; spot 10.0f 140.0f ] = [| 10.0f, 140.0f |])
    check "clutter: a link that only passes by moves nothing" (one [ line "by" [ 0.0f, 80.0f; 200.0f, 80.0f ] ] [ spot 10.0f 100.0f; spot 10.0f 140.0f ] = [| 10.0f, 100.0f |])
    check "clutter: where no spot is clear, the fewest links" (one [ across; line "both" [ 0.0f, 101.0f; 200.0f, 101.0f ]; second ] [ spot 10.0f 100.0f; spot 10.0f 140.0f ] = [| 10.0f, 140.0f |])
    check "clutter: among equals the preferred spot, and the label stays" (one [ across; second ] [ spot 10.0f 100.0f; spot 10.0f 140.0f ] = [| 10.0f, 100.0f |])
    let band = Kit.polygon "band" [| Vec2.create 0.0f 60.0f; Vec2.create 300.0f 60.0f; Vec2.create 300.0f 130.0f; Vec2.create 0.0f 130.0f |] Vec2.zero theme.Muted
    check "clutter: inside a band is on it" (one [ band ] [ spot 10.0f 100.0f; spot 10.0f 200.0f ] = [| 10.0f, 200.0f |])
    // a mesh of links under a lattice of labels, from a fixed congruential sequence: the same layout under .NET and as WebAssembly
    let mutable state = 7u
    let next (upto: float32) =
        state <- state * 1664525u + 1013904223u
        float32 (state >>> 16) / 65536.0f * upto
    let links = [ for i in 0 .. 79 -> line (string i) [ next 640.0f, next 400.0f; next 640.0f, next 400.0f ] ]
    let labels =
        [| for i in 0 .. 59 ->
             let x, y = 20.0f + float32 (i % 8) * 75.0f, 20.0f + float32 (i / 8) * 48.0f
             [ spot x y; spot x (y + 14.0f); spot x (y - 14.0f); spot (x - 30.0f) y ], [ name ("n" + string i) ] |]
    let boxes (marks: Mark[]) = marks |> Array.map (fun m -> Kit.boxOf m.Size m.Text { At = Vec2.create m.Geo.[0] m.Geo.[1]; Align = m.Align })
    let crossings (marks: Mark[]) =
        boxes marks
        |> Array.sumBy (fun box -> links |> List.filter (fun l -> Rect.crosses (Vec2.create l.Geo.[0] l.Geo.[1]) (Vec2.create l.Geo.[2] l.Geo.[3]) box) |> List.length)
    let before = Kit.declutter room [] [] labels
    let after = Kit.declutter room [] links labels
    printfn "clutter: %d labels, %d label/link crossings without links given, %d with" after.Length (crossings before) (crossings after)
    check "clutter: no label is lost" ((after |> Array.map (fun m -> m.Text)) = (before |> Array.map (fun m -> m.Text)))
    check "clutter: fewer crossings, by a third at least" (crossings after * 3 <= crossings before * 2)
    let placed = boxes after
    check "clutter: no label covers another" (seq { 0 .. placed.Length - 1 } |> Seq.forall (fun i -> seq { i + 1 .. placed.Length - 1 } |> Seq.forall (fun j -> not (Rect.overlaps placed.[i] placed.[j]))))

let private worldTests () =
    let countries = World.countries ()
    check "the countries of the world" (countries.Length = 177)
    check "found by name" (countries |> Array.exists (fun r -> r.Name = "Germany") && countries |> Array.exists (fun r -> r.Name = "United States of America"))
    check "all on the globe"
        (countries |> Array.forall (fun r -> r.Polygons |> Array.forall (Array.forall (Array.forall (fun q -> abs q.Lon <= 180.01f && abs q.Lat <= 90.01f)))))
    check "without Antarctica" ((World.inhabited ()).Length = 176)
    let p = layout (Atlas.figure (Atlas.create "World" (World.inhabited ()) |> Atlas.values [ "Germany", 1.0 ]))
    check "the world is a sound map" (sound p)
    check "no outline of the world runs across the whole map"
        (countries |> Array.forall (fun c ->
            c.Polygons |> Array.forall (fun polygon ->
                polygon |> Array.forall (fun ring ->
                    ring |> Array.pairwise |> Array.forall (fun (a, b) -> abs (a.Lon - b.Lon) <= 180.0f || abs a.Lat >= 89.0f)))))
    let sales = Table.make [ "country", Texts [| "Germany"; "France"; "Germany" |]; "sales", Floats [| 1.0; 2.0; 3.0 |] ]
    check "the values of a table colour a map" (sales |> Result.bind (Tables.values "country" "sales") = Ok [| "Germany", 4.0; "France", 2.0 |])

let private runAll () =
    failures <- 0
    count <- 0
    firstFailure <- 0
    layoutTests ()
    graphTests ()
    sharedTests ()
    flowTests ()
    treeTests ()
    layerTests ()
    gridTests ()
    tableTests ()
    geoTests ()
    atlasTests ()
    clutterTests ()
    worldTests ()

let run () : int =
    runAll ()
    printfn "%d checks, %d failed" count failures
    failures
#if FABLE_COMPILER
let figures_run () : int = run ()
/// how many checks the last run made (the host checks that it is not zero)
let figures_checks () : int = count
/// the number of the first check that failed, in the order the .NET run prints them (0: none)
let figures_first_failure () : int = firstFailure
#else
[<EntryPoint>]
let main _ =
    if run () = 0 then 0 else 1
#endif
