/// The module that becomes PlotDemo.wasm: the charts of FSharp.Graphics.Plot and the figures of FSharp.Graphics.Figures on one canvas, every one of them a calc of the data graph.  The numbers of a
/// chart are columns of one document; an edit of them (new data, an undo, a sample that arrives) runs the figure and the chart slides to the new data, a variant is a source that it reads.  The exports are what runtime/gfx.js (`mount`)
/// calls, plus the controls of the page:
///   start()                         bind the canvas, announce the tabs ("tab:<id>", title, what it shows)
///   onResize(w, h, ratio)           CSS size of the canvas and the device pixel ratio
///   onPointer(kind, x, y, button)   kind 0 down, 1 up, 2 move, 3 leave: a card follows the pointer, a click on the legend switches a series off
///   onKey(kind)                     kind 0 down: ← → tabs, V variant, M new data, U undo
///   frame(nowMs)                    one frame of the animation, drawn only while something moves or changed
///   tabCount() / select(i) / selected() / variant(k) / mutate() / undo()
/// and tells the page what it does: "selected", "variants" (the names, and the one that is shown), "edit" (what the last edit cost the data graph), "undo" (how many steps), "stats" (a frame's cost).
module FSharp.Graphics.Browser.PlotDemo

open System
open FSharp.Math
open FSharp.Wasm.Graph
open FSharp.Wasm.Frame
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.Canvas
open FSharp.Graphics.Charts
open FSharp.Graphics.Charts.Live
open FSharp.Graphics.Plot
open FSharp.Graphics.Plot.Live
open FSharp.Graphics.Figures

let private theme = Theme.dark (FontId 0UL)
/// The palette of the figures passes the checks for colour-vision deficiency and contrast on the dark surface.
let private vivid = Theme.vivid (FontId 0UL)

// ---- the data -----------------------------------------------------------------------------------------------------------------------------------------------------------------------

/// A stream of numbers that depends on the data number and on a salt of its own, so that two columns of one data number differ.
let private rng (seed: int) (salt: int) : ChartData.Rng =
    let r = ChartData.Rng(uint32 seed * 2654435761u + uint32 salt * 40503u + 1u)
    // the first numbers of generators with close seeds are close: let them go
    r.Next() |> ignore
    r.Next() |> ignore
    r

/// A column of a chart: its name, and the numbers it holds in data number `seed`.
type Col = { Name: string; Make: int -> float[] }

/// `n` numbers between `lo` and `hi`.
let private uniform (name: string) (salt: int) (n: int) (lo: float) (hi: float) : Col =
    { Name = name
      Make = fun seed ->
        let r = rng seed salt
        Array.init n (fun _ -> lo + float (r.Next()) * (hi - lo)) }

/// A walk of `n` steps from `start`, each at most `step` either way, kept between `lo` and `hi`.
let private walk (name: string) (salt: int) (n: int) (start: float) (step: float) (lo: float) (hi: float) : Col =
    { Name = name
      Make = fun seed ->
        let r = rng seed salt
        let ys = Array.zeroCreate<float> n
        let mutable v = start
        for i in 0 .. n - 1 do
            v <- max lo (min hi (v + (float (r.Next()) - 0.5) * 2.0 * step))
            ys.[i] <- v
        ys }

/// The numbers of another column, scaled and spread: a cloud that has a direction.
let private linked (name: string) (salt: int) (source: Col) (slope: float) (spread: float) : Col =
    { Name = name
      Make = fun seed ->
        let r = rng seed salt
        source.Make seed |> Array.map (fun x -> slope * x + (float (r.Next()) - 0.5) * spread) }

/// What a tab of the demo is: its columns, and the spec that is worked out from them.
type Tab =
    { Id: string
      Title: string
      Covers: string
      /// The names of the variants of the chart (the page's buttons); none when there is one chart.
      Variants: string[]
      Columns: Col[]
      /// A chart whose data arrives: the milliseconds between two samples, and the next numbers (one a column) from the step and the last numbers.
      Stream: (float * (int -> float[] -> float[])) option
      Theme: Theme
      /// The chart of variant `v` over the columns.
      Figure: int -> float[][] -> Figure }

let private figureTab (id: string) (title: string) (covers: string) (variants: string list) (columns: Col list) (figure: int -> float[][] -> Figure) : Tab =
    { Id = id; Title = title; Covers = covers; Variants = Array.ofList variants; Columns = Array.ofList columns; Stream = None; Theme = vivid; Figure = figure }

/// A chart that a `Spec` says.
let private tab (id: string) (title: string) (covers: string) (variants: string list) (columns: Col list) (spec: int -> float[][] -> Spec) : Tab =
    { figureTab id title covers variants columns (fun v c -> Figure.ofSpec (spec v c)) with Theme = theme }

let private streaming (every: float) (next: int -> float[] -> float[]) (t: Tab) : Tab = { t with Stream = Some(every, next) }

let private axisTitle (title: string) (a: AxisSpec) : AxisSpec = { a with Title = title }

// ---- the charts ---------------------------------------------------------------------------------------------------------------------------------------------------------------------

let private tabs : Tab[] =
    [| tab "revenue" "Revenue"
           "Two years of bars and a target line on one scale: side by side, stacked, as shares of the whole, or lying down. New numbers slide the bars to their new height; a click on the legend switches a series off and the others take its place."
           [ "Grouped"; "Stacked"; "Percent"; "Horizontal" ]
           [ uniform "2025" 1 4 3.0 8.0; uniform "2026" 2 4 4.0 9.5; uniform "Target" 3 4 5.0 8.0 ]
           (fun v c ->
               let bars =
                   Plot.create |> Plot.title "Revenue" |> Plot.subtitle "in million EUR"
                   |> Plot.categories [ "Q1"; "Q2"; "Q3"; "Q4" ]
                   |> Plot.bars "2025" c.[0] |> Plot.bars "2026" c.[1]
               match v with
               | 1 -> bars |> Plot.stacked |> Plot.line "Target" c.[2] |> Plot.smooth
               | 2 -> bars |> Plot.percent
               | 3 -> bars |> Plot.horizontal
               | _ -> bars |> Plot.line "Target" c.[2] |> Plot.smooth |> Plot.annotate (HLine(6.0, "Break even", Color.hex 0xF59E0Bu)))

       tab "trend" "Visitors"
           "Three series over twelve months as lines, smooth lines, steps, areas, stacked areas and shares. A line becomes an area by growing in from the axis; a stack is the same numbers laid one on the other."
           [ "Lines"; "Smooth"; "Steps"; "Areas"; "Stacked"; "Percent" ]
           [ walk "Web" 4 12 40.0 9.0 10.0 90.0; walk "App" 5 12 25.0 8.0 5.0 70.0; walk "Partner" 6 12 15.0 5.0 2.0 40.0 ]
           (fun v c ->
               let draw (name: string) (ys: float[]) = if v >= 3 then Plot.area name ys else Plot.line name ys
               let curve = match v with 1 -> Plot.smooth | 2 -> Plot.stepped | _ -> id
               let spec =
                   Plot.create |> Plot.title "Visitors" |> Plot.subtitle "thousands a month"
                   |> Plot.categories [ "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" ]
                   |> draw "Web" c.[0] |> curve |> draw "App" c.[1] |> curve |> draw "Partner" c.[2] |> curve
               match v with
               | 4 -> spec |> Plot.stacked
               | 5 -> spec |> Plot.percent
               | _ -> spec)

       tab "traffic" "Two axes"
           "Visits as bars (or lines, or areas) against the conversion rate as a line on a second axis. The two scales are chosen from the data and move with it."
           [ "Bars"; "Lines"; "Areas" ]
           [ uniform "Visits" 7 8 40.0 120.0; walk "Conversion" 8 8 3.5 1.0 1.5 6.5 ]
           (fun v c ->
               let draw (name: string) (ys: float[]) =
                   match v with
                   | 1 -> Plot.line name ys
                   | 2 -> Plot.area name ys
                   | _ -> Plot.bars name ys
               Plot.create |> Plot.title "Traffic and conversion" |> Plot.subtitle "per week"
               |> Plot.categories [ "W1"; "W2"; "W3"; "W4"; "W5"; "W6"; "W7"; "W8" ]
               |> draw "Visits" c.[0]
               |> Plot.line "Conversion %" c.[1] |> Plot.onSecondary |> Plot.smooth
               |> Plot.yAxis (axisTitle "Visits") |> Plot.y2Axis (axisTitle "Conversion %"))

       tab "campaigns" "Campaigns"
           "Two clouds of points, as dots or as bubbles whose area is a third number. A new set of numbers moves every dot to its new place; the card names the nearest one."
           [ "Scatter"; "Bubble" ]
           (let xN = uniform "x North" 9 28 0.5 9.5
            let xS = uniform "x South" 10 28 0.5 9.5
            [ xN; linked "y North" 11 xN 0.8 4.0; xS; linked "y South" 12 xS 0.45 5.0; uniform "size North" 13 28 1.0 9.0; uniform "size South" 14 28 1.0 9.0 ])
           (fun v c ->
               let spec =
                   Plot.create |> Plot.title "Campaigns" |> Plot.subtitle "spend against revenue"
                   |> Plot.xAxis (axisTitle "Spend") |> Plot.yAxis (axisTitle "Revenue")
               if v = 0 then spec |> Plot.scatter "North" c.[0] c.[1] |> Plot.scatter "South" c.[2] c.[3]
               else spec |> Plot.bubble "North" c.[0] c.[1] c.[4] |> Plot.bubble "South" c.[2] c.[3] c.[5])

       tab "share" "Channels"
           "One column of five numbers, drawn as a donut, a pie, a polar area, a treemap and a funnel: the layout changes, the data does not. A slice that is switched off in the legend leaves the circle to the others."
           [ "Donut"; "Pie"; "Polar"; "Treemap"; "Funnel" ]
           [ uniform "Visits" 15 5 8.0 60.0 ]
           (fun v c ->
               let spec =
                   Plot.create |> Plot.title "Visits by channel" |> Plot.subtitle "share of the month"
                   |> Plot.categories [ "Direct"; "Search"; "Social"; "Email"; "Referral" ]
               match v with
               | 1 -> spec |> Plot.pie "Visits" c.[0]
               | 2 -> spec |> Plot.polar "Visits" c.[0]
               | 3 -> spec |> Plot.treemap "Visits" c.[0]
               | 4 -> spec |> Plot.funnel "Visits" c.[0]
               | _ -> spec |> Plot.donut "Visits" c.[0])

       tab "radar" "Radar"
           "Models compared on six axes: one polygon a series. A third model grows in from the centre; the card reads every value of an axis."
           [ "Two models"; "Three models" ]
           [ uniform "Model A" 16 6 3.0 10.0; uniform "Model B" 17 6 3.0 10.0; uniform "Model C" 18 6 3.0 10.0 ]
           (fun v c ->
               let spec =
                   Plot.create |> Plot.title "Models" |> Plot.subtitle "score out of ten"
                   |> Plot.categories [ "Speed"; "Power"; "Range"; "Comfort"; "Price"; "Safety" ]
                   |> Plot.radar "Model A" c.[0] |> Plot.radar "Model B" c.[1]
               if v = 1 then spec |> Plot.radar "Model C" c.[2] else spec)

       tab "gauges" "Utilisation"
           "Three rings of one gauge: the first outermost. A new reading makes the ring sweep from where it was."
           []
           [ uniform "Line 1" 19 1 20.0 98.0; uniform "Line 2" 20 1 20.0 98.0; uniform "Line 3" 21 1 20.0 98.0 ]
           (fun _ c ->
               Plot.create |> Plot.title "Utilisation" |> Plot.subtitle "per cent of capacity"
               |> Plot.gauge "Line 1" c.[0].[0] 0.0 100.0
               |> Plot.gauge "Line 2" c.[1].[0] 0.0 100.0
               |> Plot.gauge "Line 3" c.[2].[0] 0.0 100.0)

       tab "cash" "Cash flow"
           "A waterfall: what comes in and goes out between an opening balance and a closing one. A change of one number moves every bar after it."
           []
           [ { Name = "Cash"
               Make = fun seed ->
                   let r = rng seed 22
                   Array.init 8 (fun i -> if i = 0 then 10.0 elif i = 7 then 0.0 else -5.0 + float (r.Next()) * 12.0) } ]
           (fun _ c ->
               Plot.create |> Plot.title "Cash flow" |> Plot.subtitle "in million EUR"
               |> Plot.categories [ "Opening"; "Sales"; "Services"; "Costs"; "Staff"; "Tax"; "Other"; "Closing" ]
               |> Plot.waterfall "Cash" c.[0] [ 7 ])

       tab "machine" "A stream"
           "A sample arrives every 0.8 seconds as an edit of the document: the window moves, the bars that stay slide to the left, a new one grows in at the right and one leaves at the left. The data graph runs the spec for the edit and the scene for the frames, and nothing at all while the chart rests."
           []
           [ walk "CPU" 23 24 45.0 9.0 5.0 95.0; walk "Queue" 24 24 20.0 7.0 0.0 60.0 ]
           (fun _ c ->
               let window = 24
               let tail (a: float[]) = if a.Length <= window then a else Array.sub a (a.Length - window) window
               let cpu = tail c.[0]
               let first = c.[0].Length - cpu.Length
               Plot.create |> Plot.title "Machine" |> Plot.subtitle "a sample every 0.8 s"
               |> Plot.categories [ for i in 0 .. cpu.Length - 1 -> "t" + string (first + i + 1) ]
               |> Plot.bars "Queue" (tail c.[1])
               |> Plot.line "CPU %" cpu |> Plot.smooth
               |> Plot.yAxis (fun a -> { a with Min = Some 0.0; Max = Some 100.0 }))
           |> streaming 800.0 (fun step last ->
               let r = rng step 91
               [| max 5.0 (min 95.0 (last.[0] + (float (r.Next()) - 0.5) * 18.0))
                  max 0.0 (min 60.0 (last.[1] + (float (r.Next()) - 0.5) * 14.0)) |]) |]

// ---- the figures --------------------------------------------------------------------------------------------------------------------------------------------------------------------
// What a Spec cannot say: networks, flows, hierarchies and distributions, with the transitions, the card, the legend and the selection that the charts have.

let private services = [| "gateway"; "auth"; "orders"; "billing"; "search"; "catalog"; "stock"; "mail"; "reports"; "users"; "cache"; "queue" |]

/// The calls every data set has; the data number adds some of its own.
let private spine = [| 0, 1; 0, 2; 0, 4; 0, 9; 2, 3; 2, 6; 4, 5; 3, 7; 3, 8; 9, 10; 6, 11; 11, 7 |]

let private meshColumns = [ uniform "calls" 30 spine.Length 1.0 10.0; uniform "caller" 31 5 0.0 11.0; uniform "skip" 32 5 0.0 1.0 ]

let private mesh (c: float[][]) : Network =
    let extra =
        Array.init c.[1].Length (fun i ->
            let a = int c.[1].[i]
            a, a + 1 + int (c.[2].[i] * float (services.Length - 1 - a)))
    let edges = Array.append spine extra
    { Names = services
      From = Array.map fst edges
      To = Array.map snd edges
      Weights = Array.append c.[0] (Array.create extra.Length 3.0) }

let private callGraph (layout: GraphLayout) (n: Network) : Figure =
    Graph.create n
    |> Graph.title "Services" |> Graph.layout layout |> Graph.groups Graph.communities |> Graph.sizes Graph.pageRank |> Graph.arrows |> Graph.labels true
    |> Graph.figure

let private sites = [| "Direct"; "Search"; "Social"; "Home"; "Product"; "Blog"; "Buy"; "Leave" |]
let private paths = [| 0, 3; 0, 4; 1, 3; 1, 4; 1, 5; 2, 5; 2, 3; 3, 4; 3, 7; 4, 6; 4, 7; 5, 4; 5, 7 |]

/// Every product in every region: the rows of a table, the sales of which are a column of the document.
let private cells =
    [| for region in [| "North"; "South"; "West" |] do
           for product in [| "Licences"; "Support"; "Cloud"; "Training" |] -> region, product |]

/// Numbers around `mean`: the sum of six uniform ones is near enough to a normal one.
let private scattered (name: string) (salt: int) (n: int) (mean: float) (spread: float) : Col =
    { Name = name
      Make = fun seed ->
        let r = rng seed salt
        Array.init n (fun _ ->
            let mutable sum = 0.0
            for _ in 1 .. 6 do sum <- sum + float (r.Next())
            mean + (sum - 3.0) * 1.41 * spread) }

/// Read once: the outlines do not depend on the data.
let private world = lazy (World.inhabited ())

let private countries =
    [| "United States of America"; "Canada"; "Mexico"; "Brazil"; "Argentina"; "United Kingdom"; "France"; "Germany"; "Spain"; "Italy"
       "Poland"; "Sweden"; "South Africa"; "Nigeria"; "Egypt"; "India"; "China"; "Japan"; "Indonesia"; "Australia" |]

let private cities =
    [| "Berlin", Geo.at 13.40f 52.52f; "London", Geo.at -0.13f 51.51f; "New York", Geo.at -74.01f 40.71f; "Austin", Geo.at -97.74f 30.27f
       "Singapore", Geo.at 103.82f 1.35f; "Tokyo", Geo.at 139.69f 35.68f |]

let private lanes = [| 0, 1; 1, 2; 2, 3; 2, 4; 4, 5; 0, 4 |]

let private figures : Tab[] =
    [| figureTab "network" "Network"
           "The calls between services as a graph: forces, layers, rings, a circle or arcs. Another layout is the same nodes on the move; colour is the community, size the page rank."
           [ "Force"; "Layered"; "Radial"; "Circular"; "Arcs" ]
           meshColumns
           (fun v c -> callGraph [| Layouts.force; Layouts.layered; Layouts.radial; Layouts.circular; Layouts.arc |].[v] (mesh c))

       figureTab "linked" "Linked"
           "The same calls as a graph and as a matrix in one grid: point at a service and its calls light up in both; a click keeps it lit."
           []
           meshColumns
           (fun _ c ->
               let n = mesh c
               Figure.grid "Services, linked" 2 [ callGraph Layouts.force n; Flow.matrix "Calls" n ])

       figureTab "flows" "Flows"
           "Where visits come from and where they end: a Sankey diagram, a chord diagram or a matrix of the same network."
           [ "Sankey"; "Chord"; "Matrix" ]
           [ uniform "visits" 33 paths.Length 5.0 40.0 ]
           (fun v c ->
               let n = { Names = sites; From = Array.map fst paths; To = Array.map snd paths; Weights = c.[0] }
               [| Flow.sankey; Flow.chord; Flow.matrix |].[v] "Visits" n)

       figureTab "hierarchy" "Hierarchy"
           "Sales by region and product, grouped by the data layer: as a sunburst, icicles, a treemap or packed circles."
           [ "Sunburst"; "Icicle"; "Treemap"; "Circles" ]
           [ uniform "sales" 34 cells.Length 2.0 30.0 ]
           (fun v c ->
               Table.make [ "region", Texts(Array.map fst cells); "product", Texts(Array.map snd cells); "sales", Floats c.[0] ]
               |> Result.bind (Table.hierarchy [ "region"; "product" ] (Some "sales"))
               |> function
                  | Ok(tree, values) -> [| Tree.sunburst; Tree.icicle; Tree.treemap; Tree.circles |].[v] "Sales" tree values
                  | Error e -> Figure.ofSpec (Plot.create |> Plot.title e))

       figureTab "distribution" "Distribution"
           "Three samples of a latency as layers of one frame: boxes, violins, every single value, or the values over the boxes."
           [ "Boxes"; "Violins"; "Swarm"; "Both" ]
           [ scattered "control" 35 60 50.0 12.0; scattered "A" 36 60 58.0 9.0; scattered "B" 37 60 44.0 15.0 ]
           (fun v c ->
               let layers =
                   match v with
                   | 1 -> [ Layer.violins "latency" c ]
                   | 2 -> [ Layer.swarm "samples" c ]
                   | 3 -> [ Layer.boxes "quartiles" c; Layer.swarm "samples" c ]
                   | _ -> [ Layer.boxes "quartiles" c ]
               Chart.create "Latency in ms"
               |> Chart.categories [ "control"; "A"; "B" ]
               |> Chart.addAll layers
               |> Chart.figure)

       figureTab "map" "Map"
           "Countries filled by a value, cities sized by theirs and what goes between them, on three projections: point at a city and its routes light up."
           [ "Equal Earth"; "Mercator"; "Flat" ]
           [ uniform "market" 38 countries.Length 5.0 95.0; uniform "office" 39 cities.Length 5.0 40.0; uniform "traffic" 40 lanes.Length 2.0 30.0 ]
           (fun v c ->
               Atlas.create "Markets and offices" (world.Force())
               |> Atlas.projection [| Projection.equalEarth; Projection.mercator; Projection.equirectangular |].[v]
               |> Atlas.values (Array.zip countries c.[0])
               |> Atlas.places (Array.mapi (fun i (name, at) -> { Name = name; At = at; Value = c.[1].[i] }) cities)
               |> Atlas.flows (Array.mapi (fun i (a, b) -> { From = fst cities.[a]; To = fst cities.[b]; Value = c.[2].[i] }) lanes)
               |> Atlas.figure) |]

/// The charts, then the figures.
let private all : Tab[] = Array.append tabs figures

// ---- a tab that is shown -------------------------------------------------------------------------------------------------------------------------------------------------------

/// A tab that has been shown: its node in the document, the source of its variant and the chart on them.
type Shown(doc: Doc, tab: Tab, seed: int, w: float32, h: float32, now: float32) =
    let node =
        let made = ref 0
        doc.Edit("make " + tab.Id, fun tx ->
            made.Value <- tx.Create tab.Id
            for c in tab.Columns do tx.Append(made.Value, c.Name, c.Make seed)) |> ignore
        made.Value
    let variant = Source<int>(doc.Engine, 0, fun a b -> a = b)
    let columns = tab.Columns |> Array.map (fun c -> PlotLive.values doc node c.Name)
    let figure = Live.derived doc (Figure.ofSpec Spec.empty) (fun () -> tab.Figure variant.Value (columns |> Array.map (fun c -> c.Value)))
    let chart = PlotLive.figure doc figure tab.Theme w h now
    /// What each edit of the user undoes: the inverses, latest last.  A sample that arrives ends it: the inverse of an edit that came before it would write over the new samples.
    let undo = ResizeArray<Patch>()
    let mutable steps = 0
    let mutable lastStep = now

    member _.Tab = tab
    member _.Chart = chart
    member _.Variant = variant.Peek
    member _.Undoable = undo.Count

    /// Every column replaced by the numbers of data number `seed`, in one edit: one flush, and the chart moves once.
    member _.Replace(seed: int) : Flushed =
        let a =
            doc.Edit("data " + string seed, fun tx ->
                for c in tab.Columns do
                    tx.Truncate(node, c.Name, 0)
                    tx.Append(node, c.Name, c.Make seed))
        undo.Add a.Inverse
        a.Flushed

    /// The last edit of the user taken back.
    member _.Undo() : Flushed option =
        if undo.Count = 0 then None
        else
            let inverse = undo.[undo.Count - 1]
            undo.RemoveAt(undo.Count - 1)
            Some (doc.Apply inverse).Flushed

    member _.Pick(k: int) : Flushed =
        variant.Set k |> ignore
        doc.Engine.Flush()

    /// The chart for this size of the canvas.
    member _.Fit(w: float32, h: float32) : unit = chart.Resize(w, h) |> ignore

    /// A sample arrives when its time has come (a tab that has no stream does nothing).
    member _.Tick(now: float32) : Flushed option =
        match tab.Stream with
        | Some (every, next) when float (now - lastStep) >= every ->
            lastStep <- now
            steps <- steps + 1
            let last = tab.Columns |> Array.map (fun c -> let n = doc.Count(node, c.Name) in if n = 0 then 0.0 else (doc.Data(node, c.Name)).[n - 1])
            let sample = next steps last
            undo.Clear()
            Some (doc.Edit("sample", fun tx -> tab.Columns |> Array.iteri (fun i c -> tx.Append(node, c.Name, [| sample.[i] |]))).Flushed)
        | _ -> None

// ---- the demo -----------------------------------------------------------------------------------------------------------------------------------------------------------------------

let private flushText (f: Flushed) : string =
    string f.Ran + " of " + string f.Reached + " calcs ran, " + string f.Changed + " changed"

/// The demo: the document, the tabs that were shown, the selection, and the frame plumbing.
type Demo() =
    let host = CanvasHost(CanvasTextEngine())
    let doc = Doc(1)
    let shown : Shown option[] = Array.create all.Length None
    let seeds = Array.create all.Length 1
    let stats = FrameStats(120)
    let mutable index = 0
    /// The time of the first frame: the animations count from it, in a clock that a float32 holds to the millisecond for a long time.
    let mutable origin = -1.0
    let mutable lastStats = -1.0e9
    let mutable drew = false

    let clock (nowMs: float) : float32 = float32 (nowMs - origin)

    let announceEdit (what: string) (f: Flushed) = Gfx.announce "edit" what (flushText f)

    member _.Count = all.Length
    member _.Index = index

    member _.Start() =
        for t in all do Gfx.announce ("tab:" + t.Id) t.Title t.Covers

    /// The canvas has another size: the chart that is shown follows it at once (the others are fitted when they are shown).
    member _.Resize(w: float32, h: float32, r: float32) =
        host.Resize(w, h, r)
        match shown.[index] with
        | Some s ->
            s.Fit(host.Width, host.Height)
            host.Invalidate()
        | None -> ()

    member _.Input(evt: InputEvent) =
        host.Input evt |> ignore
        // a hover is not an event that a handler takes (the page under the chart still gets it), and the card follows it
        host.Invalidate()

    /// The tab `i`, made when it is first shown.
    member private _.Open(i: int, nowMs: float) : Shown =
        match shown.[i] with
        | Some s -> s
        | None ->
            let s = Shown(doc, all.[i], seeds.[i], host.Width, host.Height, clock nowMs)
            shown.[i] <- Some s
            s

    member private this.Announce(s: Shown) =
        Gfx.announce "selected" (string index) all.[index].Id
        Gfx.announce "variants" (String.Join("|", all.[index].Variants)) (string s.Variant)
        Gfx.announce "undo" (string s.Undoable) ""

    member this.Select(i: int, nowMs: float) =
        index <- max 0 (min (all.Length - 1) i)
        let s = this.Open(index, nowMs)
        s.Fit(host.Width, host.Height)
        host.Invalidate()
        this.Announce s

    member this.Variant(k: int, nowMs: float) =
        let s = this.Open(index, nowMs)
        if k >= 0 && k < s.Tab.Variants.Length then
            announceEdit ("variant " + s.Tab.Variants.[k]) (s.Pick k)
            this.Announce s

    member this.Mutate(nowMs: float) =
        let s = this.Open(index, nowMs)
        seeds.[index] <- seeds.[index] + 1
        announceEdit "new data" (s.Replace seeds.[index])
        this.Announce s

    member this.Undo(nowMs: float) =
        let s = this.Open(index, nowMs)
        match s.Undo() with
        | Some f -> announceEdit "undo" f
        | None -> ()
        this.Announce s

    member this.Key(key: string, nowMs: float) =
        let s = this.Open(index, nowMs)
        match key with
        | "ArrowRight" -> this.Select(index + 1, nowMs)
        | "ArrowLeft" -> this.Select(index - 1, nowMs)
        | "v" | "V" when s.Tab.Variants.Length > 0 -> this.Variant((s.Variant + 1) % s.Tab.Variants.Length, nowMs)
        | "m" | "M" -> this.Mutate nowMs
        | "u" | "U" -> this.Undo nowMs
        | _ -> ()

    member this.Frame(nowMs: float) =
        if origin < 0.0 then origin <- nowMs
        if host.Width >= 1.0f && host.Height >= 1.0f then
            let t0 = Gfx.now ()
            let s = this.Open(index, nowMs)
            let now = clock nowMs
            match s.Tick now with
            | Some f -> announceEdit "sample" f
            | None -> ()
            // the chart says whether this frame is owed, the last frame of a transition included
            let owed = s.Chart.Advance now
            drew <- false
            host.Frame(nowMs, owed, 0.0f, fun _ _ ->
                drew <- true
                s.Chart.Scene.Peek)
            if drew then
                stats.Add(Gfx.now () - t0)
                if nowMs - lastStats > 400.0 then
                    lastStats <- nowMs
                    let (median, p95, n) = stats.Summary()
                    Gfx.announce "stats" (Format.fixedPoint 2 median) (Format.fixedPoint 2 p95 + " " + string n)

let private demo = Demo()

[<CompiledName("start")>]
let start () : unit =
    Gfx.init "gfx"
    demo.Start()
    demo.Select(0, Gfx.now ())

[<CompiledName("onResize")>]
let onResize (w: float) (h: float) (ratio: float) : unit = demo.Resize(float32 w, float32 h, float32 ratio)

[<CompiledName("onPointer")>]
let onPointer (kind: int) (x: float) (y: float) (button: int) : unit =
    let p = Vec2.create (float32 x) (float32 y)
    demo.Input(
        match kind with
        | 0 -> PointerDown(p, button)
        | 1 -> PointerUp(p, button)
        | 2 -> PointerMove p
        | _ -> PointerLeave p)

[<CompiledName("onWheel")>]
let onWheel (dx: float) (dy: float) : unit = ()

[<CompiledName("onKey")>]
let onKey (kind: int) : unit =
    let key = Gfx.pendingKey ()
    if kind = 0 then demo.Key(key, Gfx.now ())

[<CompiledName("tabCount")>]
let tabCount () : int = demo.Count

[<CompiledName("selected")>]
let selected () : int = demo.Index

[<CompiledName("select")>]
let select (i: int) : unit = demo.Select(i, Gfx.now ())

[<CompiledName("variant")>]
let variant (k: int) : unit = demo.Variant(k, Gfx.now ())

[<CompiledName("mutate")>]
let mutate () : unit = demo.Mutate(Gfx.now ())

[<CompiledName("undo")>]
let undo () : unit = demo.Undo(Gfx.now ())

[<CompiledName("frame")>]
let frame (nowMs: float) : unit = demo.Frame nowMs
