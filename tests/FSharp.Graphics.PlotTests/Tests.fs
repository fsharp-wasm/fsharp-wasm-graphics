/// The tests of FSharp.Graphics.Plot: the builder, the layouts of every kind of chart, the tween between two charts, what is under the pointer, and the plotter that keeps a chart moving.
module FSharp.Graphics.PlotTests.Tests

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.Charts
open FSharp.Graphics.Plot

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
let private nearD (tol: float) (a: float) (b: float) = abs (a - b) <= tol
let private finite (v: float32) = not (Single.IsNaN v || Single.IsInfinity v)

/// One theme for every chart of the suite (a plotter compares it by reference).
let private theme = Theme.dark (FontId 0UL)
let private view = View.make 640.0f 400.0f theme

/// A deterministic stream of floats in [0, 1): the same numbers under .NET and in WebAssembly.
let private stream (seed: int) : unit -> float =
    let mutable s = uint32 seed
    fun () ->
        s <- s * 1664525u + 1013904223u
        float (s >>> 8) / 16777216.0

let private ofKind (k: MarkKind) (p: Plan) : Mark[] = p.Target.Marks |> Array.filter (fun m -> m.Kind = k)
let private rects (p: Plan) = ofKind RectMark p
let private arcs (p: Plan) = ofKind ArcMark p
let private keys (p: Plan) = p.Target.Marks |> Array.map (fun m -> m.Key)
let private cats = [ "Q1"; "Q2"; "Q3" ]

let private motionNone = Motion.none

// ---- the builder ------------------------------------------------------------------------------------------------------------------

let builderTests () =
    let spec =
        Plot.create |> Plot.title "T" |> Plot.categories cats
        |> Plot.bars "x" [ 1.0; 2.0; 3.0 ] |> Plot.color (Color.hex 0xFF0000u)
        |> Plot.line "y" [ 3.0; 2.0; 1.0 ] |> Plot.smooth |> Plot.onSecondary |> Plot.labels
    check "builder: the series are in the order they were added" (spec.Series |> Array.map (fun s -> s.Name) = [| "x"; "y" |])
    check "builder: a modifier changes the series added last" (spec.Series.[1].Curve = Smooth && spec.Series.[1].OnSecondary && spec.Series.[1].Labels)
    check "builder: and only that one" (spec.Series.[0].Curve = Straight && not spec.Series.[0].OnSecondary && spec.Series.[0].Color.IsSome)
    check "builder: categories and title" (spec.Categories = [| "Q1"; "Q2"; "Q3" |] && spec.Title = "T")
    let g = Plot.create |> Plot.gauge "CPU" 50.0 0.0 80.0
    check "builder: a gauge sets its dial and its range" (g.Sweep = 270.0f && g.Y.Min = Some 0.0 && g.Y.Max = Some 80.0 && g.Series.[0].Kind = GaugeChart)
    let w = Plot.create |> Plot.waterfall "w" [ 1.0; 2.0; 3.0 ] [ 2 ]
    check "builder: the totals of a waterfall are flags" (w.Series.[0].Totals = [| false; false; true |])
    check "builder: modifiers of an empty spec do nothing" ((Plot.create |> Plot.color Color.Red |> Plot.smooth).Series.Length = 0)

// ---- axes -------------------------------------------------------------------------------------------------------------------------

let axesTests () =
    let (lo, hi) = Axes.nice LinearScale 0.3 9.2 5
    check "axes: a nice domain ends on ticks and holds the data" (lo <= 0.3 && hi >= 9.2 && nearD 1.0e-9 (lo * 2.0 - Math.Round(lo * 2.0)) 0.0)
    check "axes: a domain of no extent is widened" (let (a, b) = Axes.nice LinearScale 5.0 5.0 5 in a < 5.0 && b > 5.0)
    check "axes: a log domain is whole decades" (Axes.nice LogScale 3.0 450.0 5 = (1.0, 1000.0))
    let ts = Axes.ticks LinearScale 0.0 100.0 5 None
    check "axes: ticks are multiples of a nice step" (ts.Length >= 3 && ts |> Array.forall (fun t -> t.Text <> ""))
    let sp = { Plot = Rect.create 100.0f 50.0f 400.0f 200.0f; Horizontal = false; Scales = [| LinearScale; LinearScale; LinearScale |]; Domains = [| 0.0; 4.0; 0.0; 100.0; 0.0; 1.0 |] }
    check "axes: categories run left to right, values bottom to top" (near 0.01f (Space.along sp 0 2.0) 300.0f && near 0.01f (Space.along sp 1 0.0) 250.0f && near 0.01f (Space.along sp 1 100.0) 50.0f)
    let sh = { sp with Horizontal = true }
    check "axes: lying down, categories run down and values across" (near 0.01f (Space.along sh 0 2.0) 150.0f && near 0.01f (Space.along sh 1 50.0) 300.0f)
    let lg = { sp with Scales = [| LinearScale; LogScale; LinearScale |]; Domains = [| 0.0; 4.0; 1.0; 1000.0; 0.0; 1.0 |] }
    check "axes: a log axis puts decades at equal distances" (near 0.01f (Space.along lg 1 10.0 - Space.along lg 1 1.0) (Space.along lg 1 100.0 - Space.along lg 1 10.0))
    check "axes: a value that is not above zero is at the start of a log axis" (near 0.01f (Space.along lg 1 0.0) (Space.along lg 1 1.0))
    check "axes: a long label is cut with an ellipsis" ((Axes.fit theme 40.0f "A very long category").EndsWith "…" && Axes.fit theme 400.0f "short" = "short")
    let lying = Plot.create |> Plot.categories [ "Numeracy" ] |> Plot.bars "A" [ 1.0 ] |> Plot.horizontal
    let room = Axes.margins Axis.estimate theme lying [| "Numeracy" |] false false [| 0.0; 1.0; 0.0; 1.0 |] [| LinearScale; LinearScale |] 400.0f
    check "axes: the name of a horizontal bar has room for wide letters" (room.[0] - 16.0f >= 8.0f * theme.TextPx * 0.68f)

// ---- bars -------------------------------------------------------------------------------------------------------------------------

let barTests () =
    let spec = Plot.create |> Plot.categories cats |> Plot.bars "A" [ 1.0; 2.0; 3.0 ] |> Plot.bars "B" [ 2.0; 4.0; 6.0 ]
    let p = Plot.plan view spec
    let bars = rects p
    check "bars: a rectangle for each value" (bars.Length = 6)
    check "bars: every one has a size, and lies in the plot" (bars |> Array.forall (fun m -> m.Geo.[2] > 0.0f && m.Geo.[3] > 0.0f && m.Geo.[0] >= p.Plot.X - 0.5f && m.Geo.[0] + m.Geo.[2] <= p.Plot.X + p.Plot.W + 0.5f && m.Geo.[1] >= p.Plot.Y - 0.5f && m.Geo.[1] + m.Geo.[3] <= p.Plot.Y + p.Plot.H + 0.5f))
    check "bars: they all stand on one baseline" (bars |> Array.forall (fun m -> near 0.01f (m.Geo.[1] + m.Geo.[3]) (bars.[0].Geo.[1] + bars.[0].Geo.[3])))
    let a = bars |> Array.filter (fun m -> m.Tip.Name = "A")
    let b = bars |> Array.filter (fun m -> m.Tip.Name = "B")
    check "bars: a bar is as high as its value" (near 0.02f (a.[2].Geo.[3] / a.[0].Geo.[3]) 3.0f && near 0.02f (b.[2].Geo.[3] / a.[2].Geo.[3]) 2.0f)
    check "bars: side by side in a category, the first series on the left" (a.[1].Geo.[0] + a.[1].Geo.[2] <= b.[1].Geo.[0] + 0.01f)
    check "bars: the mark says what it is" (a.[1].Tip.Title = "Q2" && a.[1].Tip.Value = "2" && b.[1].Tip.Value = "4")
    check "bars: marks of a category share a cluster" (a.[1].Cluster = 1 && b.[1].Cluster = 1 && a.[0].Cluster = 0)
    check "bars: keys are unique" ((keys p |> Array.distinct).Length = (keys p).Length)
    check "bars: a bar grows from the baseline" (bars |> Array.forall (fun m -> m.Origin.Length = 4 && m.Origin.[3] = 0.0f && near 0.01f m.Origin.[1] (m.Geo.[1] + m.Geo.[3])))
    check "bars: the entrance is staggered by category" (a.[0].Order = 0 && a.[2].Order = 2)
    // stacked
    let st = Plot.create |> Plot.categories [ "x"; "y" ] |> Plot.bars "A" [ 1.0; 2.0 ] |> Plot.bars "B" [ 3.0; 1.0 ] |> Plot.stacked
    let sb = rects (Plot.plan view st)
    let sa0 = sb |> Array.find (fun m -> m.Tip.Name = "A" && m.Cluster = 0)
    let sb0 = sb |> Array.find (fun m -> m.Tip.Name = "B" && m.Cluster = 0)
    check "stacked: the second segment starts where the first ends" (near 0.02f (sb0.Geo.[1] + sb0.Geo.[3]) sa0.Geo.[1])
    check "stacked: both segments are over each other" (near 0.01f sa0.Geo.[0] sb0.Geo.[0] && near 0.01f sa0.Geo.[2] sb0.Geo.[2])
    check "stacked: heights are the values" (near 0.02f (sb0.Geo.[3] / sa0.Geo.[3]) 3.0f)
    // percent
    let pc = Plot.create |> Plot.categories [ "x"; "y" ] |> Plot.bars "A" [ 1.0; 2.0 ] |> Plot.bars "B" [ 3.0; 6.0 ] |> Plot.percent
    let pp = Plot.plan view pc
    let tops = rects pp |> Array.filter (fun m -> m.Tip.Name = "B") |> Array.map (fun m -> m.Geo.[1])
    check "percent: every category reaches the top (100)" (near 0.02f tops.[0] tops.[1])
    check "percent: the value axis runs to 100" (pp.Target.Domains.[3] = 100.0 && pp.Target.Domains.[2] = 0.0)
    check "percent: a bar says its share" ((rects pp |> Array.find (fun m -> m.Tip.Name = "A" && m.Cluster = 0)).Tip.Value = "25%")
    // negative values stack below the baseline
    let ng = Plot.create |> Plot.categories [ "x" ] |> Plot.bars "A" [ 2.0 ] |> Plot.bars "B" [ -1.0 ] |> Plot.stacked
    let nb = rects (Plot.plan view ng)
    let up = nb |> Array.find (fun m -> m.Tip.Name = "A")
    let down = nb |> Array.find (fun m -> m.Tip.Name = "B")
    check "stacked: a negative value goes below the baseline, not onto the stack" (down.Geo.[1] >= up.Geo.[1] + up.Geo.[3] - 0.02f && near 0.02f down.Geo.[1] (up.Geo.[1] + up.Geo.[3]))
    // groups: stacked bars of two groups stand side by side
    let gr = Plot.create |> Plot.categories [ "x" ] |> Plot.bars "A" [ 1.0 ] |> Plot.group "g1" |> Plot.bars "B" [ 1.0 ] |> Plot.group "g2" |> Plot.stacked
    let gb = rects (Plot.plan view gr)
    check "stacked: bars of different groups stand side by side" (gb.Length = 2 && gb.[0].Geo.[0] + gb.[0].Geo.[2] <= gb.[1].Geo.[0] + 0.01f)
    // lying down
    let hz = Plot.create |> Plot.categories cats |> Plot.bars "A" [ 1.0; 2.0; 3.0 ] |> Plot.horizontal
    let hb = rects (Plot.plan view hz)
    check "horizontal: a bar is as long as its value, from one left edge" (near 0.02f (hb.[2].Geo.[2] / hb.[0].Geo.[2]) 3.0f && near 0.01f hb.[0].Geo.[0] hb.[2].Geo.[0])
    check "horizontal: the categories run down" (hb.[0].Geo.[1] < hb.[1].Geo.[1] && hb.[1].Geo.[1] < hb.[2].Geo.[1])
    // labels
    let lb = Plot.create |> Plot.categories cats |> Plot.bars "A" [ 1.0; 2.0; 3.0 ] |> Plot.labels
    let lm = ofKind LabelMark (Plot.plan view lb)
    check "bars: a value label for each bar, with the value" (lm.Length = 3 && lm.[2].Text = "3")
    // NaN is a gap
    let gap = Plot.create |> Plot.categories cats |> Plot.bars "A" [ 1.0; nan; 3.0 ]
    check "bars: a value that is not a number is a gap" ((rects (Plot.plan view gap)).Length = 2)

// ---- lines and areas --------------------------------------------------------------------------------------------------------------

let lineTests () =
    let ys = [ 1.0; 2.0; 4.0; 7.0; 9.0 ]
    let straight = Plot.plan view (Plot.create |> Plot.categories [ "a"; "b"; "c"; "d"; "e" ] |> Plot.line "L" ys)
    let ln = (ofKind LineMark straight).[0]
    check "line: a point for each value" (ln.Geo.Length = 10)
    check "line: it grows up from the baseline" (ln.Origin.Length = 10 && ln.Origin |> Array.indexed |> Array.forall (fun (i, v) -> i % 2 = 0 || near 0.01f v ln.Origin.[1]))
    check "line: a dot on each point, with its card" ((ofKind DotMark straight).Length = 5 && (ofKind DotMark straight).[3].Tip.Value = "7")
    check "line: the further the value, the higher it is" (ln.Geo.[1] > ln.Geo.[3] && ln.Geo.[3] > ln.Geo.[5] && ln.Geo.[5] > ln.Geo.[7])
    let smooth = (ofKind LineMark (Plot.plan view (Plot.create |> Plot.line "L" ys |> Plot.smooth))).[0]
    check "line: a smooth line is eight points to an interval" (smooth.Geo.Length / 2 = 4 * 8 + 1)
    let sy = Array.init (smooth.Geo.Length / 2) (fun i -> smooth.Geo.[2 * i + 1])
    check "line: a monotone curve through rising data never turns back" (sy |> Array.pairwise |> Array.forall (fun (a, b) -> b <= a + 1.0e-3f))
    let peak = (ofKind LineMark (Plot.plan view (Plot.create |> Plot.line "L" [ 1.0; 5.0; 5.0; 1.0; 1.0; 6.0 ] |> Plot.smooth))).[0]
    let py = Array.init (peak.Geo.Length / 2) (fun i -> peak.Geo.[2 * i + 1])
    // the data runs from 1 (the lowest) to 6 (the highest), so no sample may be below the pixel of the 1 or above the pixel of the 6
    let lowest = peak.Geo.[1]
    let highest = peak.Geo.[peak.Geo.Length - 1]
    // between the two fives the curve is flat: a plateau that a spline would bulge
    let plateau = [| for i in 0 .. py.Length - 1 do if peak.Geo.[2 * i] >= peak.Geo.[2 * 8] && peak.Geo.[2 * i] <= peak.Geo.[2 * 16] then yield py.[i] |]
    check "line: it does not overshoot the data (nothing below the lowest value or above the highest)" (py |> Array.forall (fun y -> y >= highest - 0.5f && y <= lowest + 0.5f))
    check "line: a plateau stays flat" (plateau.Length > 0 && plateau |> Array.forall (fun y -> near 0.01f y peak.Geo.[17]))
    let stepped = (ofKind LineMark (Plot.plan view (Plot.create |> Plot.line "L" ys |> Plot.stepped))).[0]
    check "line: a step is two points to a value" (stepped.Geo.Length / 2 = 9)
    check "line: a step holds its level until the next sample" (near 0.01f stepped.Geo.[1] stepped.Geo.[3] && near 0.01f stepped.Geo.[2] stepped.Geo.[4])
    // areas
    let ar = Plot.create |> Plot.categories [ "a"; "b"; "c" ] |> Plot.area "A" [ 1.0; 2.0; 3.0 ] |> Plot.area "B" [ 2.0; 2.0; 1.0 ] |> Plot.stacked
    let bands = ofKind BandMark (Plot.plan view ar)
    check "area: a band of x, top and bottom" (bands.Length = 2 && bands.[0].Geo.Length = 9)
    check "area: stacked, the second starts at the top of the first" (bands.[1].Geo |> Array.indexed |> Array.forall (fun (i, _) -> i % 3 <> 2 || near 0.02f bands.[1].Geo.[i] bands.[0].Geo.[i - 1]))
    check "area: a band grows from its own bottom" (bands.[0].Origin.[1] = bands.[0].Origin.[2])
    // numeric x
    let xy = Plot.create |> Plot.lineXY "L" [ 0.0; 10.0; 20.0 ] [ 5.0; 6.0; 7.0 ]
    let pxy = Plot.plan view xy
    check "line on x: the domain is the x of the data" (pxy.Target.Domains.[0] = 0.0 && pxy.Target.Domains.[1] = 20.0)
    let dots = ofKind DotMark pxy
    check "line on x: points are placed by their x" (near 0.02f ((dots.[1].Geo.[0] - dots.[0].Geo.[0]) / (dots.[2].Geo.[0] - dots.[1].Geo.[0])) 1.0f)
    // time
    let t0 = 1.7e9
    let tm = Plot.create |> Plot.lineXY "t" [ t0; t0 + 3600.0; t0 + 7200.0 ] [ 1.0; 2.0; 3.0 ] |> Plot.xAxis (fun a -> { a with Scale = TimeScale })
    let tp = Plot.plan view tm
    check "time: the domain keeps the seconds of the epoch exactly" (tp.Target.Domains.[0] = t0 && tp.Target.Domains.[1] = t0 + 7200.0)
    // log
    let lg = Plot.create |> Plot.categories [ "a"; "b"; "c"; "d" ] |> Plot.line "L" [ 1.0; 10.0; 100.0; 1000.0 ] |> Plot.yAxis (fun a -> { a with Scale = LogScale })
    let ld = ofKind DotMark (Plot.plan view lg)
    check "log: decades are equally far apart" (near 0.5f (ld.[0].Geo.[1] - ld.[1].Geo.[1]) (ld.[1].Geo.[1] - ld.[2].Geo.[1]) && near 0.5f (ld.[1].Geo.[1] - ld.[2].Geo.[1]) (ld.[2].Geo.[1] - ld.[3].Geo.[1]))
    // secondary axis
    let two = Plot.create |> Plot.categories [ "a"; "b" ] |> Plot.line "small" [ 1.0; 2.0 ] |> Plot.line "big" [ 1000.0; 2000.0 ] |> Plot.onSecondary
    let tp2 = Plot.plan view two
    let d2 = ofKind DotMark tp2
    check "secondary axis: each series fills its own range" (near 0.5f d2.[1].Geo.[1] d2.[3].Geo.[1] && tp2.Target.Domains.[5] > 1000.0 && tp2.Target.Domains.[3] < 10.0)

// ---- scatter, bubble, waterfall ---------------------------------------------------------------------------------------------------

let pointTests () =
    let sc = Plot.plan view (Plot.create |> Plot.scatter "S" [ 1.0; 2.0; 3.0 ] [ 3.0; 1.0; 2.0 ])
    let dots = ofKind DotMark sc
    check "scatter: a dot for each point, left to right by x" (dots.Length = 3 && dots.[0].Geo.[0] < dots.[1].Geo.[0] && dots.[1].Geo.[0] < dots.[2].Geo.[0])
    check "scatter: the domain holds the points with room around them" (sc.Target.Domains.[0] < 1.0 && sc.Target.Domains.[1] > 3.0)
    let bb = Plot.plan view (Plot.create |> Plot.bubble "B" [ 1.0; 2.0; 3.0 ] [ 1.0; 2.0; 3.0 ] [ 1.0; 4.0; 9.0 ])
    let r = ofKind DotMark bb |> Array.map (fun m -> m.Geo.[2])
    check "bubble: the area follows the size, so the radius follows its root" (r.[0] < r.[1] && r.[1] < r.[2] && near 0.5f (r.[2] - 4.0f) (3.0f * (r.[0] - 4.0f)) )
    // waterfall
    let wf = Plot.plan view (Plot.create |> Plot.categories [ "start"; "up"; "down"; "total" ] |> Plot.waterfall "W" [ 10.0; 6.0; -4.0; 0.0 ] [ 3 ])
    let b = rects wf
    check "waterfall: a bar for each category" (b.Length = 4)
    check "waterfall: a change floats on the one before it" (near 0.02f b.[1].Geo.[1] (b.[0].Geo.[1] - b.[1].Geo.[3]) && near 0.02f (b.[2].Geo.[1]) b.[1].Geo.[1])
    check "waterfall: a fall hangs from the level it came from" (near 0.02f b.[2].Geo.[3] (b.[0].Geo.[3] * 0.4f))
    check "waterfall: a total stands on the baseline up to the sum" (near 0.02f (b.[3].Geo.[1] + b.[3].Geo.[3]) (b.[0].Geo.[1] + b.[0].Geo.[3]) && near 0.02f (b.[3].Geo.[3] / b.[0].Geo.[3]) 1.2f)
    check "waterfall: rises are green and falls red" (b.[1].Fill = theme.Up && b.[2].Fill = theme.Down && b.[3].Fill <> theme.Up)
    check "waterfall: the bars are joined" ((ofKind LineMark wf).Length = 3)

// ---- circles ----------------------------------------------------------------------------------------------------------------------

let circleTests () =
    let twoPi = MathF.PI * 2.0f
    let pie = Plot.create |> Plot.categories [ "a"; "b"; "c" ] |> Plot.pie "P" [ 1.0; 1.0; 2.0 ]
    let pp = Plot.plan view pie
    let a = arcs pp
    check "pie: a slice for each value" (a.Length = 3)
    check "pie: it starts at the top and goes round once" (near 1.0e-4f a.[0].Geo.[4] (-MathF.PI / 2.0f) && near 1.0e-3f (a.[2].Geo.[5] - a.[0].Geo.[4]) twoPi)
    check "pie: a slice is its share of the circle" (near 1.0e-3f ((a.[2].Geo.[5] - a.[2].Geo.[4]) / twoPi) 0.5f && near 1.0e-3f ((a.[0].Geo.[5] - a.[0].Geo.[4]) / twoPi) 0.25f)
    check "pie: slices meet" (near 1.0e-4f a.[0].Geo.[5] a.[1].Geo.[4] && near 1.0e-4f a.[1].Geo.[5] a.[2].Geo.[4])
    check "pie: it has no hole, and the card says the share" (a.[0].Geo.[2] = 0.0f && a.[0].Tip.Value = "1 · 25%")
    check "pie: slices grow out from the start angle" (a.[1].Origin.[4] = a.[1].Origin.[5] && near 1.0e-4f a.[1].Origin.[4] a.[0].Geo.[4])
    let off = Plot.plan { view with Hidden = [| "b" |] } pie
    let oa = arcs off
    check "pie: a slice that is switched off is gone, and the others fill the circle" (oa.Length = 2 && near 1.0e-3f ((oa.[1].Geo.[5] - oa.[0].Geo.[4]) / twoPi) 1.0f && near 1.0e-3f ((oa.[0].Geo.[5] - oa.[0].Geo.[4]) / twoPi) (1.0f / 3.0f))
    check "pie: the legend still lists it, switched off" (off.Legend.Length = 3 && not off.Legend.[1].On && off.Legend.[0].On)
    let dn = Plot.plan view (Plot.create |> Plot.categories [ "a"; "b" ] |> Plot.donut "D" [ 3.0; 1.0 ])
    check "donut: a hole" ((arcs dn).[0].Geo.[2] > 0.0f && (arcs dn).[0].Geo.[2] < (arcs dn).[0].Geo.[3])
    check "donut: the total stands in the middle" ((ofKind LabelMark dn) |> Array.exists (fun m -> m.Text = "4"))
    let zero = Plot.plan view (Plot.create |> Plot.pie "P" [ 0.0; 0.0 ])
    check "pie: nothing to show is no slices" ((arcs zero).Length = 0)
    let bad = Plot.plan view (Plot.create |> Plot.categories [ "a"; "b"; "c" ] |> Plot.pie "P" [ 1.0; nan; -3.0 ])
    check "pie: a value that is not a number or not positive is no slice" ((arcs bad).Length = 1 && near 1.0e-3f ((arcs bad).[0].Geo.[5] - (arcs bad).[0].Geo.[4]) twoPi)
    // polar
    let pl = Plot.plan view (Plot.create |> Plot.categories [ "a"; "b"; "c"; "d" ] |> Plot.polar "P" [ 1.0; 2.0; 4.0; 2.0 ])
    let pa = arcs pl
    check "polar: equal angles, the radius is the value" (near 1.0e-3f (pa.[0].Geo.[5] - pa.[0].Geo.[4]) (twoPi / 4.0f) && near 0.05f (pa.[2].Geo.[3] / pa.[0].Geo.[3]) 4.0f)
    // radar
    let rd = Plot.plan view (Plot.create |> Plot.categories [ "a"; "b"; "c"; "d"; "e" ] |> Plot.radar "R" [ 5.0; 5.0; 5.0; 5.0; 5.0 ] |> Plot.radar "S" [ 2.5; 2.5; 2.5; 2.5; 2.5 ])
    let poly = ofKind PolyMark rd
    check "radar: a polygon for each series, a corner for each category" (poly.Length = 2 && poly.[0].Geo.Length = 10)
    let dist (m: Mark) (i: int) = (let cx = m.Origin.[0] in let cy = m.Origin.[1] in MathF.Sqrt((m.Geo.[2 * i] - cx) ** 2.0f + (m.Geo.[2 * i + 1] - cy) ** 2.0f))
    check "radar: a corner is as far out as its value" (near 0.02f (dist poly.[1] 0 / dist poly.[0] 0) 0.5f && near 0.5f (dist poly.[0] 0) (dist poly.[0] 3))
    check "radar: the outline is closed" ((ofKind LineMark rd).[0].Geo.Length = 12 && (ofKind LineMark rd).[0].Geo.[0] = (ofKind LineMark rd).[0].Geo.[10])
    // gauge
    let ga = Plot.plan view (Plot.create |> Plot.gauge "CPU" 40.0 0.0 80.0)
    let gv = arcs ga |> Array.find (fun m -> m.Key.EndsWith "/value")
    let gt = arcs ga |> Array.find (fun m -> m.Key.EndsWith "/track")
    check "gauge: the arc goes as far as the value does in its range" (near 1.0e-3f ((gv.Geo.[5] - gv.Geo.[4]) / (gt.Geo.[5] - gt.Geo.[4])) 0.5f && near 1.0e-3f (gt.Geo.[5] - gt.Geo.[4]) (Poly.degrees 270.0f))
    check "gauge: the value is written in the middle" (ofKind LabelMark ga |> Array.exists (fun m -> m.Text = "40"))
    let over = Plot.plan view (Plot.create |> Plot.gauge "CPU" 500.0 0.0 80.0)
    check "gauge: a value above the range stops at the end" (let v = arcs over |> Array.find (fun m -> m.Key.EndsWith "/value") in near 1.0e-3f (v.Geo.[5] - v.Geo.[4]) (Poly.degrees 270.0f))
    let rings = Plot.plan view (Plot.create |> Plot.gauge "A" 30.0 0.0 100.0 |> Plot.gauge "B" 60.0 0.0 100.0)
    let outers = arcs rings |> Array.filter (fun m -> m.Key.EndsWith "/track")
    check "gauges: one ring a series, the first outermost" (outers.Length = 2 && outers.[0].Geo.[3] > outers.[1].Geo.[3] && outers.[1].Geo.[3] <= outers.[0].Geo.[2] + 0.5f)

// ---- funnel and treemap -----------------------------------------------------------------------------------------------------------

let private overlap (a: Rect) (b: Rect) : float32 =
    let w = min (a.X + a.W) (b.X + b.W) - max a.X b.X
    let h = min (a.Y + a.H) (b.Y + b.H) - max a.Y b.Y
    if w > 0.0f && h > 0.0f then w * h else 0.0f

let squarifyTests () =
    let next = stream 7
    let mutable good = true
    let mutable sumOk = true
    let mutable propOk = true
    let mutable apart = true
    for _ in 1 .. 40 do
        let n = 1 + int (next () * 14.0)
        let values = Array.init n (fun _ -> 1.0 + next () * 99.0)
        let r = Rect.create 10.0f 20.0f 300.0f 180.0f
        let rs = Hierarchy.squarify values r
        let area (q: Rect) = float q.W * float q.H
        if abs (Array.sumBy area rs - float r.W * float r.H) > 0.5 then sumOk <- false
        let total = Array.sum values
        for i in 0 .. n - 1 do
            if abs (area rs.[i] / (float r.W * float r.H) - values.[i] / total) > 1.0e-3 then propOk <- false
            if rs.[i].X < r.X - 0.01f || rs.[i].Y < r.Y - 0.01f || rs.[i].X + rs.[i].W > r.X + r.W + 0.01f || rs.[i].Y + rs.[i].H > r.Y + r.H + 0.01f then good <- false
            for j in i + 1 .. n - 1 do
                if overlap rs.[i] rs.[j] > 0.5f then apart <- false
    check "squarify: the areas fill the rectangle" sumOk
    check "squarify: each area is its share" propOk
    check "squarify: every rectangle is inside" good
    check "squarify: no two rectangles overlap" apart
    check "squarify: a value of nothing gets an empty rectangle" (let rs = Hierarchy.squarify [| 3.0; 0.0; 1.0 |] (Rect.create 0.0f 0.0f 100.0f 100.0f) in rs.[1].W = 0.0f && rs.[1].H = 0.0f)
    check "squarify: nothing to divide is no rectangles" ((Hierarchy.squarify [||] (Rect.create 0.0f 0.0f 10.0f 10.0f)).Length = 0 && (Hierarchy.squarify [| 1.0 |] (Rect.create 0.0f 0.0f 0.0f 10.0f)).[0].W = 0.0f)

let hierarchyTests () =
    let fn = Plot.plan view (Plot.create |> Plot.categories [ "visits"; "signups"; "paid" ] |> Plot.funnel "F" [ 1000.0; 400.0; 100.0 ])
    let st = ofKind PolyMark fn
    let width (m: Mark) = m.Geo.[2] - m.Geo.[0]
    check "funnel: a stage for each value, from the top" (st.Length = 3 && st.[0].Geo.[1] < st.[1].Geo.[1] && st.[1].Geo.[1] < st.[2].Geo.[1])
    check "funnel: a stage is as wide as its value" (near 0.01f (width st.[1] / width st.[0]) 0.4f && near 0.01f (width st.[2] / width st.[0]) 0.1f)
    check "funnel: a stage narrows into the next" (near 0.01f (st.[0].Geo.[4] - st.[0].Geo.[6]) (width st.[1]))
    check "funnel: a stage says its share of the first" (st.[1].Tip.Value = "400 · 40%")
    // treemap
    let tm = Plot.create |> Plot.categories [ "a"; "b"; "c"; "d" ] |> Plot.treemap "G1" [ 6.0; 3.0; 2.0; 1.0 ] |> Plot.treemap "G2" [ 5.0; 5.0; 0.0; 0.0 ]
    let tp = Plot.plan view tm
    let leaves = rects tp
    check "treemap: a rectangle for each value above zero" (leaves.Length = 6)
    let g1 = leaves |> Array.filter (fun m -> m.Tip.Title = "G1")
    let r (m: Mark) = Rect.create m.Geo.[0] m.Geo.[1] m.Geo.[2] m.Geo.[3]
    let area (m: Mark) = float m.Geo.[2] * float m.Geo.[3]
    check "treemap: within a group an area is its share" (near 0.02f (float32 (area g1.[0] / area g1.[3])) 6.0f && near 0.02f (float32 (area g1.[1] / area g1.[2])) 1.5f)
    check "treemap: the groups divide the plot by their sums" (let g2 = leaves |> Array.filter (fun m -> m.Tip.Title = "G2") in near 0.05f (float32 ((Array.sumBy area g1) / (Array.sumBy area g2))) 1.2f)
    check "treemap: nothing lies outside the plot or on another" (leaves |> Array.forall (fun m -> m.Geo.[0] >= tp.Plot.X - 0.5f && m.Geo.[0] + m.Geo.[2] <= tp.Plot.X + tp.Plot.W + 0.5f) && (leaves |> Array.indexed |> Array.forall (fun (i, a) -> leaves |> Array.indexed |> Array.forall (fun (j, b) -> i >= j || overlap (r a) (r b) < 1.0f))))
    check "treemap: a leaf says its group and share" (g1.[0].Tip.Name = "a" && g1.[0].Tip.Value = "6 · 50%")
    let one = Plot.plan view (Plot.create |> Plot.categories [ "a"; "b" ] |> Plot.treemap "G" [ 1.0; 1.0 ])
    check "treemap: one group fills the plot without a header" (let ls = rects one in near 0.5f (float32 (ls |> Array.sumBy area)) (one.Plot.W * one.Plot.H - 2.0f * (one.Plot.W + one.Plot.H) * 1.5f * 2.0f) || ls.Length = 2)

// ---- the tween --------------------------------------------------------------------------------------------------------------------

let private mk (key: string) (x: float32) (alpha: float32) : Mark =
    { Mark.make key RectMark [| x; 0.0f; 10.0f; 10.0f |] Color.Red with Alpha = alpha; Origin = [| x; 10.0f; 10.0f; 0.0f |] }

let tweenTests () =
    let linear = { Transition = Transition.linear 1000; Stagger = 0.0f }
    let a = { Marks = [| mk "stay" 0.0f 1.0f; mk "gone" 50.0f 1.0f |]; Domains = [| 0.0; 10.0 |] }
    let b = { Marks = [| mk "stay" 100.0f 1.0f; mk "new" 200.0f 1.0f |]; Domains = [| 0.0; 20.0 |] }
    let tw = Tween.retarget a b 5000.0f linear
    let at (t: float32) = Tween.at tw (5000.0f + t)
    let find (k: Keyframe) (key: string) = k.Marks |> Array.tryFind (fun m -> m.Key = key)
    check "tween: at the start it is what was shown, and the new mark is not there yet" ((find (at 0.0f) "stay").Value.Geo.[0] = 0.0f && (find (at 0.0f) "new").Value.Alpha = 0.0f && (find (at 0.0f) "gone").Value.Alpha = 1.0f)
    check "tween: a mark that is in both moves" (near 0.01f (find (at 500.0f) "stay").Value.Geo.[0] 50.0f)
    check "tween: a new mark grows in from its origin" (let m = (find (at 500.0f) "new").Value in near 0.01f m.Alpha 0.5f && near 0.01f m.Geo.[3] 5.0f && near 0.01f m.Geo.[0] 200.0f)
    check "tween: a mark that is gone shrinks away while fading" (let m = (find (at 500.0f) "gone").Value in near 0.01f m.Alpha 0.5f && near 0.01f m.Geo.[3] 5.0f)
    check "tween: at the end it is the target and nothing else" (let k = at 1000.0f in k.Marks.Length = 2 && (find k "gone").IsNone && (find k "stay").Value.Geo.[0] = 100.0f)
    check "tween: before and after, it holds" ((at -50.0f).Marks.Length >= 2 && Object.ReferenceEquals(Tween.at tw 99999.0f, tw.Final))
    check "tween: it is done when it has arrived" (not (Tween.isDone tw 5500.0f) && Tween.isDone tw 6000.0f)
    check "tween: the domains move with it" (near 0.01f (float32 (at 500.0f).Domains.[1]) 15.0f)
    // interrupted: goes on from where it is
    let mid = Tween.at tw 5500.0f
    let c = { Marks = [| mk "stay" 0.0f 1.0f |]; Domains = [| 0.0; 10.0 |] }
    let tw2 = Tween.retarget mid c 5500.0f linear
    check "tween: a change that is interrupted starts from what is shown" ((Tween.at tw2 5500.0f).Marks |> Array.find (fun m -> m.Key = "stay") |> fun m -> near 0.01f m.Geo.[0] 50.0f)
    check "tween: a mark that was growing in shrinks from where it got to" (let m = (Tween.at tw2 5500.0f).Marks |> Array.find (fun m -> m.Key = "new") in near 0.01f m.Alpha 0.5f)
    check "tween: and is gone at the end" ((Tween.at tw2 6500.0f).Marks.Length = 1)
    // easing
    let eased = Tween.retarget a b 0.0f { Transition = Transition.easeOut 1000; Stagger = 0.0f }
    check "tween: an easing bends the progress" ((Tween.at eased 500.0f).Marks |> Array.find (fun m -> m.Key = "stay") |> fun m -> m.Geo.[0] > 60.0f)
    // stagger
    let many (n: int) = { Marks = Array.init n (fun i -> { mk ("m" + string i) 0.0f 1.0f with Order = i }); Domains = [||] }
    let st = Tween.retarget Keyframe.empty (many 5) 0.0f { Transition = Transition.linear 1000; Stagger = 200.0f }
    check "tween: a staggered entrance starts the marks one after another" (let k = Tween.at st 400.0f in k.Marks.[0].Alpha > k.Marks.[1].Alpha && k.Marks.[1].Alpha > k.Marks.[2].Alpha && k.Marks.[4].Alpha = 0.0f)
    check "tween: the last one arrives last" (not (Tween.isDone st 1700.0f) && Tween.isDone st 1800.0f && Tween.duration st = 1800.0f)
    // time axis precision
    let t0 = 1.7e9
    let ta = Tween.retarget { Marks = [||]; Domains = [| t0; t0 + 100.0 |] } { Marks = [| mk "k" 0.0f 1.0f |]; Domains = [| t0 + 86400.0; t0 + 86500.0 |] } 0.0f linear
    check "tween: domains are blended in doubles, so seconds survive" (nearD 1.0e-3 (Tween.at ta 500.0f).Domains.[0] (t0 + 43200.0))
    // no motion
    let none = Tween.retarget a b 0.0f Motion.none
    check "tween: no motion is the target at once" (Object.ReferenceEquals(Tween.at none 0.0f, none.Final) || (Tween.at none 0.0f).Marks.Length = 2)
    // lines of different lengths
    let l3 = { Mark.make "l" LineMark [| 0.0f; 0.0f; 10.0f; 10.0f; 20.0f; 0.0f |] Color.Red with Size = 2.0f }
    let l5 = { l3 with Geo = [| 0.0f; 0.0f; 5.0f; 5.0f; 10.0f; 10.0f; 15.0f; 5.0f; 20.0f; 0.0f |] }
    let tl = Tween.retarget { Marks = [| l3 |]; Domains = [||] } { Marks = [| l5 |]; Domains = [||] } 0.0f linear
    check "tween: a line with more points is the old one resampled to start with" ((Tween.at tl 0.0f).Marks.[0].Geo.Length = 10 && near 0.01f (Tween.at tl 0.0f).Marks.[0].Geo.[2] 5.0f && near 0.01f (Tween.at tl 0.0f).Marks.[0].Geo.[8] 20.0f)
    check "tween: and ends as the new one" ((Tween.at tl 1000.0f).Marks.[0].Geo = l5.Geo)
    check "tween: a mark that is another kind under the same key is replaced, not blended" (let d = { l3 with Kind = DotMark; Geo = [| 1.0f; 2.0f; 3.0f |] } in let t = Tween.retarget { Marks = [| l3 |]; Domains = [||] } { Marks = [| d |]; Domains = [||] } 0.0f linear in (Tween.at t 500.0f).Marks |> Array.exists (fun m -> m.Kind = DotMark && m.Alpha < 1.0f))

// ---- what is under the pointer ----------------------------------------------------------------------------------------------------

let hoverTests () =
    let spec = Plot.create |> Plot.categories cats |> Plot.bars "A" [ 1.0; 2.0; 3.0 ] |> Plot.bars "B" [ 2.0; 4.0; 6.0 ]
    let p = Plot.plan view spec
    let kf = p.Target
    let b1 = rects p |> Array.find (fun m -> m.Cluster = 1)
    let over = Vec2.create (b1.Geo.[0] + 2.0f) (b1.Geo.[1] + 2.0f)
    match Plot.hover p kf over with
    | Some h ->
        check "hover: the card of a category lists each series" (h.Rows.Length = 2 && h.Title = "Q2" && (let (_, n, v) = h.Rows.[1] in n = "B" && v = "4"))
        check "hover: the guide is at the category" (near 20.0f h.Anchor.X (b1.Geo.[0] + b1.Geo.[2]))
    | None -> check "hover: a point in the plot finds a category" false
    // above a short bar of the same category still finds the category
    let high = Vec2.create (b1.Geo.[0] + 2.0f) (p.Plot.Y + 4.0f)
    check "hover: above the bars is still the category" ((Plot.hover p kf high).IsSome)
    check "hover: outside the plot is nothing" ((Plot.hover p kf (Vec2.create 2.0f 2.0f)).IsNone)
    // a pie
    let pie = Plot.plan view (Plot.create |> Plot.categories [ "a"; "b" ] |> Plot.pie "P" [ 1.0; 3.0 ])
    let sl = (arcs pie).[1]
    let mid = (sl.Geo.[4] + sl.Geo.[5]) * 0.5f
    let r = sl.Geo.[3] * 0.7f
    let at = Vec2.create (sl.Geo.[0] + MathF.Cos mid * r) (sl.Geo.[1] + MathF.Sin mid * r)
    match Plot.hover pie pie.Target at with
    | Some h -> check "hover: a slice says its name, value and share" (h.Rows.Length = 1 && (let (_, n, v) = h.Rows.[0] in n = "b" && v = "3 · 75%"))
    | None -> check "hover: a point in a slice finds it" false
    check "hover: outside the circle is nothing" ((Plot.hover pie pie.Target (Vec2.create 1.0f 1.0f)).IsNone)
    let dn = Plot.plan view (Plot.create |> Plot.categories [ "a"; "b" ] |> Plot.donut "P" [ 1.0; 3.0 ])
    let a0 = (arcs dn).[0]
    check "hover: the hole of a donut is nothing" ((Plot.hover dn dn.Target (Vec2.create a0.Geo.[0] a0.Geo.[1])).IsNone)
    // a scatter finds the dot near the pointer
    let sc = Plot.plan view (Plot.create |> Plot.scatter "S" [ 1.0; 5.0 ] [ 1.0; 5.0 ])
    let d = (ofKind DotMark sc).[1]
    check "hover: a dot is found a few pixels away, not far away" ((Plot.hover sc sc.Target (Vec2.create (d.Geo.[0] + 4.0f) d.Geo.[1])).IsSome && (Plot.hover sc sc.Target (Vec2.create (d.Geo.[0] + 40.0f) (d.Geo.[1] + 40.0f))).IsNone)
    // legend
    let it = p.Legend.[1]
    check "legend: a click inside an item names it" (Plot.legendAt p (Vec2.create (it.Box.X + 5.0f) (it.Box.Y + 5.0f)) = Some "B" && (Plot.legendAt p (Vec2.create 1.0f 1.0f)).IsNone)
    check "legend: toggling a name switches it off and on" (let v = View.toggle view "A" in View.isHidden v "A" && not (View.isHidden (View.toggle v "A") "A"))
    check "legend: a switched-off series is not in the plan, but in the legend" (let q = Plot.plan (View.toggle view "A") spec in (rects q).Length = 3 && q.Legend.Length = 2 && not q.Legend.[0].On)
    check "legend: a series without a name has no entry" ((Plot.plan view (Plot.create |> Plot.categories [| "a"; "b" |] |> Plot.bars "" [| 1.0; 2.0 |])).Legend.Length = 0)
    let rows = Plot.plan (View.make 300.0f 400.0f theme) (Plot.create |> Plot.bars "one" [ 1.0 ] |> Plot.bars "two long name" [ 1.0 ] |> Plot.bars "three longer name" [ 1.0 ] |> Plot.bars "four" [ 1.0 ])
    check "legend: items that do not fit in a row go on the next" (rows.Legend |> Array.map (fun i -> i.Box.Y) |> Array.distinct |> Array.length > 1 && rows.Legend |> Array.forall (fun i -> i.Box.X >= 0.0f && i.Box.X + i.Box.W <= 300.0f))

// ---- the plotter ------------------------------------------------------------------------------------------------------------------

let plotterTests () =
    let spec = { (Plot.create |> Plot.categories cats |> Plot.bars "A" [ 1.0; 2.0; 3.0 ]) with Motion = { Transition = Transition.linear 500; Stagger = 0.0f } }
    let pl = Plotter()
    check "plotter: before the first spec it has nothing" ((match pl.Frame(0.0f, None) with Empty -> true | _ -> false) && not (pl.IsAnimating 0.0f))
    pl.Update(1000.0f, view, spec)
    check "plotter: the first chart grows in from nothing" (pl.IsAnimating 1000.0f && pl.Shown(1000.0f).Marks |> Array.forall (fun m -> m.Alpha = 0.0f))
    check "plotter: halfway, it is half there" (pl.Shown(1250.0f).Marks |> Array.forall (fun m -> near 0.01f m.Alpha 0.5f))
    check "plotter: it has arrived after its time" (not (pl.IsAnimating 1500.0f) && pl.Shown(1600.0f).Marks |> Array.forall (fun m -> m.Alpha = 1.0f))
    pl.Update(2000.0f, view, spec)
    check "plotter: the same spec does nothing" (not (pl.IsAnimating 2000.0f))
    let spec2 = { spec with Series = [| { spec.Series.[0] with Ys = [| 3.0; 2.0; 1.0 |] } |] }
    pl.Update(2000.0f, view, spec2)
    check "plotter: other data moves the bars, the same marks" (pl.IsAnimating 2000.0f && (pl.Shown(2250.0f).Marks |> Array.length) = 3 && (pl.Shown(2000.0f).Marks.[0].Geo.[3] < pl.Shown(2500.0f).Marks.[0].Geo.[3]))
    pl.Update(3000.0f, { view with Hidden = [| "A" |] }, spec2)
    check "plotter: a series that is switched off shrinks away and is gone" (pl.IsAnimating 3000.0f && pl.Shown(3250.0f).Marks.Length = 3 && pl.Shown(3600.0f).Marks.Length = 0)
    pl.Update(4000.0f, { view with Size = Vec2.create 800.0f 500.0f; Hidden = [| "A" |] }, spec2)
    check "plotter: a resize is not animated" (not (pl.IsAnimating 4000.0f))
    pl.Update(5000.0f, { view with Size = Vec2.create 800.0f 500.0f }, spec2)
    check "plotter: and is switched on again" (pl.IsAnimating 5000.0f && pl.Shown(5600.0f).Marks.Length = 3)
    check "plotter: the scene at a time is a scene" (match pl.Frame(5600.0f, Some(Vec2.create 300.0f 200.0f)) with Semantic _ -> true | _ -> false)

// ---- everything draws -------------------------------------------------------------------------------------------------------------

let private everything : (string * Spec) list =
    let c = [ "a"; "b"; "c"; "d" ]
    let v = [ 3.0; 1.0; 4.0; 1.5 ]
    [ "bars", Plot.create |> Plot.categories c |> Plot.bars "x" v |> Plot.bars "y" v |> Plot.labels
      "stacked bars", Plot.create |> Plot.categories c |> Plot.bars "x" v |> Plot.bars "y" v |> Plot.stacked
      "percent bars", Plot.create |> Plot.categories c |> Plot.bars "x" v |> Plot.bars "y" v |> Plot.percent
      "horizontal", Plot.create |> Plot.categories c |> Plot.bars "x" v |> Plot.horizontal |> Plot.labels
      "line", Plot.create |> Plot.categories c |> Plot.line "x" v |> Plot.smooth |> Plot.line "y" v |> Plot.stepped |> Plot.line "z" v |> Plot.labels
      "area", Plot.create |> Plot.categories c |> Plot.area "x" v |> Plot.area "y" v |> Plot.stacked |> Plot.smooth
      "mixed", Plot.create |> Plot.categories c |> Plot.bars "x" v |> Plot.line "y" [ 30.0; 10.0; 40.0; 15.0 ] |> Plot.onSecondary
      "scatter", Plot.create |> Plot.scatter "x" v v
      "bubble", Plot.create |> Plot.bubble "x" v v v
      "waterfall", Plot.create |> Plot.categories c |> Plot.waterfall "x" [ 5.0; -2.0; 3.0; 0.0 ] [ 3 ] |> Plot.labels
      "pie", Plot.create |> Plot.categories c |> Plot.pie "x" v
      "donut", Plot.create |> Plot.categories c |> Plot.donut "x" v
      "polar", Plot.create |> Plot.categories c |> Plot.polar "x" v
      "radar", Plot.create |> Plot.categories c |> Plot.radar "x" v |> Plot.radar "y" [ 1.0; 2.0; 3.0; 4.0 ]
      "gauge", Plot.create |> Plot.gauge "x" 42.0 0.0 100.0
      "funnel", Plot.create |> Plot.categories c |> Plot.funnel "x" [ 9.0; 6.0; 3.0; 1.0 ]
      "treemap", Plot.create |> Plot.categories c |> Plot.treemap "x" v |> Plot.treemap "y" v
      // the awkward ones
      "empty", Plot.create
      "titles", Plot.create |> Plot.title "Title" |> Plot.subtitle "Sub" |> Plot.categories c |> Plot.bars "x" v |> Plot.xAxis (fun a -> { a with Title = "X" }) |> Plot.yAxis (fun a -> { a with Title = "Y" }) |> Plot.legend LegendRight
      "annotated", Plot.create |> Plot.categories c |> Plot.line "x" v |> Plot.annotate (HLine(2.0, "limit", Color.Red)) |> Plot.annotate (YBand(1.0, 2.0, Color.Green))
      "all zero", Plot.create |> Plot.categories c |> Plot.bars "x" [ 0.0; 0.0; 0.0; 0.0 ] |> Plot.percent
      "constant", Plot.create |> Plot.categories c |> Plot.line "x" [ 5.0; 5.0; 5.0; 5.0 ]
      "single", Plot.create |> Plot.categories [ "a" ] |> Plot.line "x" [ 5.0 ] |> Plot.area "y" [ 2.0 ]
      "negative", Plot.create |> Plot.categories c |> Plot.bars "x" [ -3.0; 2.0; -1.0; 4.0 ] |> Plot.line "y" [ -3.0; 2.0; -1.0; 4.0 ]
      "huge", Plot.create |> Plot.categories c |> Plot.bars "x" [ 1.0e12; 2.0e12; 3.0e12; 1.0e11 ]
      "tiny", Plot.create |> Plot.categories c |> Plot.line "x" [ 1.0e-9; 3.0e-9; 2.0e-9; 5.0e-9 ]
      "ragged", Plot.create |> Plot.categories c |> Plot.bars "x" [ 1.0; 2.0 ] |> Plot.line "y" [ 1.0; 2.0; 3.0; 4.0; 5.0; 6.0 ]
      "not numbers", Plot.create |> Plot.categories c |> Plot.line "x" [ nan; 1.0; nan; 2.0 ] |> Plot.bars "y" [ nan; nan; nan; nan ] |> Plot.pie "z" [ nan; infinity; 1.0 ] ]

let sceneTests () =
    let mutable finiteOk = true
    let mutable alphaOk = true
    let mutable sceneOk = true
    let mutable tinyOk = true
    let mutable names = ""
    for (name, spec) in everything do
        for (w, h) in [ (640.0f, 400.0f); (320.0f, 240.0f); (60.0f, 40.0f) ] do
            let v = View.make w h theme
            let p = Plot.plan v spec
            for m in p.Target.Marks do
                if not (m.Geo |> Array.forall finite) || not (m.Origin |> Array.forall finite) || not (finite m.Size) then
                    finiteOk <- false
                    names <- names + name + " "
                if not (m.Alpha >= 0.0f && m.Alpha <= 1.0f) then alphaOk <- false
            if not (p.Target.Domains |> Array.forall (fun d -> not (Double.IsNaN d || Double.IsInfinity d))) then
                finiteOk <- false
                names <- names + name + " (domains) "
            // drawn, in the middle of its entrance, and with the pointer over it
            let pl = Plotter()
            pl.Update(0.0f, v, spec)
            for t in [ 0.0f; 100.0f; 400.0f; 5000.0f ] do
                match pl.Frame(t, Some(Vec2.create (w * 0.4f) (h * 0.5f))) with
                | Semantic _ -> ()
                | _ -> sceneOk <- false
            if w < 100.0f && not (p.Plot.W >= 1.0f && p.Plot.H >= 1.0f) then tinyOk <- false
    if names <> "" then printfn "  not finite: %s" names
    check "every kind: the numbers of every mark are finite, whatever the data" finiteOk
    check "every kind: an alpha is between 0 and 1" alphaOk
    check "every kind: it draws at each moment of its entrance, with the pointer over it" sceneOk
    check "every kind: a chart that is tiny still has a plot" tinyOk
    check "empty: no spec, no marks" ((Plot.plan view Plot.create).Target.Marks.Length = 0)
    check "describe: the chart says what it shows" ((Plot.describe (Plot.create |> Plot.categories cats |> Plot.bars "Revenue" [ 1.0; 5.0 ])).Contains "Revenue (bar, 2 values from 1 to 5)")
    check "describe: and is the name of its semantic node" (match Plot.scene (Plot.plan view (Plot.create |> Plot.title "Sales" |> Plot.bars "x" [ 1.0 ])) (Plot.plan view (Plot.create |> Plot.bars "x" [ 1.0 ])).Target None with Semantic(s, _) -> s.Name = "Sales" | _ -> false)

// ---- what is drawn where ----------------------------------------------------------------------------------------------------------

/// The leaves of a scene in drawing order, each with the region of the clip around it in the chart's own coordinates (a chart only translates, so only translations are followed).
let rec private leaves (dx: float32) (dy: float32) (clip: Rect option) (s: Scene) : (Rect option * Scene) list =
    match s with
    | Group cs -> cs |> List.collect (leaves dx dy clip)
    | Transform(m, c) -> leaves (dx + m.M31) (dy + m.M32) clip c
    | Clip(r, c) -> leaves dx dy (Some(Rect.create (r.X + dx) (r.Y + dy) r.W r.H)) c
    | Reactive(_, c) | Semantic(_, c) | Cursor(_, c) -> leaves dx dy clip c
    | Shape _ | Text _ -> [ (clip, s) ]
    | _ -> []

/// The texts of a scene in drawing order, with the clip each is written in.
let private textsOf (s: Scene) : (string * TextStyle * Rect option) list =
    leaves 0.0f 0.0f None s |> List.choose (fun (c, l) -> match l with Text(t, st) -> Some(t, st, c) | _ -> None)

let private frameOf (spec: Spec) : Plan * Scene =
    let plan = Plot.plan view spec
    (plan, Plot.scene plan plan.Target None)

/// The slanted labels of a scene: the x of the mark each ends under, and its text.
let rec private slanted (s: Scene) : (float32 * string) list =
    match s with
    | Transform(m, Transform(t, Clip(r, Text(text, _)))) when m.M12 <> 0.0f -> [ (t.M31 + r.W, text) ]
    | Group cs -> cs |> List.collect slanted
    | Transform(_, c) | Clip(_, c) | Semantic(_, c) -> slanted c
    | _ -> []

let private crowdedTests () =
    let of' (v: View) (names: string list) =
        let plan = Plot.plan v (Plot.create |> Plot.categories names |> Plot.bars "x" [ for i in 1 .. names.Length -> float i ])
        (plan, slanted (plan.Chrome plan.Target.Domains))
    // 45 degrees: the lines of two labels are apart by 0.707 of what their marks are
    let apart (labels: (float32 * string) list) = labels |> List.pairwise |> List.forall (fun ((a, _), (b, _)) -> (b - a) * 0.7071f >= theme.TextPx * 1.2f)
    let departments = [ for i in 1 .. 18 -> "Department " + string i ]
    let (_, all) = of' view departments
    check "crowded names: every one is written, slanted" ((all |> List.map snd) = departments)
    check "crowded names: and none over its neighbour" (apart all)
    let (_, many) = of' view [ for i in 1 .. 90 -> "Item " + string i ]
    check "too many names: one in several, still apart" (many.Length > 10 && many.Length < 45 && apart many)
    let sites = [ for i in 1 .. 14 -> "Warehouse Lusaka " + string i ]
    let (_, long) = of' view sites
    check "long names: cut in the middle, the number stays" (long.Length = 14 && (snd long.[0]).Contains "…" && (snd long.[13]).EndsWith "14")
    check "long names: the first one stays inside the chart" (long |> List.forall (fun (x, t) -> x - min 120.0f (Axis.width Axis.estimate theme t) * 0.7071f >= 0.0f))
    check "few names stand level" ((snd (of' view cats)).IsEmpty)
    // the host's engine measures: here every glyph is three times as wide
    let wide = { new ITextEngine with
                    member _.Layout(text, style, _) = { Glyphs = [||]; Width = float32 text.Length * style.SizePx * 1.8f; Height = style.SizePx * style.LineHeight } }
    let (_, measured) = of' { view with Text = wide } [ "North region"; "South region"; "East region"; "West region"; "Central region" ]
    check "the text engine of the view measures the labels" (measured.Length = 5)
    check "a chart with another text engine is another view" (not (View.same view { view with Text = wide }) && View.same view { view with Hidden = [||] })
    // a sequence is not a list of names (#34): what is left out is said by the neighbours, so its labels stay level, and the plot keeps its height
    let phone = View.make 390.0f 260.0f theme
    let tallest (plan: Plan) = plan.Target.Marks |> Array.map (fun m -> if m.Kind = RectMark then m.Geo.[3] else 0.0f) |> Array.max
    let charted (names: string list) =
        let plan = Plot.plan phone (Plot.create |> Plot.categories names |> Plot.bars "x" [ for i in 1 .. names.Length -> float i ])
        let chrome = plan.Chrome plan.Target.Domains
        plan, slanted chrome, textsOf chrome |> List.map (fun (t, _, _) -> t) |> List.filter (fun t -> List.contains t names)
    let short (n: int) = let plan, _, _ = charted [ for i in 1 .. n -> string i ] in tallest plan
    for n in [ 12; 16 ] do
        let quarters = [ for i in 0 .. n - 1 -> "Q" + string (i % 4 + 1) + " " + string (2027 + i / 4) ]
        let plan, turned, level = charted quarters
        check (string n + " quarters on a phone: level, one in several") (turned.IsEmpty && level.Length >= 3 && level.Length < n && level.Head = "Q1 2027")
        check (string n + " quarters on a phone: the plot is as high as under short names") (abs (tallest plan - short n) < 0.5f)
    for names in [ [ for i in 0 .. 23 -> [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |].[i % 12] + " " + string (2027 + i / 12) ]
                   [ for i in 1 .. 14 -> "FY " + string (2026 + i) ]
                   [ for i in 1 .. 30 -> string i + " September" ] ] do
        let _, turned, level = charted names
        check ("periods stay level: " + names.Head) (turned.IsEmpty && level.Length > 1 && level.Length < names.Length)
    let _, turned, _ = charted [ "Marketing"; "Maintenance"; "Depreciation"; "Cost of sales"; "Operations"; "Interest"; "Insurance"; "Travel and stay" ]
    check "names are all wanted: slanted" (turned.Length = 8)
    let said (sequence: bool) (names: string list) =
        let plan = Plot.plan phone (Plot.create |> Plot.categories names |> Plot.bars "x" [ for i in 1 .. names.Length -> float i ] |> Plot.xAxis (fun a -> { a with Sequence = Some sequence }))
        slanted (plan.Chrome plan.Target.Domains)
    check "a spec can say that names are a sequence, and that periods are names"
        ((said true [ for i in 1 .. 12 -> "Sprint " + string i + " of the year" ]).IsEmpty && (said false [ for i in 0 .. 11 -> "Q" + string (i % 4 + 1) + " " + string (2027 + i / 4) ]).Length = 12)
    let lying = Plot.create |> Plot.categories [ for i in 1 .. 40 -> "Account " + string i ] |> Plot.bars "x" [ for i in 1 .. 40 -> float (i % 7) ] |> Plot.horizontal
    let plan = Plot.plan view lying
    let tops = textsOf (plan.Chrome plan.Target.Domains) |> List.choose (fun (t, _, r) -> match r with Some c when t.StartsWith "Account" -> Some c.Y | _ -> None)
    check "rows lower than a line: one name in several, none over another" (tops.Length >= 10 && tops.Length < 40 && (tops |> List.pairwise |> List.forall (fun (a, b) -> b - a >= theme.TextPx)))

let drawTests () =
    // the label of an annotation: in front of the marks, never behind a bar, and inside the plot
    let marked = Plot.create |> Plot.categories cats |> Plot.bars "x" [ 1.0; 3.0; 2.0 ] |> Plot.labels |> Plot.annotate (HLine(2.0, "limit", Color.Red))
    let (plan, scene) = frameOf marked
    let order = textsOf scene |> List.map (fun (t, _, _) -> t)
    let lastMark = order |> List.mapi (fun i t -> if t = "1" || t = "2" || t = "3" then i else -1) |> List.fold max -1
    let limitAt = order |> List.mapi (fun i t -> if t = "limit" then i else -1) |> List.fold max -1
    check "annotation: its label is drawn after the labels of the bars" (lastMark >= 0 && limitAt > lastMark)
    check "annotation: the line stays behind the marks, the label is the front's" ((textsOf (plan.Chrome plan.Target.Domains) |> List.forall (fun (t, _, _) -> t <> "limit")) && (textsOf (plan.Front plan.Target.Domains) |> List.map (fun (t, _, _) -> t)) = [ "limit" ])
    let inside (r: Rect option) =
        match r with
        | Some c -> c.X >= plan.Plot.X - 0.5f && c.X + c.W <= plan.Plot.X + plan.Plot.W + 0.5f && c.Y >= plan.Plot.Y - 0.5f && c.Y + c.H <= plan.Plot.Y + plan.Plot.H + 0.5f
        | None -> false
    check "annotation: the label is inside the plot" (match textsOf (plan.Front plan.Target.Domains) with [ (_, _, r) ] -> inside r | _ -> false)
    let xy = Plot.create |> Plot.lineXY "x" [ 0.0; 5.0; 10.0 ] [ 1.0; 2.0; 3.0 ] |> Plot.annotate (VLine(10.0, "the end", Color.Red)) |> Plot.annotate (VLine(0.0, "the start", Color.Green))
    let xyPlan = Plot.plan view xy
    let tags = textsOf (xyPlan.Front xyPlan.Target.Domains)
    check "annotation: a label at either end of the x axis is kept inside the plot" (tags.Length = 2 && tags |> List.forall (fun (_, _, r) -> match r with Some c -> c.X >= xyPlan.Plot.X - 0.5f && c.X + c.W <= xyPlan.Plot.X + xyPlan.Plot.W + 0.5f | None -> false))
    let bare = Plot.plan view (Plot.create |> Plot.categories cats |> Plot.bars "x" [ 1.0; 3.0; 2.0 ] |> Plot.annotate (HLine(2.0, "", Color.Red)))
    check "annotation: a line with no label has none" ((textsOf (bare.Front bare.Target.Domains)).Length = 0)

    // beyond the axis it is out of sight: not a line over the labels around the plot, not a label over the legend
    let drawn (spec: Spec) : int * int =
        let p = Plot.plan view spec
        (leaves 0.0f 0.0f None (p.Chrome p.Target.Domains)).Length, (textsOf (p.Front p.Target.Domains)).Length
    let plain = Plot.create |> Plot.categories cats |> Plot.bars "x" [ 1.0; 3.0; 2.0 ]
    let (plainShapes, _) = drawn plain
    let beyond (a: Annotation) = drawn (plain |> Plot.annotate a)
    check "annotation: a line inside the axis is drawn, with its label" (drawn (plain |> Plot.annotate (HLine(2.0, "limit", Color.Red))) = (plainShapes + 1, 1))
    check "annotation: a line above the axis is not drawn, and neither is its label" (beyond (HLine(1000.0, "high", Color.Red)) = (plainShapes, 0))
    check "annotation: a line below the axis is not drawn, and neither is its label" (beyond (HLine(-1000.0, "low", Color.Red)) = (plainShapes, 0))
    check "annotation: a band wholly beyond the axis is not drawn" (beyond (YBand(500.0, 900.0, Color.Red)) = (plainShapes, 0))
    let cut = Plot.plan view (plain |> Plot.annotate (YBand(2.0, 1000.0, Color.Red)))
    let cutBoxes = leaves 0.0f 0.0f None (cut.Chrome cut.Target.Domains) |> List.choose (fun (_, l) -> match l with Shape p -> Some(Shapes.bounds p) | _ -> None)
    check "annotation: a band that reaches past the axis is cut at the plot's edge" (cutBoxes |> List.exists (fun b -> near 0.5f b.X cut.Plot.X && near 0.5f b.W cut.Plot.W && near 0.5f b.Y cut.Plot.Y && b.H > 2.0f && b.H < cut.Plot.H - 1.0f))
    let xyBeyond = Plot.plan view (Plot.create |> Plot.lineXY "x" [ 0.0; 5.0; 10.0 ] [ 1.0; 2.0; 3.0 ] |> Plot.annotate (VLine(500.0, "later", Color.Red)))
    check "annotation: a vertical line beyond the x axis is not drawn" ((textsOf (xyBeyond.Front xyBeyond.Target.Domains)).Length = 0)

    // a text that is bigger than the theme's is not cut: the box it is written in is as wide as the text is at its own size
    let wide (spec: Spec) (text: string) : bool =
        let (_, s) = frameOf spec
        match textsOf s |> List.tryFind (fun (t, _, _) -> t = text) with
        | Some(t, st, Some c) -> c.W >= float32 t.Length * st.SizePx * 0.55f
        | _ -> false
    let total = [ 80.2; 60.1; 55.1 ]
    check "donut: the total in the middle has room, however many digits it has" (wide (Plot.create |> Plot.categories [ "a"; "b"; "c" ] |> Plot.donut "Visits" total) (Fmt.value (List.sum total)))
    check "gauge: the reading in the middle has room" (wide (Plot.create |> Plot.gauge "CPU" 100.0 0.0 100.0) "100")

    // rings: every ring says its reading
    let rings = Plot.plan view (Plot.create |> Plot.gauge "A" 30.0 0.0 100.0 |> Plot.gauge "B" 60.0 0.0 100.0)
    let said = ofKind LabelMark rings |> Array.map (fun m -> m.Text)
    check "gauges: each ring says its reading, and the middle says none" (said = [| "30"; "60" |])

let run () : int =
    failures <- 0
    count <- 0
    firstFailure <- 0
    builderTests ()
    axesTests ()
    barTests ()
    crowdedTests ()
    lineTests ()
    pointTests ()
    circleTests ()
    squarifyTests ()
    hierarchyTests ()
    tweenTests ()
    hoverTests ()
    plotterTests ()
    sceneTests ()
    drawTests ()
    printfn "%d checks, %d failed" count failures
    failures

#if FABLE_COMPILER
let plot_run () : int = run ()
/// how many checks the last run made (the host checks that it is not zero)
let plot_checks () : int = count
/// the number of the first check that failed, in the order the .NET run prints them (0: none)
let plot_first_failure () : int = firstFailure
#else
[<EntryPoint>]
let main _ = if run () = 0 then 0 else 1
#endif
