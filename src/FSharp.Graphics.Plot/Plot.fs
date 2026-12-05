namespace FSharp.Graphics.Plot

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.Charts

/// What is under the pointer: the card says it, and `Key` and `Cluster` say which marks are lit.
type Hover = { Anchor: Vec2; Title: string; Rows: (Color * string * string)[]; Key: string; Cluster: int }

/// A chart as a spec, built by pipes:
///
///     Plot.create |> Plot.title "Revenue" |> Plot.categories [ "Q1"; "Q2"; "Q3" ] |> Plot.bars "2025" [ 4.; 6.; 5. ] |> Plot.line "Target" [ 5.; 5.; 6. ]
///
/// and laid out (`plan`), drawn (`scene`), asked what is under a point (`hover`) or animated (`Plotter`).
module Plot =

    // ---- building a spec ----------------------------------------------------------------------------------------------------------------

    let create : Spec = Spec.empty

    let title (t: string) (spec: Spec) : Spec = { spec with Title = t }
    let subtitle (t: string) (spec: Spec) : Spec = { spec with Subtitle = t }
    let categories (names: seq<string>) (spec: Spec) : Spec = { spec with Categories = Array.ofSeq names }

    let private add (s: Series) (spec: Spec) : Spec = { spec with Series = Array.append spec.Series [| s |] }

    /// Change the series that was added last.
    let tweak (f: Series -> Series) (spec: Spec) : Spec =
        if spec.Series.Length = 0 then spec
        else { spec with Series = Array.mapi (fun i s -> if i = spec.Series.Length - 1 then f s else s) spec.Series }

    let line (name: string) (ys: seq<float>) = add (Series.make LineChart name (Array.ofSeq ys))
    let area (name: string) (ys: seq<float>) = add (Series.make AreaChart name (Array.ofSeq ys))
    let bars (name: string) (ys: seq<float>) = add (Series.make BarChart name (Array.ofSeq ys))
    let scatter (name: string) (xs: seq<float>) (ys: seq<float>) = add { Series.make ScatterChart name (Array.ofSeq ys) with Xs = Array.ofSeq xs }
    let bubble (name: string) (xs: seq<float>) (ys: seq<float>) (sizes: seq<float>) = add { Series.make BubbleChart name (Array.ofSeq ys) with Xs = Array.ofSeq xs; Sizes = Array.ofSeq sizes }
    /// A line on numeric x (or time): `xs` and `ys` are the points.
    let lineXY (name: string) (xs: seq<float>) (ys: seq<float>) = add { Series.make LineChart name (Array.ofSeq ys) with Xs = Array.ofSeq xs }
    let areaXY (name: string) (xs: seq<float>) (ys: seq<float>) = add { Series.make AreaChart name (Array.ofSeq ys) with Xs = Array.ofSeq xs }
    /// Changes from one category to the next, and which of them are totals.
    let waterfall (name: string) (changes: seq<float>) (totals: seq<int>) (spec: Spec) : Spec =
        let ys = Array.ofSeq changes
        let ts = Array.ofSeq totals
        add { Series.make WaterfallChart name ys with Totals = Array.init ys.Length (fun i -> Array.contains i ts) } spec
    let pie (name: string) (values: seq<float>) = add { Series.make PieChart name (Array.ofSeq values) with Labels = true }
    let donut (name: string) (values: seq<float>) = add { Series.make DonutChart name (Array.ofSeq values) with Labels = true }
    let polar (name: string) (values: seq<float>) = add { Series.make PolarChart name (Array.ofSeq values) with Labels = true }
    let radar (name: string) (values: seq<float>) = add (Series.make RadarChart name (Array.ofSeq values))
    let funnel (name: string) (values: seq<float>) = add (Series.make FunnelChart name (Array.ofSeq values))
    /// A group of a treemap: its values are the leaves, named by the categories.
    let treemap (name: string) (values: seq<float>) = add (Series.make TreemapChart name (Array.ofSeq values))
    /// A dial from `lo` to `hi`; several gauges are rings, the first outermost.
    let gauge (name: string) (value: float) (lo: float) (hi: float) (spec: Spec) : Spec =
        add (Series.make GaugeChart name [| value |]) { spec with Start = 135.0f; Sweep = 270.0f; Y = { spec.Y with Min = Some lo; Max = Some hi } }

    // the series added last
    let color (c: Color) = tweak (fun s -> { s with Color = Some c })
    let smooth = tweak (fun s -> { s with Curve = Smooth })
    let stepped = tweak (fun s -> { s with Curve = Stepped })
    let onSecondary = tweak (fun s -> { s with OnSecondary = true })
    let group (g: string) = tweak (fun s -> { s with Group = g })
    let width (w: float32) = tweak (fun s -> { s with Width = w })
    let labels = tweak (fun s -> { s with Labels = true })

    // the chart
    let stacked (spec: Spec) : Spec = { spec with Stacking = Stacked }
    let percent (spec: Spec) : Spec = { spec with Stacking = Percent }
    let horizontal (spec: Spec) : Spec = { spec with Horizontal = true }
    let legend (at: LegendAt) (spec: Spec) : Spec = { spec with Legend = at }
    let xAxis (f: AxisSpec -> AxisSpec) (spec: Spec) : Spec = { spec with X = f spec.X }
    let yAxis (f: AxisSpec -> AxisSpec) (spec: Spec) : Spec = { spec with Y = f spec.Y }
    let y2Axis (f: AxisSpec -> AxisSpec) (spec: Spec) : Spec = { spec with Y2 = f spec.Y2 }
    let annotate (a: Annotation) (spec: Spec) : Spec = { spec with Annotations = Array.append spec.Annotations [| a |] }
    let style (f: Style -> Style) (spec: Spec) : Spec = { spec with Style = f spec.Style }
    let motion (m: Motion) (spec: Spec) : Spec = { spec with Motion = m }
    let hole (h: float32) (spec: Spec) : Spec = { spec with Hole = h }
    /// Where a pie or a gauge starts and how far it goes, in degrees.
    let sweep (start: float32) (extent: float32) (spec: Spec) : Spec = { spec with Start = start; Sweep = extent }

    // ---- laying out -----------------------------------------------------------------------------------------------------------------------

    /// What a chart is made of for this spec and view.  The kind of the first series says what sort of chart it is.
    let plan (view: View) (spec: Spec) : Plan =
        if spec.Series.Length = 0 then Cartesian.plan spec view
        else
            let first = spec.Series.[0]
            let ofKind (k: ChartKind) = spec.Series |> Array.indexed |> Array.filter (fun (_, s) -> s.Kind = k)
            match first.Kind with
            | PieChart | DonutChart | PolarChart -> Radial.slices spec view first
            | RadarChart -> Radial.radar spec view (ofKind RadarChart)
            | GaugeChart -> Radial.gauge spec view (ofKind GaugeChart)
            | FunnelChart -> Hierarchy.funnel spec view first
            | TreemapChart -> Hierarchy.treemap spec view (ofKind TreemapChart)
            | _ -> Cartesian.plan spec view

    // ---- what is under a point --------------------------------------------------------------------------------------------------------------

    let private inside (pts: Vec2[]) (p: Vec2) : bool =
        let mutable c = false
        let n = pts.Length
        let mutable j = n - 1
        for i in 0 .. n - 1 do
            if (pts.[i].Y > p.Y) <> (pts.[j].Y > p.Y) && p.X < (pts.[j].X - pts.[i].X) * (p.Y - pts.[i].Y) / (pts.[j].Y - pts.[i].Y) + pts.[i].X then c <- not c
            j <- i
        c

    /// How far the point is from the mark, inside it counting as nothing; infinity when the mark cannot be hovered.
    let private distance (m: Mark) (p: Vec2) : float32 =
        let g = m.Geo
        if m.Tip.Name = "" || m.Alpha < 0.3f then Single.PositiveInfinity
        else
            match m.Kind with
            | RectMark when g.Length >= 4 -> if p.X >= g.[0] - 1.0f && p.X <= g.[0] + g.[2] + 1.0f && p.Y >= g.[1] - 1.0f && p.Y <= g.[1] + g.[3] + 1.0f then 0.0f else Single.PositiveInfinity
            | ArcMark when g.Length >= 6 ->
                let dx = p.X - g.[0]
                let dy = p.Y - g.[1]
                let r = MathF.Sqrt(dx * dx + dy * dy)
                let twoPi = MathF.PI * 2.0f
                let mutable rel = MathF.Atan2(dy, dx) - g.[4]
                while rel < 0.0f do rel <- rel + twoPi
                while rel >= twoPi do rel <- rel - twoPi
                if r >= g.[2] && r <= g.[3] && rel <= g.[5] - g.[4] then 0.0f else Single.PositiveInfinity
            | DotMark when g.Length >= 3 ->
                let d = Vec2.distance (Vec2.create g.[0] g.[1]) p - g.[2]
                if d <= 6.0f then max 0.0f d else Single.PositiveInfinity
            | PolyMark when g.Length >= 6 -> if inside (Poly.points g 2) p then 0.0f else Single.PositiveInfinity
            | _ -> Single.PositiveInfinity

    let private row (m: Mark) : Color * string * string = (m.Fill, m.Tip.Name, m.Tip.Value)

    /// What is at the point `p` of the chart as it is `shown`: for a chart with categories every mark of the category the pointer is over, otherwise the mark under it.
    let hover (plan: Plan) (shown: Keyframe) (p: Vec2) : Hover option =
        let tipped = shown.Marks |> Array.filter (fun m -> m.Tip.Name <> "" && m.Alpha > 0.3f)
        if plan.Mode <> 0 then
            let pl = plan.Plot
            if p.X < pl.X || p.X > pl.X + pl.W || p.Y < pl.Y || p.Y > pl.Y + pl.H then None
            else
                let along (m: Mark) = let a = Mark.anchor m in if plan.Mode = 1 then a.X else a.Y
                let target = if plan.Mode = 1 then p.X else p.Y
                let clustered = tipped |> Array.filter (fun m -> m.Cluster >= 0)
                if clustered.Length = 0 then None
                else
                    let best = clustered |> Array.minBy (fun m -> abs (along m - target))
                    let rows = clustered |> Array.filter (fun m -> m.Cluster = best.Cluster)
                    let mean = (rows |> Array.sumBy along) / float32 rows.Length
                    let at = if plan.Mode = 1 then Vec2.create mean p.Y else Vec2.create p.X mean
                    Some { Anchor = at; Title = best.Tip.Title; Rows = Array.map row rows; Key = best.Key; Cluster = best.Cluster }
        else
            let near = tipped |> Array.map (fun m -> (distance m p, m)) |> Array.filter (fun (d, _) -> not (Single.IsInfinity d))
            if near.Length = 0 then None
            else
                let (_, best) = near |> Array.minBy fst
                let rows = if best.Cluster >= 0 then tipped |> Array.filter (fun m -> m.Cluster = best.Cluster) else [| best |]
                Some { Anchor = Mark.anchor best; Title = best.Tip.Title; Rows = Array.map row rows; Key = best.Key; Cluster = best.Cluster }

    /// The legend item at a point (what a click toggles).
    let legendAt (plan: Plan) (p: Vec2) : string option =
        plan.Legend |> Array.tryFind (fun it -> p.X >= it.Box.X && p.X <= it.Box.X + it.Box.W && p.Y >= it.Box.Y && p.Y <= it.Box.Y + it.Box.H) |> Option.map (fun it -> it.Name)

    // ---- drawing --------------------------------------------------------------------------------------------------------------------------

    /// What the chart says to assistive technology: its kinds, series and ranges.
    let describe (spec: Spec) : string =
        let kind (k: ChartKind) =
            match k with
            | LineChart -> "line" | AreaChart -> "area" | BarChart -> "bar" | ScatterChart -> "scatter" | BubbleChart -> "bubble" | WaterfallChart -> "waterfall"
            | PieChart -> "pie" | DonutChart -> "donut" | PolarChart -> "polar area" | RadarChart -> "radar" | GaugeChart -> "gauge" | FunnelChart -> "funnel" | TreemapChart -> "treemap"
        let one (s: Series) =
            let ys = s.Ys |> Array.filter (fun v -> not (Double.IsNaN v))
            if ys.Length = 0 then s.Name + " (" + kind s.Kind + ", no values)"
            else s.Name + " (" + kind s.Kind + ", " + string ys.Length + " values from " + Fmt.value (Array.min ys) + " to " + Fmt.value (Array.max ys) + ")"
        String.Join("; ", spec.Series |> Array.map one) + (if spec.Categories.Length > 0 then ". Categories: " + String.Join(", ", spec.Categories) else "")

    /// The chart as a scene: `shown` are the marks as they are now (see `Plotter`), `pointer` is where the pointer is over the chart, which lights what is under it and shows its card.
    let scene (plan: Plan) (shown: Keyframe) (pointer: Vec2 option) : Scene =
        let th = plan.View.Theme
        let spec = plan.Spec
        let size = plan.View.Size
        let h = match pointer with Some p -> hover plan shown p | None -> None
        let lit (m: Mark) : bool =
            match h with
            | Some hv -> m.Key = hv.Key || (hv.Cluster >= 0 && m.Cluster = hv.Cluster)
            | None -> true
        let drawn (m: Mark) : Scene =
            let data = m.Tip.Name <> ""
            let emphasis = if h.IsSome && data && (m.Kind = RectMark || m.Kind = ArcMark || m.Kind = PolyMark) && not (lit m) then 0.55f else 1.0f
            let m = if m.Kind = DotMark && data && h.IsSome && lit m then { m with Geo = [| m.Geo.[0]; m.Geo.[1]; m.Geo.[2] + 2.0f |] } else m
            Draw.mark th spec emphasis m
        let body = shown.Marks |> Array.filter (fun m -> m.Kind <> LabelMark)
        let text = shown.Marks |> Array.filter (fun m -> m.Kind = LabelMark)
        let pl = plan.Plot
        let guide =
            match h with
            | Some hv when plan.Mode = 1 -> Parts.box (MathF.Round hv.Anchor.X) pl.Y 1.0f pl.H (Color.withAlpha 0.5f th.Muted)
            | Some hv when plan.Mode = 2 -> Parts.box pl.X (MathF.Round hv.Anchor.Y) pl.W 1.0f (Color.withAlpha 0.5f th.Muted)
            | _ -> Empty
        let card = match h with Some hv -> Draw.card th size hv.Anchor hv.Title hv.Rows | None -> Empty
        let name = if spec.Title = "" then "Chart" else spec.Title
        Parts.describe "plot" name (describe spec)
            (Group [ Parts.box 0.0f 0.0f size.X size.Y th.Background
                     Page.heading th spec size
                     plan.Chrome shown.Domains
                     guide
                     Group [ for m in body -> drawn m ]
                     Group [ for m in text -> drawn m ]
                     plan.Front shown.Domains
                     Page.legend th plan.Legend
                     card ])

    /// The chart with the handlers of a pointer: `onPointer` hears where it is over the chart (None when it leaves), `onToggle` the name of a legend item that was clicked.  Keep the
    /// pointer and the names that are off in the application's state, and give the pointer to `scene` and the names to the `View`.
    let interactive (plan: Plan) (onPointer: Vec2 option -> unit) (onToggle: string -> unit) (content: Scene) : Scene =
        Reactive(
            (fun ev ->
                match ev with
                | PointerMove p | PointerEnter p ->
                    onPointer (Some p)
                    false
                | PointerLeave _ ->
                    onPointer None
                    false
                | PointerDown(p, 0) ->
                    match legendAt plan p with
                    | Some n ->
                        onToggle n
                        true
                    | None -> false
                | _ -> false),
            content)

/// A chart that moves: it keeps what is shown, and when it is given another spec (or the viewer switches a series off) the marks that stay slide to their new places, new ones grow in
/// and gone ones shrink away.  Pure in the clock: give it the time in milliseconds and it tells what is shown then.
type Plotter() =
    let mutable plan : Plan voption = ValueNone
    let mutable tween = Tween.still Keyframe.empty

    /// The plan that is shown or on its way.
    member _.Plan : Plan voption = plan

    /// Bring the plotter to this spec and view at time `now`.  The first one grows in from nothing; a spec that is the same object does nothing; a resize moves the marks at once.
    member _.Update(now: float32, view: View, spec: Spec) : unit =
        let same, resized =
            match plan with
            | ValueSome p ->
                let s = obj.ReferenceEquals(p.Spec, spec)
                (s && View.same p.View view, s && obj.ReferenceEquals(p.View.Theme, view.Theme) && p.View.Hidden = view.Hidden)
            | ValueNone -> (false, false)
        if not same then
            let next = Plot.plan view spec
            tween <-
                if resized then Tween.still next.Target
                else Tween.retarget (if plan.IsSome then Tween.at tween now else Keyframe.empty) next.Target now spec.Motion
            plan <- ValueSome next

    /// The marks and axes as they are at `now`.
    member _.Shown(now: float32) : Keyframe = Tween.at tween now

    /// True until the change has arrived: the host draws a frame every time while it is.
    member _.IsAnimating(now: float32) : bool = plan.IsSome && not (Tween.isDone tween now)

    /// The scene at `now`, with the pointer over the chart (or not).
    member this.Frame(now: float32, pointer: Vec2 option) : Scene =
        match plan with
        | ValueSome p -> Plot.scene p (Tween.at tween now) pointer
        | ValueNone -> Empty
